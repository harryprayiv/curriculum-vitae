module Effect.Pdf (
  Pdf (..),
  renderPdf,
  TypstConfig (..),
  runPdfTypst,
  runPdfStub,
) where

import Control.Exception (SomeException, try)
import Data.Aeson (encode)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.List as List
import Data.Text (Text)
import qualified Data.Text as T
import Effectful
import Effectful.Dispatch.Dynamic
import System.Directory (copyFile, doesDirectoryExist, doesFileExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)

import Types.Compose (ResolvedDocument (..), Template (..))

data Pdf :: Effect where
  RenderPdf :: ResolvedDocument -> Pdf m (Either Text ByteString)

type instance DispatchOf Pdf = Dynamic

renderPdf :: (Pdf :> es) => ResolvedDocument -> Eff es (Either Text ByteString)
renderPdf = send . RenderPdf

-- typstFontDir is a directory of font files given to Typst beside the
-- fonts built into it. It is part of the deployment, pinned by Nix, so
-- the fonts are the same on every machine that runs the same build.
data TypstConfig = TypstConfig
  { typstBinary :: FilePath
  , typstTemplateDir :: FilePath
  , typstTemplates :: [Template]
  , typstFontDir :: Maybe FilePath
  }

-- Render with the Typst binary named in the configuration.
--
-- The shared directory (_shared, the helpers every template imports) and
-- the template directory are copied into a fresh temporary directory, the
-- document is written beside them as document.json, and Typst compiles
-- main.typ with that directory as its root. The template reads the JSON
-- with json(); no text from the document is ever spliced into Typst source,
-- so nothing a user types can be read as Typst markup or code. System fonts
-- are ignored so the same input gives the same PDF on every machine.
runPdfTypst :: (IOE :> es) => TypstConfig -> Eff (Pdf : es) a -> Eff es a
runPdfTypst config = interpret $ \_ -> \case
  RenderPdf document -> liftIO $
    case List.find ((== rdTemplate document) . templateId) (typstTemplates config) of
      Nothing -> pure (Left ("Unknown template " <> rdTemplate document))
      Just template -> do
        outcome <- try (compile config template document)
        pure $ case outcome of
          Left (err :: SomeException) -> Left ("Typst could not be run: " <> T.pack (show err))
          Right result -> result

compile :: TypstConfig -> Template -> ResolvedDocument -> IO (Either Text ByteString)
compile config template document =
  withSystemTempDirectory "curriculum-vitae" $ \dir -> do
    let source = typstTemplateDir config </> T.unpack (templateTypst template)
        shared = typstTemplateDir config </> "_shared"
        copyAll from = do
          files <- listDirectory from
          mapM_ (\f -> copyFile (from </> f) (dir </> f)) files
    hasShared <- doesDirectoryExist shared
    if hasShared then copyAll shared else pure ()
    copyAll source
    LBS.writeFile (dir </> "document.json") (encode document)
    (code, _, stderr) <-
      readProcessWithExitCode
        (typstBinary config)
        ( ["compile", "--root", dir, "--ignore-system-fonts"]
            <> maybe [] (\fonts -> ["--font-path", fonts]) (typstFontDir config)
            <> [dir </> "main.typ", dir </> "out.pdf"]
        )
        ""
    produced <- doesFileExist (dir </> "out.pdf")
    case code of
      ExitSuccess | produced -> Right <$> BS.readFile (dir </> "out.pdf")
      _ -> pure (Left ("Typst failed: " <> T.pack stderr))

-- For tests: a fixed byte string in place of a PDF.
runPdfStub :: Eff (Pdf : es) a -> Eff es a
runPdfStub = interpret $ \_ -> \case
  RenderPdf _ -> pure (Right "%PDF-stub")
