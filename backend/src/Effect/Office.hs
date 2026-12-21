module Effect.Office (
  Office (..),
  convertHtml,
  runOfficePandoc,
  runOfficeStub,
) where

import Control.Exception (SomeException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Encoding as LTE
import qualified Data.ByteString.Lazy as LBS
import Effectful
import Effectful.Dispatch.Dynamic
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

import Types.Export (OfficeFormat (..))

-- Convert the HTML export of a document into an office format.
data Office :: Effect where
  ConvertHtml :: OfficeFormat -> LT.Text -> Office m (Either Text ByteString)

type instance DispatchOf Office = Dynamic

convertHtml :: (Office :> es) => OfficeFormat -> LT.Text -> Eff es (Either Text ByteString)
convertHtml format = send . ConvertHtml format

-- Convert with the pandoc binary named in the configuration.
--
-- The HTML is written into a fresh temporary directory and pandoc reads it
-- from there with no network access needed: the page has no images and
-- loads nothing. SOURCE_DATE_EPOCH is fixed, so the same document gives
-- the same file every time. The HTML reader takes text as text, so nothing
-- in the document is run or included.
runOfficePandoc :: (IOE :> es) => FilePath -> Eff (Office : es) a -> Eff es a
runOfficePandoc pandoc = interpret $ \_ -> \case
  ConvertHtml format html -> liftIO $ do
    outcome <- try (convert pandoc format html)
    pure $ case outcome of
      Left (err :: SomeException) ->
        Left
          ( "pandoc could not be run, so "
              <> writer format
              <> " files cannot be made. Set CV_PANDOC_BIN to a pandoc binary. ("
              <> T.pack (show err)
              <> ")"
          )
      Right result -> result

convert :: FilePath -> OfficeFormat -> LT.Text -> IO (Either Text ByteString)
convert pandoc format html =
  withSystemTempDirectory "curriculum-vitae-office" $ \dir -> do
    let input = dir </> "document.html"
        output = dir </> "document.out"
    LBS.writeFile input (LTE.encodeUtf8 html)
    inherited <- getEnvironment
    let process =
          (proc pandoc ["--from=html", "--to=" <> T.unpack (writer format), "--standalone", "--output=" <> output, input])
            { cwd = Just dir
            , env = Just (("SOURCE_DATE_EPOCH", "0") : filter ((/= "SOURCE_DATE_EPOCH") . fst) inherited)
            }
    (code, _, stderr) <- readCreateProcessWithExitCode process ""
    case code of
      ExitSuccess -> Right <$> BS.readFile output
      ExitFailure _ -> pure (Left ("pandoc failed: " <> T.pack stderr))

writer :: OfficeFormat -> Text
writer = \case
  Docx -> "docx"
  Odt -> "odt"
  Rtf -> "rtf"

-- For tests: the HTML's bytes in place of a converted file.
runOfficeStub :: Eff (Office : es) a -> Eff es a
runOfficeStub = interpret $ \_ -> \case
  ConvertHtml _ html -> pure (Right (LBS.toStrict (LTE.encodeUtf8 html)))
