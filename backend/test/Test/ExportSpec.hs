module Test.ExportSpec (spec) where

import Data.Aeson (Value (..), decode)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as LT
import Data.Time (fromGregorian)
import Effectful (runPureEff)
import Servant.API (parseUrlPiece, toUrlPiece)
import Test.Hspec

import Domain.Resolve
import Effect.Office (runOfficeStub)
import Fixture
import Render.Html
import Render.JsonResume
import Render.Latex
import Render.Markdown
import Render.Outline
import Render.PlainText
import Service.Exporting (renderExport)
import Types.Compose
import Types.Core
import Types.Events
import Types.Export
import Types.Place
import Types.Style

-- One job with every kind of awkward text in it, one credit, a skills
-- section, and an identity with an email, a link and a home city.
hostile :: Text
hostile = "Cut <costs> by 50% & saved $1_000 #1 *really* {company} \\ ~ ^ | `x`"

document :: DocumentKind -> ResolvedDocument
document kind =
  resolveWith 7 lib profile (target [(tagLighting, 2)] general [general]) Map.empty emptyOverride recipient
  where
    job =
      (entry 20 Employment [tagLighting] (Dated (inMonth 2020 3) Present))
        { entryTitle = "Rigging Electrician"
        , entryOrganisation = Just "IATSE Local 481"
        , entryPlace = Just emptyPlace {placeLabel = "Boston", placeCity = Just "Boston", placeRegion = Just "Massachusetts", placeCountryCode = Just "US"}
        , entryUrl = Just "https://example.org/a_b"
        , entryDescription = [Variant general "Line one\nline two"]
        }
    credit = (entry 21 Credit [] (Dated (yearOnly 2016) (Until (yearOnly 2016)))) {entryTitle = "Patriots Day", entryOrganisation = Just "CBS Films"}
    lib =
      build
        [ IdentitySet
            ( Identity
                "Harry Pray IV"
                [ContactLine "Email" "harry@example.org", ContactLine "GitHub" "https://github.com/harryprayiv"]
                (Just emptyPlace {placeLabel = "Milton", placeCity = Just "Milton", placeRegion = Just "Massachusetts", placeCountryCode = Just "US"})
                (Just HomeCity)
            )
        , EntrySaved job
        , EntrySaved credit
        , BulletSaved (Bullet (uid 30) (uid 20) [] [Variant general hostile] Nothing False)
        , EntrySaved job {entryBullets = [uid 30]}
        , ParagraphSaved (Paragraph (uid 40) "opening" [] [Variant general "Dear {contact}, I am writing about {role}."] Nothing)
        ]
    -- The resume has no recipient, so the {company} in the hostile text
    -- stays as typed.
    recipient = case kind of
      Resume -> Nothing
      CoverLetter -> Just (Recipient "Tweag" "Haskell Engineer" (Just "Ada") (fromGregorian 2026 12 19) Nothing)
    profile = case kind of
      Resume ->
        Profile
          (uid 100)
          "Profile"
          Resume
          "ats-plain"
          [ Section (uid 50) "Work" (BindEntries [Employment]) QTrue 9 9 Nothing
          , Section (uid 51) "Credits" (BindEntries [Credit]) QTrue 9 9 Nothing
          , Section (uid 52) "Skills" (BindSkills [Skill] False) QTrue 9 9 Nothing
          ]
          (Just defaultStyle {styleAccent = Navy, stylePaper = A4})
      CoverLetter ->
        Profile (uid 101) "Letter" CoverLetter "ats-plain" [Section (uid 60) "Letter" BindParagraphs QTrue 9 9 Nothing] Nothing

resume :: Outline
resume = outline (document Resume)

letter :: Outline
letter = outline (document CoverLetter)

has :: Text -> Text -> Expectation
has haystack needle
  | needle `T.isInfixOf` haystack = pure ()
  | otherwise = expectationFailure ("expected to find " <> show needle <> " in:\n" <> T.unpack haystack)

lacks :: Text -> Text -> Expectation
lacks haystack needle
  | needle `T.isInfixOf` haystack = expectationFailure ("expected not to find " <> show needle <> " in:\n" <> T.unpack haystack)
  | otherwise = pure ()

spec :: Spec
spec = do
  describe "the outline" $ do
    it "holds the document in reading order with every wording decided" $ do
      outName resume `shouldBe` "Harry Pray IV"
      outAddress resume `shouldBe` ["Milton, MA"]
      map osHeading (outSections resume) `shouldBe` ["Work", "Credits", "Skills"]
      case concatMap osBlocks (outSections resume) of
        (job : credit : _) -> do
          entryHeading job `shouldBe` "Rigging Electrician, IATSE Local 481"
          blockDates job `shouldBe` "Mar 2020 to Present"
          blockWhere job `shouldBe` Just "Boston, MA"
          blockDates credit `shouldBe` "2016"
        _ -> expectationFailure "expected two entries"
    it "shows the recipient on a cover letter only" $ do
      outLetter resume `shouldBe` Nothing
      outLetter letter `shouldBe` Just (LetterHead "December 19, 2026" ["Ada", "Tweag"] "Haskell Engineer")
    it "names a download after the person and the kind of document" $ do
      fileStem resume `shouldBe` "harry-pray-iv-resume"
      fileStem letter `shouldBe` "harry-pray-iv-cover-letter"
      fileStem resume {outName = "Zoë  O'Neil / <x>"} `shouldBe` "zo-o-neil-x-resume"
      fileStem resume {outName = ""} `shouldBe` "resume"

  describe "plain text" $ do
    let out = plainText resume
    it "prints headings in capitals, bullets with a hyphen, and the text as typed" $ do
      out `has` "Harry Pray IV\nharry@example.org | https://github.com/harryprayiv | Milton, MA"
      out `has` "WORK\n\nRigging Electrician, IATSE Local 481\nMar 2020 to Present | Boston, MA | https://example.org/a_b"
      out `has` ("- " <> hostile)
    it "keeps every text on one line and uses no tabs" $ do
      out `has` "Line one line two"
      out `lacks` "\t"
    it "fills placeholders in a letter" $
      plainText letter `has` "Dear Ada, I am writing about Haskell Engineer."

  describe "Markdown" $ do
    let out = markdown resume
    it "uses headings and a list" $ do
      out `has` "# Harry Pray IV"
      out `has` "## Work"
      out `has` "### Rigging Electrician, IATSE Local 481"
      out `has` "\n- Cut "
    it "escapes what Markdown reads as markup" $ do
      out `has` "\\<costs\\>"
      out `has` "\\*really\\*"
      out `has` "\\#1"
      out `has` "\\`x\\`"
      out `lacks` "*really*"

  describe "LaTeX" $ do
    let out = latex resume
    it "is a whole document on the profile's paper with its accent colour" $ do
      out `has` "\\documentclass[10pt,a4paper]{article}"
      out `has` "\\definecolor{accent}{HTML}{1F3A5F}"
      out `has` "\\begin{document}"
      out `has` "\\end{document}"
      out `has` "\\section*{Work}"
    it "escapes every character LaTeX reads as markup" $ do
      out `has` "Cut \\textless{}costs\\textgreater{} by 50\\% \\& saved \\$1\\_000 \\#1 *really* \\{company\\} \\textbackslash{} \\textasciitilde{} \\textasciicircum{} \\textbar{} `x`"
      out `has` "https://example.org/a\\_b"
    it "leaves no unescaped special character in the bullet" $
      case filter ("\\item" `T.isInfixOf`) (T.lines out) of
        (line : _) -> T.filter (`elem` ("%&$#_{}~^" :: String)) (T.replace "\\%" "" (T.replace "\\&" "" (T.replace "\\$" "" (T.replace "\\#" "" (T.replace "\\_" "" (T.replace "\\{" "" (T.replace "\\}" "" (T.replace "{}" "" line)))))))) `shouldBe` ""
        [] -> expectationFailure "no bullet"

  describe "HTML" $ do
    let out = LT.toStrict (standalonePage resume)
    it "is a page with the document's accent colour and no script" $ do
      out `has` "<!doctype html>"
      out `has` "--accent:#1f3a5f"
      out `lacks` "<script"
    it "escapes text" $ do
      out `has` "Cut &lt;costs&gt; by 50% &amp; saved"
      out `lacks` "<costs>"
    it "has a PDF link on the share page and none in the export" $ do
      LT.toStrict (sharePage "tok" resume) `has` "Download: <a href=\"tok/pdf\">PDF</a> &middot; <a href=\"tok/docx\">Word</a> &middot; <a href=\"tok/txt\">Plain text</a>"
      out `lacks` "Download:"

  describe "JSON Resume" $ do
    let top = case jsonResume (document Resume) of
          Object fields -> fields
          _ -> KeyMap.empty
        at key = KeyMap.lookup key top
    it "puts the name, email and home city in basics and other contact lines in profiles" $
      case at "basics" of
        Just (Object basics) -> do
          KeyMap.lookup "name" basics `shouldBe` Just (String "Harry Pray IV")
          KeyMap.lookup "email" basics `shouldBe` Just (String "harry@example.org")
          KeyMap.lookup "location" basics `shouldBe` decode "{\"address\":\"Milton, MA\"}"
          KeyMap.lookup "profiles" basics `shouldBe` decode "[{\"network\":\"GitHub\",\"url\":\"https://github.com/harryprayiv\"}]"
        _ -> expectationFailure "no basics"
    it "maps a job to work with ISO dates and a credit to projects" $ do
      case at "work" of
        Just (Array work) -> case foldr (:) [] work of
          [Object job] -> do
            KeyMap.lookup "position" job `shouldBe` Just (String "Rigging Electrician")
            KeyMap.lookup "name" job `shouldBe` Just (String "IATSE Local 481")
            KeyMap.lookup "startDate" job `shouldBe` Just (String "2020-03")
            KeyMap.lookup "endDate" job `shouldBe` Nothing
            KeyMap.lookup "location" job `shouldBe` Just (String "Boston, MA")
          _ -> expectationFailure "expected one job"
        _ -> expectationFailure "no work"
      case at "projects" of
        Just (Array projects) -> case foldr (:) [] projects of
          [Object credit] -> do
            KeyMap.lookup "name" credit `shouldBe` Just (String "Patriots Day")
            KeyMap.lookup "startDate" credit `shouldBe` Just (String "2016")
          _ -> expectationFailure "expected one project"
        _ -> expectationFailure "no projects"

  describe "export formats" $ do
    it "are named by their file extension, and the names read back" $ do
      map toUrlPiece exportFormats `shouldBe` ["pdf", "html", "md", "txt", "tex", "json", "docx", "odt", "rtf"]
      mapM (parseUrlPiece . toUrlPiece) exportFormats `shouldBe` Right exportFormats
      (parseUrlPiece "exe" :: Either Text ExportFormat) `shouldBe` Left "Unknown export format: exe"
    it "every format but PDF renders from a resolved document, the same bytes each time" $ do
      let render format = runPureEff (runOfficeStub (renderExport format (document Resume)))
      mapM_ (\f -> fmap BS.null (either (const Nothing) Just (render f)) `shouldBe` Just False) (filter (/= ExportPdf) exportFormats)
      mapM_ (\f -> render f `shouldBe` render f) exportFormats
    it "the JSON export is valid JSON and the text exports are valid UTF-8" $ do
      let render format = either (const "") id (runPureEff (runOfficeStub (renderExport format (document Resume))))
      (decode (LBS.fromStrict (render ExportJsonResume)) :: Maybe Value) `shouldSatisfy` (/= Nothing)
      mapM_ (\f -> either (const False) (const True) (TE.decodeUtf8' (render f)) `shouldBe` True) [ExportHtml, ExportMarkdown, ExportText, ExportLatex]
