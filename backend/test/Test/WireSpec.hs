module Test.WireSpec (spec) where

import Data.Aeson (FromJSON, ToJSON, Value, decode, encode, toJSON)
import qualified Data.ByteString.Lazy as LBS
import Data.Time (fromGregorian)
import Test.Hspec

import Fixture
import Types.Compose
import Types.Core
import Types.Events
import Types.Import
import Types.Publish

-- The JSON the frontend's hand-written codecs are written against. If one
-- of these changes, frontend/src/Types must change with it.
is :: (ToJSON a, FromJSON a, Eq a, Show a) => a -> LBS.ByteString -> Expectation
is value json = do
  Just (toJSON value) `shouldBe` (decode json :: Maybe Value)
  decode (encode value) `shouldBe` Just value

spec :: Spec
spec = do
  it "an id is a UUID string" $
    EntryRef (uid 1) `is` "{\"tag\":\"EntryRef\",\"contents\":\"00000000-0000-0000-0000-000000000001\"}"
  it "date ranges" $ do
    Undated `is` "{\"tag\":\"Undated\"}"
    Dated (YearMonth 2020 3) Present `is` "{\"tag\":\"Dated\",\"rangeStart\":{\"ymYear\":2020,\"ymMonth\":3},\"rangeEnd\":{\"tag\":\"Present\"}}"
    Dated (YearMonth 2020 3) (Until (YearMonth 2021 4))
      `is` "{\"tag\":\"Dated\",\"rangeStart\":{\"ymYear\":2020,\"ymMonth\":3},\"rangeEnd\":{\"tag\":\"Until\",\"contents\":{\"ymYear\":2021,\"ymMonth\":4}}}"
  it "enumerations are constructor names" $ do
    Employment `is` "\"Employment\""
    Lang `is` "\"Lang\""
    Interviewing `is` "\"Interviewing\""
    CandidateStaged `is` "\"CandidateStaged\""
  it "queries" $ do
    QTrue `is` "{\"tag\":\"QTrue\"}"
    QAnd [QTag tagHaskell, QNot (QNamespace Lang)]
      `is` "{\"tag\":\"QAnd\",\"contents\":[{\"tag\":\"QTag\",\"contents\":\"00000000-0000-0000-0000-00000000000a\"},{\"tag\":\"QNot\",\"contents\":{\"tag\":\"QNamespace\",\"contents\":\"Lang\"}}]}"
  it "bindings and lint rules" $ do
    BindEntries [Employment, Project] `is` "{\"tag\":\"BindEntries\",\"contents\":[\"Employment\",\"Project\"]}"
    BindParagraphs `is` "{\"tag\":\"BindParagraphs\"}"
    MaxLength 200 `is` "{\"tag\":\"MaxLength\",\"contents\":200}"
    NoFirstPerson `is` "{\"tag\":\"NoFirstPerson\"}"
  it "events" $ do
    TagRenamed tagHaskell "hs" `is` "{\"tag\":\"TagRenamed\",\"eventTag\":\"00000000-0000-0000-0000-00000000000a\",\"eventValue\":\"hs\"}"
    TagDeleted tagHaskell `is` "{\"tag\":\"TagDeleted\",\"contents\":\"00000000-0000-0000-0000-00000000000a\"}"
    MarkSet (uid 1) (uid 2) (BulletRef (uid 3)) Nothing
      `is` "{\"tag\":\"MarkSet\",\"eventProfile\":\"00000000-0000-0000-0000-000000000001\",\"eventTarget\":\"00000000-0000-0000-0000-000000000002\",\"eventItem\":{\"tag\":\"BulletRef\",\"contents\":\"00000000-0000-0000-0000-000000000003\"},\"eventMark\":null}"
    RegisterSaved (Register general "general" True)
      `is` "{\"tag\":\"RegisterSaved\",\"contents\":{\"registerId\":\"00000000-0000-0000-0000-000000000001\",\"registerName\":\"general\",\"registerIsDefault\":true}}"
  it "import decisions and matches" $ do
    Reject `is` "{\"tag\":\"Reject\"}"
    ApplyDiff [FieldTitle] `is` "{\"tag\":\"ApplyDiff\",\"applyFields\":[\"FieldTitle\"]}"
    NewItem `is` "{\"tag\":\"NewItem\"}"
    GitHubSource "harryprayiv" False `is` "{\"tag\":\"GitHubSource\",\"githubUser\":\"harryprayiv\",\"githubIncludeForks\":false}"
    ImdbPasteSource "Credits" `is` "{\"tag\":\"ImdbPasteSource\",\"imdbPasteText\":\"Credits\"}"
  it "similar entries" $
    SimilarEntry (uid 4) "Ted" Undated (Just "imdb")
      `is` "{\"similarEntry\":\"00000000-0000-0000-0000-000000000004\",\"similarTitle\":\"Ted\",\"similarDates\":{\"tag\":\"Undated\"},\"similarLinkedTo\":\"imdb\"}"
  it "drafts and recipients" $
    Draft (uid 1) (uid 2) emptyOverride (Just (Recipient "Tweag" "Engineer" Nothing (fromGregorian 2026 12 19)))
      `is` "{\"draftProfile\":\"00000000-0000-0000-0000-000000000001\",\"draftTarget\":\"00000000-0000-0000-0000-000000000002\",\"draftOverride\":{\"overrideOrder\":[],\"overrideDisabled\":[]},\"draftRecipient\":{\"recipientCompany\":\"Tweag\",\"recipientRole\":\"Engineer\",\"recipientContact\":null,\"recipientDate\":\"2026-12-19\"}}"
  it "placeholder warnings" $
    UnfilledPlaceholder (BulletRef (uid 3)) "company"
      `is` "{\"tag\":\"UnfilledPlaceholder\",\"warnItem\":{\"tag\":\"BulletRef\",\"contents\":\"00000000-0000-0000-0000-000000000003\"},\"warnPlaceholder\":\"company\"}"
  it "resolve warnings" $
    PinsExceedEntryLimit (uid 5) 3 2
      `is` "{\"tag\":\"PinsExceedEntryLimit\",\"warnSection\":\"00000000-0000-0000-0000-000000000005\",\"warnPinned\":3,\"warnLimit\":2}"
