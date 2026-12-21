module Test.PlaceStyleSpec (spec) where

import Data.Aeson (FromJSON, ToJSON, Value, decode, encode, toJSON)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Time (fromGregorian)
import Test.Hspec

import Domain.Decide (decide)
import Domain.Address
import Domain.Resolve
import Domain.Sheet
import Fixture
import Types.Compose
import Types.Core
import Types.Events
import Types.Place
import Types.Style

is :: (ToJSON a, FromJSON a, Eq a, Show a) => a -> LBS.ByteString -> Expectation
is value json = do
  Just (toJSON value) `shouldBe` (decode json :: Maybe Value)
  decode (encode value) `shouldBe` Just value

boston :: Place
boston =
  emptyPlace
    { placeLabel = "Boston, Massachusetts, United States"
    , placeCity = Just "Boston"
    , placeRegion = Just "Massachusetts"
    , placeCountry = Just "United States"
    , placeCountryCode = Just "US"
    , placeLat = Just 42.36
    , placeLon = Just (-71.06)
    , placeSource = Just "osm:R2315704"
    }

office :: Place
office =
  boston
    { placeName = Just "Tweag"
    , placeStreet = Just "1 Main Street"
    , placePostcode = Just "02108"
    }

berlin :: Place
berlin = emptyPlace {placeLabel = "Berlin, Germany", placeCity = Just "Berlin", placeRegion = Just "Berlin", placeCountry = Just "Germany", placeCountryCode = Just "DE"}

styled :: Style -> [Section] -> Profile
styled style sections = (resumeProfile sections) {profileStyle = Just style}

spec :: Spec
spec = do
  describe "a place as one line" $ do
    it "prints city and region, the region as a postal abbreviation in the United States" $
      placeLine CityRegion boston `shouldBe` "Boston, MA"
    it "adds the country when the style asks for it" $
      placeLine CityRegionCountry boston `shouldBe` "Boston, MA, United States"
    it "prints a region outside the United States and Canada as stored" $
      placeLine CityRegion berlin `shouldBe` "Berlin, Berlin"
    it "abbreviates a Canadian province" $
      placeLine CityRegion emptyPlace {placeLabel = "x", placeCity = Just "Toronto", placeRegion = Just "Ontario", placeCountryCode = Just "CA"}
        `shouldBe` "Toronto, ON"
    it "falls back to the country, then to the label, and is never empty" $ do
      placeLine CityRegion emptyPlace {placeLabel = "Somewhere", placeCountry = Just "Iceland"} `shouldBe` "Iceland"
      placeLine CityRegion emptyPlace {placeLabel = "On location"} `shouldBe` "On location"
    it "leaves out a part that is present but blank" $
      placeLine CityRegion boston {placeRegion = Just "  "} `shouldBe` "Boston"

  describe "a place as postal lines" $ do
    it "prints name, street, locality with postcode, and country" $
      postalLines office `shouldBe` ["Tweag", "1 Main Street", "Boston, MA 02108", "United States"]
    it "prints the label when the place has no parts" $
      postalLines emptyPlace {placeLabel = "Stage 4"} `shouldBe` ["Stage 4"]

  describe "the user's own address" $ do
    it "is not printed unless the user says how much to print" $ do
      homeLines Nothing (Just office) `shouldBe` []
      homeLines (Just HomeHidden) (Just office) `shouldBe` []
    it "prints one line with no street and no postcode at city detail" $
      homeLines (Just HomeCity) (Just office) `shouldBe` ["Boston, MA"]
    it "prints the postal lines without the place's name at full detail" $
      homeLines (Just HomeFull) (Just office) `shouldBe` ["1 Main Street", "Boston, MA 02108", "United States"]

  describe "what is wrong with a place" $ do
    it "accepts a searched place and a place with only a label" $ do
      placeProblems "The entry's" boston `shouldBe` []
      placeProblems "The entry's" emptyPlace {placeLabel = "On location"} `shouldBe` []
    it "refuses no label, a bad country code, coordinates out of range and half a coordinate" $ do
      length (placeProblems "The entry's" boston {placeLabel = " "}) `shouldBe` 1
      length (placeProblems "The entry's" boston {placeCountryCode = Just "usa"}) `shouldBe` 1
      length (placeProblems "The entry's" boston {placeLat = Just 91}) `shouldBe` 1
      length (placeProblems "The entry's" boston {placeLon = Nothing}) `shouldBe` 1
    it "is applied when an entry is saved" $ do
      let e = (entry 20 Employment [] Undated) {entryPlace = Just boston {placeLabel = ""}}
      decide templates baseLibrary (EntrySaved e) `shouldNotBe` []
      decide templates baseLibrary (EntrySaved e {entryPlace = Just boston}) `shouldBe` []

  describe "dates in a date style" $ do
    let range = Dated (inMonth 2020 3) (Until (inMonth 2021 11))
    it "writes each style" $ do
      dateText MonthShort range `shouldBe` "Mar 2020 to Nov 2021"
      dateText MonthLong range `shouldBe` "March 2020 to November 2021"
      dateText MonthNumeric range `shouldBe` "03/2020 to 11/2021"
      dateText YearsOnly range `shouldBe` "2020 to 2021"
    it "writes one point for a range that starts and ends at the same point" $ do
      dateText MonthShort (Dated (inMonth 2020 3) (Until (inMonth 2020 3))) `shouldBe` "Mar 2020"
      dateText YearsOnly (Dated (inMonth 2020 3) (Until (inMonth 2020 9))) `shouldBe` "2020"
    it "writes a year-only date as the year in every style, an open range to Present, and nothing when undated" $ do
      [dateText s (Dated (yearOnly 2014) (Until (yearOnly 2014))) | s <- [minBound .. maxBound]] `shouldBe` replicate 4 "2014"
      dateText MonthShort (Dated (inMonth 2020 3) Present) `shouldBe` "Mar 2020 to Present"
      dateText MonthLong Undated `shouldBe` ""

  describe "a style sheet" $ do
    it "is the paper, scale, colour and fonts of the style" $
      styleSheet (Style A4 Compact Navy MixedFonts CityRegion MonthShort)
        `shouldBe` StyleSheet "a4" 210.0 297.0 0.92 "#1f3a5f" (Just "Source Serif 4") (Just "Inter")
    it "leaves the fonts to the template by default" $
      (sheetBodyFont defaultSheet, sheetHeadFont defaultSheet, sheetPaper defaultSheet, sheetScale defaultSheet)
        `shouldBe` (Nothing, Nothing, "us-letter", 1.0)
    it "gives every accent a colour of its own" $ do
      let colours = map accentHex [minBound .. maxBound]
      length colours `shouldBe` length (Map.fromList [(c, ()) | c <- colours])

  describe "resolution" $ do
    let jobs = section 50 [Employment] QTrue 9 9
        job = (entry 20 Employment [] (Dated (inMonth 2020 3) Present)) {entryLocation = Just "typed by hand"}
        resolveOne e profile recipient =
          resolveWith 7 (build [EntrySaved e]) profile (target [] general [general]) Map.empty emptyOverride recipient
        firstEntry doc = case [e | s <- rdSections doc, EntriesBody es <- [rsBody s], e <- es] of
          (e : _) -> e
          [] -> error "no entry"
    it "prints a structured place in place of the free text" $ do
      reLocation (firstEntry (resolveOne job (resumeProfile [jobs]) Nothing)) `shouldBe` Just "typed by hand"
      reLocation (firstEntry (resolveOne job {entryPlace = Just boston} (resumeProfile [jobs]) Nothing)) `shouldBe` Just "Boston, MA"
    it "writes places and dates as the profile's style says" $ do
      let style = defaultStyle {stylePlaces = CityRegionCountry, styleDates = MonthLong}
          e = firstEntry (resolveOne job {entryPlace = Just boston} (styled style [jobs]) Nothing)
      reLocation e `shouldBe` Just "Boston, MA, United States"
      reDateText e `shouldBe` Just "March 2020 to Present"
    it "carries the style sheet, and the default one for a profile with no style" $ do
      rdStyle (resolveOne job (resumeProfile [jobs]) Nothing) `shouldBe` Just defaultSheet
      (sheetAccent <$> rdStyle (resolveOne job (styled defaultStyle {styleAccent = Teal} [jobs]) Nothing)) `shouldBe` Just "#0f4c5c"
    it "prints the recipient's address as postal lines and no home address by default" $ do
      let r = Recipient "Tweag" "Engineer" Nothing (fromGregorian 2026 12 19) (Just office)
          doc = resolveOne job (resumeProfile [jobs]) (Just r)
      rdRecipientAddress doc `shouldBe` Just ["Tweag", "1 Main Street", "Boston, MA 02108", "United States"]
      rdAddress doc `shouldBe` Just []
    it "prints the home address to the detail the identity sets" $ do
      let lib = build [IdentitySet (Identity "Harry" [] (Just office) (Just HomeCity)), EntrySaved job]
          doc = resolveWith 7 lib (resumeProfile [jobs]) (target [] general [general]) Map.empty emptyOverride Nothing
      rdAddress doc `shouldBe` Just ["Boston, MA"]
    it "is deterministic with a style and places" $ do
      let once = resolveOne job {entryPlace = Just boston} (styled defaultStyle {styleAccent = Rust} [jobs]) Nothing
      encode once `shouldBe` encode (resolveOne job {entryPlace = Just boston} (styled defaultStyle {styleAccent = Rust} [jobs]) Nothing)

  describe "wire format" $ do
    it "the closed sets are constructor names" $ do
      A4 `is` "\"A4\""
      Compact `is` "\"Compact\""
      Burgundy `is` "\"Burgundy\""
      MixedFonts `is` "\"MixedFonts\""
      CityRegionCountry `is` "\"CityRegionCountry\""
      MonthNumeric `is` "\"MonthNumeric\""
      HomeCity `is` "\"HomeCity\""
    it "a style" $
      defaultStyle
        `is` "{\"stylePaper\":\"Letter\",\"styleDensity\":\"Regular\",\"styleAccent\":\"Ink\",\"styleFonts\":\"TemplateFonts\",\"stylePlaces\":\"CityRegion\",\"styleDates\":\"MonthShort\"}"
    it "a style sheet" $
      defaultSheet
        `is` "{\"sheetPaper\":\"us-letter\",\"sheetPageWidth\":215.9,\"sheetPageHeight\":279.4,\"sheetScale\":1,\"sheetAccent\":\"#111111\",\"sheetBodyFont\":null,\"sheetHeadFont\":null}"
    it "a place" $
      emptyPlace {placeLabel = "Boston", placeCity = Just "Boston", placeLat = Just 42.5, placeLon = Just (-71)}
        `is` "{\"placeLabel\":\"Boston\",\"placeName\":null,\"placeStreet\":null,\"placeCity\":\"Boston\",\"placeRegion\":null,\"placePostcode\":null,\"placeCountry\":null,\"placeCountryCode\":null,\"placeLat\":42.5,\"placeLon\":-71,\"placeSource\":null}"

  describe "what was stored before version 2 still reads" $ do
    it "an identity with no address" $
      decode "{\"identityName\":\"Harry\",\"identityContacts\":[]}" `shouldBe` Just (Identity "Harry" [] Nothing Nothing)
    it "an entry with no place" $
      (entryPlace <$> decode "{\"entryId\":\"00000000-0000-0000-0000-000000000014\",\"entryKind\":\"Employment\",\"entryTitle\":\"Entry\",\"entryOrganisation\":null,\"entryLocation\":\"Boston\",\"entryUrl\":null,\"entryDates\":{\"tag\":\"Undated\"},\"entryPriority\":null,\"entryTags\":[],\"entryDescription\":[],\"entryBullets\":[]}")
        `shouldBe` Just Nothing
    it "a profile with no style" $
      (profileStyle <$> decode "{\"profileId\":\"00000000-0000-0000-0000-000000000064\",\"profileName\":\"P\",\"profileDocument\":\"Resume\",\"profileTemplate\":\"ats-plain\",\"profileSections\":[]}")
        `shouldBe` Just Nothing
    it "a recipient with no address" $
      decode "{\"recipientCompany\":\"Tweag\",\"recipientRole\":\"Engineer\",\"recipientContact\":null,\"recipientDate\":\"2026-12-19\"}"
        `shouldBe` Just (Recipient "Tweag" "Engineer" Nothing (fromGregorian 2026 12 19) Nothing)
    it "a published document with no style, no addresses and no date text" $ do
      let old = "{\"rdKind\":\"Resume\",\"rdProfile\":\"00000000-0000-0000-0000-000000000064\",\"rdTarget\":\"00000000-0000-0000-0000-0000000000c8\",\"rdTemplate\":\"ats-plain\",\"rdPosition\":7,\"rdIdentity\":{\"identityName\":\"Harry\",\"identityContacts\":[]},\"rdRecipient\":null,\"rdSections\":[{\"rsId\":\"00000000-0000-0000-0000-000000000032\",\"rsHeading\":\"Work\",\"rsBody\":{\"tag\":\"EntriesBody\",\"contents\":[{\"reId\":\"00000000-0000-0000-0000-000000000014\",\"reKind\":\"Employment\",\"reTitle\":\"Entry\",\"reOrganisation\":null,\"reLocation\":null,\"reUrl\":null,\"reDates\":{\"tag\":\"Undated\"},\"reDescription\":null,\"reBullets\":[],\"reRoll\":[],\"reScore\":0,\"rePinned\":false}]}}],\"rdWarnings\":[],\"rdLint\":[]}"
          read' = decode old :: Maybe ResolvedDocument
      (rdStyle <$> read', rdAddress <$> read', rdRecipientAddress <$> read') `shouldBe` (Just Nothing, Just Nothing, Just Nothing)
