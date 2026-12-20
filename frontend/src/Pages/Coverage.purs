module Pages.Coverage (page) where

import Prelude

import API.Editor as Api
import Data.Array (find, head, length, null)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.Hooks ((<#~>))
import Effect (Effect)
import Store (Store, ask, loaded)
import Types.Api (CoverageReport, LibraryView)
import Types.Core (ItemRef(..), tagLabel)
import UI.Field (button)
import UI.Shell as Shell
import Utils.Hot (newHot)

-- The coverage report: what in the library is unused, untagged, missing a
-- variant, never included, or pinned to no effect. The backend computes
-- it; this page only names the items.
page :: Store -> Effect Nut
page store = do
  report <- newHot (Nothing :: Maybe CoverageReport)
  let
    reload = ask store Api.coverage (report.push <<< Just)

    itemName :: LibraryView -> ItemRef -> String
    itemName library = case _ of
      EntryRef i -> maybe "a deleted entry" (\e -> "Entry: " <> e.entryTitle) (find (\e -> e.entryId == i) library.viewEntries)
      BulletRef i -> fromMaybe "a deleted bullet" do
        b <- find (\x -> x.bulletId == i) library.viewBullets
        v <- head b.bulletText
        pure ("Bullet: " <> v.variantText)
      ParagraphRef i ->
        maybe "a deleted paragraph" (\p -> "Paragraph: " <> p.paragraphLabel) (find (\x -> x.paragraphId == i) library.viewParagraphs)

    list :: String -> Array String -> Nut
    list title rows =
      Shell.card
        [ Shell.heading (title <> " (" <> show (length rows) <> ")")
        , if null rows then Shell.muted "None." else D.ul_ (rows <#> \r -> D.li_ [ text_ r ])
        ]
  reload
  pure $ Shell.page "Coverage"
    [ button "Recompute" reload
    , (Tuple <$> report.poll <*> loaded store) <#~> \(Tuple state library) -> case state of
        Nothing -> Shell.muted "Computing."
        Just r ->
          D.div_
            ( [ list "Tags no item carries"
                  (r.coverageUnusedTags <#> \t -> maybe "a deleted tag" tagLabel (find (\x -> x.tagId == t) library.viewTags))
              , list "Items with no tags" (itemName library <$> r.coverageUntagged)
              ]
                <>
                  ( r.coverageMissingVariants <#> \m ->
                      list
                        ( "Items with no text for the audience "
                            <> maybe "?" _.registerName (find (\x -> x.registerId == m.missingRegister) library.viewRegisters)
                        )
                        (itemName library <$> m.missingItems)
                  )
                <>
                  [ list "Items no profile and target pair includes" (itemName library <$> r.coverageNeverIncluded)
                  , list "Pins with no effect"
                      ( r.coverageIneffectivePins <#> \p ->
                          itemName library p.pinItem
                            <> " in "
                            <> maybe "?" _.profileName (find (\x -> x.profileId == p.pinProfile) library.viewProfiles)
                            <> " for "
                            <> maybe "?" _.targetName (find (\x -> x.targetId == p.pinTarget) library.viewTargets)
                      )
                  ]
            )
    ]
