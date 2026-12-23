module Pages.Entries (page) where

import Prelude

import API.Editor as Api
import Data.Array (deleteAt, elem, filter, find, index, insertAt, length, mapMaybe, mapWithIndex, null, snoc, sortWith, updateAt)
import Data.Foldable (for_)
import Data.Array as Array
import Data.Date as Date
import Data.Enum (fromEnum)
import Effect.Now (nowDate)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), contains, joinWith, toLower)
import Data.Tuple.Nested ((/\))
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Deku.Do as Deku
import Deku.Hooks (cycle, useHot, (<#~>))
import Effect (Effect)
import Store (Notice(..), Store, ask)
import Types.Api (LibraryView)
import Types.Compose (LintWarning, Query(..), Roll, RollOrder(..))
import Types.Core (Bullet, BulletT, DateRange(..), Entry, EntryKind(..), EntryT, Id(..), ItemRef(..), RangeEnd(..), TagT, entryKindName, entryKinds, tagLabel, unId)
import Types.Events (Command(..))
import Types.RemoteData (RemoteData(..))
import UI.DatePick (monthPicker)
import UI.Field (button, checkField, dangerButton, intField, selectField, smallButton, textField)
import UI.ConvertLocations (convertLocations)
import UI.OverflowField (overflowField)
import Types.Place (PlaceSearchKind(..))
import UI.PlaceField (newPlaceSearch, placeField, tidyPlace)
import UI.Shell as Shell
import UI.QueryEditor (queryEditor)
import UI.Tags (tagName, tagPicker)
import UI.Variants (variantsEditor)
import Utils.Format (formatDates, monthText, parseMonth)
import Utils.Hot (Slot, newHot, part, whole)
import Utils.UUID (newId)
import Yoga.JSON (writeJSON)

-- The entry being edited, with its bullets. Date boxes hold text so a
-- half-typed date is not an error until Save. A date is YYYY-MM, or YYYY
-- when only the year is known.
type Draft =
  { entry :: Entry
  , bullets :: Array Bullet
  , removed :: Array (Id BulletT)
  , isNew :: Boolean
  , dated :: Boolean
  , start :: String
  , finish :: String
  , ongoing :: Boolean
  , roll :: Maybe Roll
  , hadRoll :: Boolean
  }

draftOf :: LibraryView -> Entry -> Boolean -> Draft
draftOf library entry isNew =
  { roll: existingRoll
  , hadRoll: isJust existingRoll
  , entry
  , bullets: mapMaybe (\b -> find (\x -> x.bulletId == b) library.viewBullets) entry.entryBullets
  , removed: []
  , isNew
  , dated: entry.entryDates /= Undated
  , start: case entry.entryDates of
      Dated s _ -> monthText s
      Undated -> ""
  , finish: case entry.entryDates of
      Dated _ (Until f) -> monthText f
      _ -> ""
  , ongoing: case entry.entryDates of
      Dated _ Present -> true
      _ -> false
  }
  where
  existingRoll = find (\r -> r.rollEntry == entry.entryId) library.viewRolls

-- A new roll lists every credit, newest first, twelve at most.
newRoll :: Id EntryT -> Roll
newRoll entryId =
  { rollEntry: entryId
  , rollKinds: [ Credit ]
  , rollQuery: QTrue
  , rollOrder: NewestFirst
  , rollMax: 12
  , rollMinDays: 0
  , rollPins: []
  , rollExclusions: []
  , rollOverflow: Nothing
  , rollHideYears: Nothing
  }

datesOf :: Draft -> Maybe DateRange
datesOf draft
  | not draft.dated = Just Undated
  | otherwise = do
      start <- parseMonth draft.start
      if draft.ongoing then Just (Dated start Present)
      else Dated start <<< Until <$> parseMonth draft.finish

-- The batch that saves a draft. A new entry is created empty first, because
-- a bullet needs its entry to exist. Removed bullets go, every remaining
-- bullet is saved, and the entry is saved last with the bullets in the
-- order shown. The backend takes the batch whole or not at all.
commandsFor :: Draft -> DateRange -> Array Command
commandsFor draft dates =
  (if draft.isNew then [ EntrySaved entry { entryBullets = [] } ] else [])
    <> (BulletDeleted <$> draft.removed)
    <> (BulletSaved <$> draft.bullets)
    <> [ EntrySaved entry { entryBullets = _.bulletId <$> draft.bullets } ]
    <> case draft.roll of
      Just r -> [ RollSaved r ]
      Nothing -> if draft.hadRoll then [ RollRemoved draft.entry.entryId ] else []
  where
  entry = draft.entry { entryDates = dates }

page :: Store -> Effect Nut
page store = do
  thisYear <- fromEnum <<< Date.year <$> nowDate
  panel <- newHot (mempty :: Nut)
  lint <- newHot ([] :: Array LintWarning)
  let
    close = panel.push mempty

    refreshLint = ask store Api.lint lint.push

    open :: LibraryView -> Entry -> Boolean -> Effect Unit
    open library entry isNew = do
      draft <- newHot (draftOf library entry isNew)
      places <- newPlaceSearch
      panel.push (editor library places draft)

    create library kind = do
      entryId <- newId
      for_ (find _.registerIsDefault library.viewRegisters) \general ->
        open library
          { entryId
          , entryKind: kind
          , entryTitle: ""
          , entryOrganisation: Nothing
          , entryLocation: Nothing
          , entryPlace: Nothing
          , entryUrl: Nothing
          , entryDates: Undated
          , entryPriority: Nothing
          , entryTags: []
          , entryDescription: [ { variantRegister: general.registerId, variantText: "" } ]
          , entryBullets: []
          }
          true

    save draft = do
      current <- draft.read
      case datesOf current of
        Nothing -> store.say (Bad "Dates need a start, as a month (2020-03) or a year alone (2020), and an end the same way unless the entry is ongoing.")
        Just dates ->
          store.send
            (commandsFor current { entry = current.entry { entryPlace = tidyPlace current.entry.entryPlace } } dates)
            (close *> refreshLint)

    -- The editor shows the registers as they were when it was opened. It is
    -- not rebuilt when the library is read again, because a rebuild would
    -- show the form as it was before the text typed since.
    editor library places draft = draft.poll <#~> \current ->
      let
        all = whole draft current
        entry = part all _.entry (\e d -> d { entry = e })
        field :: forall a. (Entry -> a) -> (a -> Entry -> Entry) -> Slot a
        field = part entry
      in
        Shell.card
          [ Shell.heading (if current.isNew then "New entry" else "Edit entry")
          , Shell.row
              [ selectField "Kind"
                  (entryKinds <#> \k -> { value: entryKindName k, label: entryKindName k })
                  (entryKindName current.entry.entryKind)
                  ( \name -> for_ (find (\k -> entryKindName k == name) entryKinds) \k ->
                      entry.quiet (_ { entryKind = k })
                  )
              , textField "Title" current.entry.entryTitle (\t -> entry.quiet (_ { entryTitle = t }))
              , textField "Organisation" (Shell.present current.entry.entryOrganisation)
                  (\t -> entry.quiet (_ { entryOrganisation = Shell.optional t }))
              ]
          , Shell.row
              [ placeField library.viewPlaceSearch "Place" places (field _.entryPlace (\p e -> e { entryPlace = p })) ]
          , Shell.row
              [ textField "Location as free text (printed only when no place is set)" (Shell.present current.entry.entryLocation)
                  (\t -> entry.quiet (_ { entryLocation = Shell.optional t }))
              , textField "URL" (Shell.present current.entry.entryUrl)
                  (\t -> entry.quiet (_ { entryUrl = Shell.optional t }))
              , intField "Priority" current.entry.entryPriority (\n -> entry.quiet (_ { entryPriority = n }))
              ]
          , Shell.row
              ( [ checkField "Dated" current.dated (\b -> all.loud (_ { dated = b })) ]
                  <>
                    if not current.dated then []
                    else
                      [ monthPicker "Start (month, or year alone)" current.start thisYear (\t -> all.quiet (_ { start = t }))
                      , checkField "Ongoing" current.ongoing (\b -> all.loud (_ { ongoing = b }))
                      ]
                        <>
                          if current.ongoing then []
                          else [ monthPicker "End (month, or year alone)" current.finish thisYear (\t -> all.quiet (_ { finish = t })) ]
              )
          , D.h3_ [ text_ "Tags" ]
          , tagPicker store (field _.entryTags (\t e -> e { entryTags = t }))
          , D.h3_ [ text_ "Description" ]
          , variantsEditor library.viewRegisters (field _.entryDescription (\v e -> e { entryDescription = v }))
          , D.h3_ [ text_ "Bullets" ]
          , D.div_ (mapWithIndex (bulletEditor library all current) current.bullets)
          , button "Add bullet" (addBullet all)
          , D.h3_ [ text_ "Entries listed under this one" ]
          , rollEditor library all current
          , lint.poll <#~> \warnings -> lintList current warnings
          , Shell.row
              ( [ button "Save" (save draft), button "Cancel" close ]
                  <>
                    if current.isNew then []
                    else
                      [ dangerButton "Delete entry" (store.send [ EntryDeleted current.entry.entryId ] close)
                      , smallButton "History" (showHistory current.entry.entryId)
                      ]
              )
          ]

    addBullet all = do
      bulletId <- newId
      library <- store.now
      case library of
        Success view -> for_ (find _.registerIsDefault view.viewRegisters) \general ->
          all.loud \d ->
            d
              { bullets = snoc d.bullets
                  { bulletId
                  , bulletEntry: d.entry.entryId
                  , bulletTags: []
                  , bulletText: [ { variantRegister: general.registerId, variantText: "" } ]
                  , bulletPriority: Nothing
                  , bulletPinned: false
                  }
              }
        _ -> pure unit

    bulletEditor library all current i bullet =
      let
        this :: Slot Bullet
        this = part all (\d -> fromMaybe bullet (index d.bullets i))
          (\b d -> d { bullets = fromMaybe d.bullets (updateAt i b d.bullets) })
        move delta = all.loud \d -> fromMaybe d do
          b <- index d.bullets i
          without <- deleteAt i d.bullets
          moved <- insertAt (i + delta) b without
          pure d { bullets = moved }
        remove = all.loud \d ->
          d
            { bullets = fromMaybe d.bullets (deleteAt i d.bullets)
            , removed = if isSaved bullet.bulletId then snoc d.removed bullet.bulletId else d.removed
            }
        isSaved b = not current.isNew && elem b current.entry.entryBullets
      in
        D.div [ DA.klass_ "bullet" ]
          [ variantsEditor library.viewRegisters (part this _.bulletText (\v b -> b { bulletText = v }))
          , tagPicker store (part this _.bulletTags (\t b -> b { bulletTags = t }))
          , Shell.row
              [ intField "Priority" bullet.bulletPriority (\n -> this.quiet (_ { bulletPriority = n }))
              , checkField "Always first in this entry" bullet.bulletPinned (\b -> this.quiet (_ { bulletPinned = b }))
              , smallButton "Up" (when (i > 0) (move (-1)))
              , smallButton "Down" (when (i < length current.bullets - 1) (move 1))
              , smallButton "Remove bullet" remove
              ]
          ]

    -- A roll prints other entries under this one, as the credits behind a
    -- job. Which entries it lists in a document is decided when the
    -- document is resolved; the composer preview shows the result.
    rollEditor library all current =
      let
        roll :: Slot Roll
        roll = part all (\d -> fromMaybe (newRoll d.entry.entryId) d.roll) (\r d -> d { roll = Just r })
        titleOf e = maybe "a deleted entry" _.entryTitle (find (\x -> x.entryId == e) library.viewEntries)
        others =
          sortWith _.label
            ( filter (\e -> e.entryId /= current.entry.entryId) library.viewEntries <#> \e ->
                { value: unId e.entryId, label: e.entryTitle <> " (" <> entryKindName e.entryKind <> ")" }
            )
        listed label ids remove =
          D.div_
            ( [ Shell.muted label ]
                <> (ids <#> \e -> Shell.row [ text_ (titleOf e), smallButton "Remove" (remove e) ])
            )
      in
        case current.roll of
          Nothing ->
            D.div_
              [ Shell.muted "Use this for a job whose credits should be listed under it in one compact line."
              , smallButton "List entries under this one" (all.loud (\d -> d { roll = Just (newRoll d.entry.entryId) }))
              ]
          Just r ->
            D.div [ DA.klass_ "roll-editor" ]
              [ Shell.row
                  ( [ Shell.muted "Kinds:" ]
                      <>
                        ( entryKinds <#> \k ->
                            checkField (entryKindName k) (elem k r.rollKinds)
                              ( \on -> roll.loud \x ->
                                  x { rollKinds = if on then Array.nub (Array.snoc x.rollKinds k) else filter (_ /= k) x.rollKinds }
                              )
                        )
                  )
              , Shell.muted "List the entries whose tags match:"
              , queryEditor library.viewTags (part roll _.rollQuery (\q x -> x { rollQuery = q }))
              , Shell.row
                  [ selectField "Order"
                      [ { value: "newest", label: "newest first" }, { value: "days", label: "most days worked first" } ]
                      (if r.rollOrder == MostDaysFirst then "days" else "newest")
                      (\v -> roll.quiet (_ { rollOrder = if v == "days" then MostDaysFirst else NewestFirst }))
                  , intField "At most" (Just r.rollMax) (\n -> roll.quiet (_ { rollMax = fromMaybe 0 n }))
                  , intField "Fewest days worked" (Just r.rollMinDays) (\n -> roll.quiet (_ { rollMinDays = fromMaybe 0 n }))
                  ]
              , overflowField "entries" (part roll _.rollOverflow (\o x -> x { rollOverflow = o }))
              , checkField "Leave the years out, and list titles only" (r.rollHideYears == Just true)
                  (\on -> roll.quiet (_ { rollHideYears = if on then Just true else Nothing }))
              , listed "Always listed:" r.rollPins (\e -> roll.loud \x -> x { rollPins = filter (_ /= e) x.rollPins })
              , selectField "Always list"
                  ([ { value: "", label: "choose an entry" } ] <> others)
                  ""
                  ( \v -> when (v /= "") $ roll.loud \x ->
                      x
                        { rollPins = Array.nub (Array.snoc x.rollPins (Id v))
                        , rollExclusions = filter (_ /= Id v) x.rollExclusions
                        }
                  )
              , listed "Never listed:" r.rollExclusions (\e -> roll.loud \x -> x { rollExclusions = filter (_ /= e) x.rollExclusions })
              , selectField "Never list"
                  ([ { value: "", label: "choose an entry" } ] <> others)
                  ""
                  ( \v -> when (v /= "") $ roll.loud \x ->
                      x
                        { rollExclusions = Array.nub (Array.snoc x.rollExclusions (Id v))
                        , rollPins = filter (_ /= Id v) x.rollPins
                        }
                  )
              , Shell.muted "Pinned entries ignore the tags and the day minimum. In a document, an entry shown in full, or listed by an earlier list, is not listed again. The composer preview shows the result."
              , smallButton "Stop listing entries under this one" (all.loud (_ { roll = Nothing }))
              ]

    lintList current warnings =
      let
        mine = filter
          ( \w -> w.lintItem == EntryRef current.entry.entryId
              || elem w.lintItem (BulletRef <<< _.bulletId <$> current.bullets)
          )
          warnings
      in
        if null mine then D.div_ []
        else D.ul [ DA.klass_ "lint" ] (mine <#> \w -> D.li_ [ text_ w.lintMessage ])

    showHistory entryId = ask store (Api.history (unId entryId)) \records ->
      panel.push
        ( Shell.card
            [ Shell.heading "History"
            , D.ul_
                ( records <#> \r ->
                    D.li_
                      [ D.strong_ [ text_ (show r.recordSeq <> " " <> r.recordType <> " " <> r.recordAt) ]
                      , D.pre_ [ text_ (writeJSON r.recordPayload) ]
                      ]
                )
            , button "Close" close
            ]
        )

  refreshLint
  -- Entries chosen for a bulk tag change, and the tags to add or remove.
  selected <- newHot ([] :: Array (Id EntryT))
  bulkTags <- newHot ([] :: Array (Id TagT))
  let
    toggleSelected e on = selected.read >>= \current ->
      selected.push (if on then Array.nub (snoc current e) else filter (_ /= e) current)

    -- One TagsApplied command for every selected entry. The selection is
    -- kept so a second change can follow; the chosen tags are cleared.
    applyTags adding = do
      items <- selected.read
      tags <- bulkTags.read
      if null items then store.say (Bad "Select at least one entry.")
      else if null tags then store.say (Bad "Choose at least one tag.")
      else
        store.send
          [ TagsApplied
              { eventItems: EntryRef <$> items
              , eventAdd: if adding then tags else []
              , eventRemove: if adding then [] else tags
              }
          ]
          (bulkTags.push [])
  pure $ Deku.do
    setSearch /\ search <- useHot ""
    setKind /\ kind <- useHot ""
    setTag /\ tagFilter <- useHot ""
    Shell.page "Entries"
      [ Shell.row
          [ D.input [ DA.xtype_ "text", DA.placeholder_ "Search entries", DL.valueOn_ DL.input setSearch ] []
          , selectField "Kind"
              ([ { value: "", label: "all kinds" } ] <> (entryKinds <#> \k -> { value: entryKindName k, label: entryKindName k }))
              ""
              setKind
          , Shell.whenLoaded store \library ->
              selectField "Tag"
                ( [ { value: "", label: "any tag" }, { value: "none", label: "no tags" } ]
                    <> (sortWith _.label (library.viewTags <#> \t -> { value: unId t.tagId, label: tagLabel t }))
                )
                ""
                setTag
          ]
      , Shell.whenLoaded store \library ->
          D.div_
            [ Shell.row
                ( [ Shell.muted "New:" ] <> (entryKinds <#> \k -> smallButton (entryKindName k) (create library k))
                )
            , if library.viewPlaceSearch /= SearchLocal then mempty
              else
                let
                  waiting = length (filter (\e -> e.entryPlace == Nothing && Shell.present e.entryLocation /= "") library.viewEntries)
                in
                  if waiting == 0 then mempty
                  else
                    Shell.row
                      [ Shell.muted (show waiting <> " entries have a location as text and no place.")
                      , smallButton "Convert location texts to places" (convertLocations store close >>= panel.push)
                      ]
            , selected.poll <#~> \chosen ->
                if null chosen then text_ ""
                else
                  Shell.card
                    [ Shell.heading (show (length chosen) <> " selected")
                    , Shell.muted "Choose tags, then add them to every selected entry or remove them from every selected entry. Bullets keep their own tags."
                    , bulkTags.poll <#~> \current -> tagPicker store (whole bulkTags current)
                    , Shell.row
                        [ button "Add to selected" (applyTags true)
                        , button "Remove from selected" (applyTags false)
                        , smallButton "Clear selection" (selected.push [])
                        ]
                    ]
            , ((\q k t s -> { q, k, t, s }) <$> search <*> kind <*> tagFilter <*> selected.poll) <#~> \v ->
                let
                  shown =
                    sortWith _.entryTitle library.viewEntries
                      # filter
                          ( \e -> (v.k == "" || entryKindName e.entryKind == v.k)
                              && contains (Pattern (toLower v.q)) (toLower (e.entryTitle <> " " <> Shell.present e.entryOrganisation))
                              && case v.t of
                                "" -> true
                                "none" -> null e.entryTags
                                t -> elem (Id t) e.entryTags
                          )
                in
                  D.div_
                    [ Shell.row
                        [ Shell.muted (show (length shown) <> " shown")
                        , smallButton "Select all shown" (selected.push (Array.nub (v.s <> (_.entryId <$> shown))))
                        , smallButton "Select none" (selected.push [])
                        ]
                    , D.table [ DA.klass_ "list" ]
                        [ D.tbody_
                            ( shown <#> \e ->
                                D.tr_
                                  [ D.td_ [ checkField "" (elem e.entryId v.s) (toggleSelected e.entryId) ]
                                  , D.td_ [ text_ (entryKindName e.entryKind) ]
                                  , D.td_
                                      [ D.strong_ [ text_ e.entryTitle ]
                                      , text_ (" " <> Shell.present e.entryOrganisation)
                                      , D.div [ DA.klass_ "row-tags" ] [ text_ (joinWith ", " (tagName library.viewTags <$> e.entryTags)) ]
                                      ]
                                  , D.td_ [ text_ (formatDates e.entryDates) ]
                                  , D.td_ [ text_ (show (length e.entryBullets) <> " bullets") ]
                                  , D.td_
                                      [ text_ case find (\c -> c.countEntry == e.entryId) library.viewDayCounts of
                                          Just c -> show c.countDays <> " days worked"
                                          Nothing -> ""
                                      ]
                                  , D.td_
                                      [ text_
                                          ( if isJust (find (\l -> l.linkInfoEntry == e.entryId) library.viewLinks) then "imported"
                                            else ""
                                          )
                                      ]
                                  , D.td_ [ smallButton "Edit" (open library e false) ]
                                  ]
                            )
                        ]
                    ]
            ]
      , D.div [ DA.klass_ "panel" ] [ cycle panel.poll ]
      ]

