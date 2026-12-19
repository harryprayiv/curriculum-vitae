module Pages.Entries (page) where

import Prelude

import API.Editor as Api
import Data.Array (deleteAt, elem, filter, find, index, insertAt, length, mapMaybe, mapWithIndex, null, snoc, sortWith, updateAt)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (Pattern(..), contains, toLower)
import Data.Tuple (Tuple(..))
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
import Types.Compose (LintWarning)
import Types.Core (Bullet, BulletT, DateRange(..), Entry, Id, ItemRef(..), RangeEnd(..), entryKindName, entryKinds, unId)
import Types.Events (Command(..))
import Types.RemoteData (RemoteData(..))
import UI.Field (button, checkField, dangerButton, intField, selectField, smallButton, textField)
import UI.Shell as Shell
import UI.Tags (tagPicker)
import UI.Variants (variantsEditor)
import Utils.Format (formatDates, monthText, parseMonth)
import Utils.Hot (Slot, newHot, part, whole)
import Utils.UUID (newId)
import Yoga.JSON (writeJSON)

-- The entry being edited, with its bullets. Month boxes hold text so a
-- half-typed month is not an error until Save.
type Draft =
  { entry :: Entry
  , bullets :: Array Bullet
  , removed :: Array (Id BulletT)
  , isNew :: Boolean
  , dated :: Boolean
  , start :: String
  , finish :: String
  , ongoing :: Boolean
  }

draftOf :: LibraryView -> Entry -> Boolean -> Draft
draftOf library entry isNew =
  { entry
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
  where
  entry = draft.entry { entryDates = dates }

page :: Store -> Effect Nut
page store = do
  panel <- newHot (mempty :: Nut)
  lint <- newHot ([] :: Array LintWarning)
  let
    close = panel.push mempty

    refreshLint = ask store Api.lint lint.push

    open :: LibraryView -> Entry -> Boolean -> Effect Unit
    open library entry isNew = do
      draft <- newHot (draftOf library entry isNew)
      panel.push (editor library draft)

    create library kind = do
      entryId <- newId
      for_ (find _.registerIsDefault library.viewRegisters) \general ->
        open library
          { entryId
          , entryKind: kind
          , entryTitle: ""
          , entryOrganisation: Nothing
          , entryLocation: Nothing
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
        Nothing -> store.say (Bad "Dates need a start month as YYYY-MM, and an end month unless the entry is ongoing.")
        Just dates -> store.send (commandsFor current dates) (close *> refreshLint)

    -- The editor shows the registers as they were when it was opened. It is
    -- not rebuilt when the library is read again, because a rebuild would
    -- show the form as it was before the text typed since.
    editor library draft = draft.poll <#~> \current ->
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
              [ textField "Location" (Shell.present current.entry.entryLocation)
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
                      [ textField "Start (YYYY-MM)" current.start (\t -> all.quiet (_ { start = t }))
                      , checkField "Ongoing" current.ongoing (\b -> all.loud (_ { ongoing = b }))
                      ]
                        <>
                          if current.ongoing then []
                          else [ textField "End (YYYY-MM)" current.finish (\t -> all.quiet (_ { finish = t })) ]
              )
          , D.h3_ [ text_ "Tags" ]
          , tagPicker store (field _.entryTags (\t e -> e { entryTags = t }))
          , D.h3_ [ text_ "Description" ]
          , variantsEditor library.viewRegisters (field _.entryDescription (\v e -> e { entryDescription = v }))
          , D.h3_ [ text_ "Bullets" ]
          , D.div_ (mapWithIndex (bulletEditor library all current) current.bullets)
          , button "Add bullet" (addBullet all)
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
  pure $ Deku.do
    setSearch /\ search <- useHot ""
    setKind /\ kind <- useHot ""
    Shell.page "Entries"
      [ Shell.row
          [ D.input [ DA.xtype_ "text", DA.placeholder_ "Search entries", DL.valueOn_ DL.input setSearch ] []
          , selectField "Kind"
              ([ { value: "", label: "all kinds" } ] <> (entryKinds <#> \k -> { value: entryKindName k, label: entryKindName k }))
              ""
              setKind
          ]
      , Shell.whenLoaded store \library ->
          D.div_
            [ Shell.row
                ( [ Shell.muted "New:" ] <> (entryKinds <#> \k -> smallButton (entryKindName k) (create library k))
                )
            , (Tuple <$> search <*> kind) <#~> \(Tuple q wantedKind) ->
                D.table [ DA.klass_ "list" ]
                  [ D.tbody_
                      ( sortWith _.entryTitle library.viewEntries
                          # filter
                              ( \e -> (wantedKind == "" || entryKindName e.entryKind == wantedKind)
                                  && contains (Pattern (toLower q)) (toLower (e.entryTitle <> " " <> Shell.present e.entryOrganisation))
                              )
                          <#> \e ->
                            D.tr_
                              [ D.td_ [ text_ (entryKindName e.entryKind) ]
                              , D.td_ [ D.strong_ [ text_ e.entryTitle ], text_ (" " <> Shell.present e.entryOrganisation) ]
                              , D.td_ [ text_ (formatDates e.entryDates) ]
                              , D.td_ [ text_ (show (length e.entryBullets) <> " bullets") ]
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
      , D.div [ DA.klass_ "panel" ] [ cycle panel.poll ]
      ]

