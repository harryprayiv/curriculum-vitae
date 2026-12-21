module Pages.People (page) where

import Prelude

import Data.Array (filter, find, null, snoc, sortWith)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith, trim)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks (cycle, (<#~>))
import Effect (Effect)
import Store (Notice(..), Store)
import Types.Api (LibraryView)
import Types.Core (Id(..), Person, ReferenceStatus(..), entryKindName, unId)
import Types.Events (Command(..))
import UI.Field (areaField, button, checkField, dangerButton, selectField, smallButton, textField)
import UI.Shell as Shell
import UI.Tags (tagName, tagPicker)
import Effect.Now (nowDate)
import UI.DatePick (dayPicker)
import Utils.Format (dayText, parseDay)
import Utils.Hot (newHot, part, whole)
import Utils.UUID (newId)

-- People the user has worked with: references and anyone else worth
-- keeping track of. A person who agreed to be a reference can appear in a
-- references section. Their email and phone reach published documents and
-- share links only when "Contact details may be published" is ticked.
page :: Store -> Effect Nut
page store = do
  today <- dayText <$> nowDate
  panel <- newHot (mempty :: Nut)
  let
    close = panel.push mempty

    open :: LibraryView -> Person -> Boolean -> Effect Unit
    open library person isNew = do
      draft <- newHot person
      -- The agreed date is typed as text and checked on Save.
      agreedOn <- newHot case person.personReference of
        Agreed day -> day
        _ -> ""
      let
        save = do
          p <- draft.read
          day <- agreedOn.read
          case p.personReference of
            Agreed _ -> case parseDay day of
              Nothing -> store.say (Bad "Choose the day they agreed.")
              Just _ -> store.send [ PersonSaved p { personReference = Agreed (trim day) } ] close
            _ -> store.send [ PersonSaved p ] close
      panel.push $ draft.poll <#~> \current ->
        let
          all = whole draft current
          worked = part all _.personEntries (\es p -> p { personEntries = es })
          titleOf e = maybe "a deleted entry" (\x -> x.entryTitle <> " (" <> entryKindName x.entryKind <> ")") (find (\x -> x.entryId == e) library.viewEntries)
          statusName = case current.personReference of
            NotAsked -> "not-asked"
            Agreed _ -> "agreed"
            Declined -> "declined"
        in
          Shell.card
            [ Shell.heading (if isNew then "New person" else "Edit person")
            , Shell.row
                [ textField "Name" current.personName (\t -> all.quiet (_ { personName = t }))
                , textField "How you know them" current.personRelationship (\t -> all.quiet (_ { personRelationship = t }))
                ]
            , Shell.row
                [ textField "Title" (fromMaybe "" current.personTitle) (\t -> all.quiet (_ { personTitle = Shell.optional t }))
                , textField "Organisation" (fromMaybe "" current.personOrganisation) (\t -> all.quiet (_ { personOrganisation = Shell.optional t }))
                , textField "Email" (fromMaybe "" current.personEmail) (\t -> all.quiet (_ { personEmail = Shell.optional t }))
                , textField "Phone" (fromMaybe "" current.personPhone) (\t -> all.quiet (_ { personPhone = Shell.optional t }))
                ]
            , Shell.row
                [ selectField "Reference"
                    [ { value: "not-asked", label: "not asked" }
                    , { value: "agreed", label: "agreed" }
                    , { value: "declined", label: "declined" }
                    ]
                    statusName
                    ( \v -> all.loud \p -> p
                        { personReference = case v of
                            "agreed" -> Agreed ""
                            "declined" -> Declined
                            _ -> NotAsked
                        }
                    )
                , case current.personReference of
                    Agreed _ -> agreedOn.poll <#~> \day -> dayPicker "Agreed on" today day agreedOn.poke
                    _ -> D.span_ []
                , checkField "Contact details may be published" current.personShareContact
                    (\b -> all.quiet (_ { personShareContact = b }))
                ]
            , Shell.muted "Leave contact details unticked unless this person said they may appear in documents you publish. Published documents are what share links serve."
            , D.h3_ [ text_ "Worked together on" ]
            , D.div_
                ( current.personEntries <#> \e ->
                    Shell.row [ text_ (titleOf e), smallButton "Remove" (worked.loud (filter (_ /= e))) ]
                )
            , selectField "Add an entry"
                ( [ { value: "", label: "choose an entry" } ]
                    <>
                      ( sortWith _.label
                          ( filter (\e -> not (Array.elem e.entryId current.personEntries)) library.viewEntries <#> \e ->
                              { value: unId e.entryId, label: e.entryTitle <> " (" <> entryKindName e.entryKind <> ")" }
                          )
                      )
                )
                ""
                (\v -> when (v /= "") (worked.loud \es -> Array.nub (snoc es (Id v))))
            , D.h3_ [ text_ "Tags" ]
            , tagPicker store (part all _.personTags (\t p -> p { personTags = t }))
            , areaField "Notes" current.personNotes (\t -> all.quiet (_ { personNotes = t }))
            , Shell.row
                ( [ button "Save" save
                  , button "Cancel" close
                  ]
                    <>
                      if isNew then []
                      else [ dangerButton "Delete person" (store.send [ PersonDeleted current.personId ] close) ]
                )
            ]

    create library = do
      personId <- newId
      open library
        { personId
        , personName: ""
        , personRelationship: ""
        , personTitle: Nothing
        , personOrganisation: Nothing
        , personEmail: Nothing
        , personPhone: Nothing
        , personNotes: ""
        , personTags: []
        , personEntries: []
        , personReference: NotAsked
        , personShareContact: false
        }
        true

    referenceText = case _ of
      NotAsked -> ""
      Agreed day -> "reference, agreed " <> day
      Declined -> "declined to be a reference"
  pure $ Shell.page "People"
    [ Shell.whenLoaded store \library ->
        D.div_
          [ button "New person" (create library)
          , if null library.viewPeople then Shell.muted "No people yet."
            else
              D.table [ DA.klass_ "list" ]
                [ D.tbody_
                    ( sortWith _.personName library.viewPeople <#> \p ->
                        D.tr_
                          [ D.td_
                              [ D.strong_ [ text_ p.personName ]
                              , text_ (" " <> joinWith ", " (Array.catMaybes [ p.personTitle, p.personOrganisation ]))
                              , D.div [ DA.klass_ "row-tags" ] [ text_ (joinWith ", " (tagName library.viewTags <$> p.personTags)) ]
                              ]
                          , D.td_ [ text_ p.personRelationship ]
                          , D.td_ [ text_ (referenceText p.personReference) ]
                          , D.td_ [ text_ (if p.personShareContact then "contact may be published" else "") ]
                          , D.td_ [ smallButton "Edit" (open library p false) ]
                          ]
                    )
                ]
          ]
    , D.div [ DA.klass_ "panel" ] [ cycle panel.poll ]
    ]
