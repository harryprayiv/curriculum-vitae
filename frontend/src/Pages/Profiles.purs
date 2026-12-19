module Pages.Profiles (page) where

import Prelude

import Data.Array (delete, deleteAt, elem, filter, head, index, insertAt, length, mapWithIndex, snoc, sortWith, updateAt)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks (cycle, (<#~>))
import Effect (Effect)
import Store (Store)
import Types.Api (LibraryView)
import Types.Compose (Binding(..), Profile, Query(..), Section)
import Types.Core (DocumentKind(..), documentKindName, entryKindName, entryKinds)
import Types.Events (Command(..))
import UI.Field (button, checkField, dangerButton, intField, selectField, smallButton, textField)
import UI.QueryEditor (describeQuery, queryEditor)
import UI.Shell as Shell
import Utils.Hot (Slot, newHot, part, whole)
import Utils.UUID (newId)

-- A Profile is structure only: which sections, in which order, each with a
-- query and limits, and which template. It says nothing about audience;
-- that is the Target.
page :: Store -> Effect Nut
page store = do
  panel <- newHot (mempty :: Nut)
  let
    close = panel.push mempty

    templatesFor :: LibraryView -> DocumentKind -> Array { value :: String, label :: String }
    templatesFor library kind =
      filter (\t -> elem kind t.templateDocuments) library.viewTemplates <#> \t ->
        { value: t.templateId, label: t.templateName <> if t.templateAtsSafe then " (ATS-safe)" else "" }

    create library kind = do
      profileId <- newId
      for_ (head (templatesFor library kind)) \template ->
        open library
          { profileId
          , profileName: ""
          , profileDocument: kind
          , profileTemplate: template.value
          , profileSections: []
          }
          true

    open :: LibraryView -> Profile -> Boolean -> Effect Unit
    open library profile isNew = do
      draft <- newHot profile
      panel.push $ draft.poll <#~> \current ->
        let
          all = whole draft current
          sections = part all _.profileSections (\s p -> p { profileSections = s })

          addSection = do
            sectionId <- newId
            sections.loud \existing ->
              snoc existing
                { sectionId
                , sectionHeading: ""
                , sectionBinding: case current.profileDocument of
                    Resume -> BindEntries []
                    CoverLetter -> BindParagraphs
                , sectionQuery: QTrue
                , sectionMaxEntries: 5
                , sectionMaxBullets: 4
                }
        in
          Shell.card
            [ Shell.heading
                ( (if isNew then "New " else "Edit ")
                    <> case current.profileDocument of
                      Resume -> "resume profile"
                      CoverLetter -> "cover letter profile"
                )
            , Shell.row
                [ textField "Name" current.profileName (\t -> all.quiet (_ { profileName = t }))
                , selectField "Template" (templatesFor library current.profileDocument) current.profileTemplate
                    (\t -> all.quiet (_ { profileTemplate = t }))
                ]
            , D.h3_ [ text_ "Sections" ]
            , D.div_ (mapWithIndex (sectionEditor library sections (length current.profileSections)) current.profileSections)
            , button "Add section" addSection
            , Shell.row
                ( [ button "Save" (draft.read >>= \p -> store.send [ ProfileSaved p ] close)
                  , button "Cancel" close
                  ]
                    <>
                      if isNew then []
                      else [ dangerButton "Delete profile" (store.send [ ProfileDeleted current.profileId ] close) ]
                )
            ]

    sectionEditor :: LibraryView -> Slot (Array Section) -> Int -> Int -> Section -> Nut
    sectionEditor library sections count i section =
      let
        this = part sections (\all -> fromMaybe section (index all i)) (\s all -> fromMaybe all (updateAt i s all))
        move delta = sections.loud \all -> fromMaybe all do
          s <- index all i
          without <- deleteAt i all
          insertAt (i + delta) s without
        toggle kind on = this.loud \s -> case s.sectionBinding of
          BindEntries kinds -> s { sectionBinding = BindEntries (if on then snoc (delete kind kinds) kind else delete kind kinds) }
          BindParagraphs -> s
      in
        D.div [ DA.klass_ "section-editor" ]
          [ Shell.row
              [ textField "Heading" section.sectionHeading (\t -> this.quiet (_ { sectionHeading = t }))
              , intField "Maximum entries" (Just section.sectionMaxEntries)
                  (\n -> this.quiet (_ { sectionMaxEntries = fromMaybe 0 n }))
              , case section.sectionBinding of
                  BindEntries _ ->
                    intField "Maximum bullets per entry" (Just section.sectionMaxBullets)
                      (\n -> this.quiet (_ { sectionMaxBullets = fromMaybe 0 n }))
                  BindParagraphs -> D.span_ []
              , smallButton "Up" (when (i > 0) (move (-1)))
              , smallButton "Down" (when (i < count - 1) (move 1))
              , smallButton "Remove section" (sections.loud \all -> fromMaybe all (deleteAt i all))
              ]
          , case section.sectionBinding of
              BindEntries kinds ->
                D.div [ DA.klass_ "kinds" ]
                  (entryKinds <#> \k -> checkField (entryKindName k) (elem k kinds) (toggle k))
              BindParagraphs -> Shell.muted "Binds paragraphs."
          , D.div_
              [ Shell.muted "Include items whose tags satisfy:"
              , queryEditor library.viewTags (part this _.sectionQuery (\q s -> s { sectionQuery = q }))
              ]
          , Shell.muted "A section with nothing in it is left out of the document."
          ]
  pure $ Shell.page "Profiles"
    [ Shell.whenLoaded store \library ->
        D.div_
          [ Shell.row
              [ button "New resume profile" (create library Resume)
              , button "New cover letter profile" (create library CoverLetter)
              ]
          , D.table [ DA.klass_ "list" ]
              [ D.tbody_
                  ( sortWith _.profileName library.viewProfiles <#> \p ->
                      D.tr_
                        [ D.td_ [ D.strong_ [ text_ p.profileName ] ]
                        , D.td_ [ text_ (documentKindName p.profileDocument) ]
                        , D.td_
                            [ text_
                                ( joinWith "; "
                                    ( p.profileSections <#> \s ->
                                        s.sectionHeading <> ": " <> describeQuery library.viewTags s.sectionQuery
                                    )
                                )
                            ]
                        , D.td_ [ smallButton "Edit" (open library p false) ]
                        ]
                  )
              ]
          ]
    , D.div [ DA.klass_ "panel" ] [ cycle panel.poll ]
    ]

