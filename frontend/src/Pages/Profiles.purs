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
import Types.Core (DocumentKind(..), Namespace(..), documentKindName, entryKindName, entryKinds, namespaceLabel, namespaces)
import Types.Events (Command(..))
import UI.Field (button, checkField, dangerButton, intField, selectField, smallButton, textField)
import UI.QueryEditor (describeQuery, queryEditor)
import UI.OverflowField (overflowField)
import UI.Shell as Shell
import UI.StyleEditor (styleEditor)
import Types.Style (defaultStyle)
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
          , profileStyle: Nothing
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
                , sectionOverflow: Nothing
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
            , D.h3_ [ text_ "Style" ]
            , styleEditor (part all (\p -> fromMaybe defaultStyle p.profileStyle) (\s p -> p { profileStyle = Just s }))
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
          _ -> s
        toggleSpace space on = this.loud \s -> case s.sectionBinding of
          BindSkills b -> s { sectionBinding = BindSkills b { skillsNamespaces = if on then snoc (delete space b.skillsNamespaces) space else delete space b.skillsNamespaces } }
          _ -> s
        bindingName = case section.sectionBinding of
          BindEntries _ -> "entries"
          BindParagraphs -> "paragraphs"
          BindSkills _ -> "skills"
          BindReferences -> "references"
        -- Changing what a resume section is made of starts it fresh: entry
        -- kinds, or skill and tool tags, or references.
        rebind = case _ of
          "skills" -> this.loud (_ { sectionBinding = BindSkills { skillsNamespaces: [ Skill, Tool ], skillsEvidenced: true } })
          "references" -> this.loud (_ { sectionBinding = BindReferences })
          _ -> this.loud (_ { sectionBinding = BindEntries [] })
        limitLabel = case section.sectionBinding of
          BindSkills _ -> "Maximum skills"
          BindReferences -> "Maximum references"
          BindParagraphs -> "Maximum paragraphs"
          BindEntries _ -> "Maximum entries"
      in
        D.div [ DA.klass_ "section-editor" ]
          [ Shell.row
              [ textField "Heading" section.sectionHeading (\t -> this.quiet (_ { sectionHeading = t }))
              , if section.sectionBinding == BindParagraphs then D.span_ []
                else
                  selectField "Lists"
                    [ { value: "entries", label: "entries" }
                    , { value: "skills", label: "skills from tags" }
                    , { value: "references", label: "references" }
                    ]
                    bindingName
                    rebind
              , intField limitLabel (Just section.sectionMaxEntries)
                  (\n -> this.quiet (_ { sectionMaxEntries = fromMaybe 0 n }))
              , case section.sectionBinding of
                  BindEntries _ ->
                    intField "Maximum bullets per entry" (Just section.sectionMaxBullets)
                      (\n -> this.quiet (_ { sectionMaxBullets = fromMaybe 0 n }))
                  _ -> D.span_ []
              , smallButton "Up" (when (i > 0) (move (-1)))
              , smallButton "Down" (when (i < count - 1) (move 1))
              , smallButton "Remove section" (sections.loud \all -> fromMaybe all (deleteAt i all))
              ]
          , case section.sectionBinding of
              BindEntries _ -> overflowField "entries" (part this _.sectionOverflow (\o s -> s { sectionOverflow = o }))
              BindSkills _ -> overflowField "skills" (part this _.sectionOverflow (\o s -> s { sectionOverflow = o }))
              _ -> mempty
          , case section.sectionBinding of
              BindEntries kinds ->
                D.div [ DA.klass_ "kinds" ]
                  (entryKinds <#> \k -> checkField (entryKindName k) (elem k kinds) (toggle k))
              BindParagraphs -> Shell.muted "Binds paragraphs."
              BindSkills b ->
                D.div_
                  [ D.div [ DA.klass_ "kinds" ]
                      ( [ Shell.muted "Tags from:" ]
                          <> (namespaces <#> \n -> checkField (namespaceLabel n) (elem n b.skillsNamespaces) (toggleSpace n))
                      )
                  , checkField "Only skills that something in the document carries" b.skillsEvidenced
                      (\on -> this.loud \s -> case s.sectionBinding of
                          BindSkills x -> s { sectionBinding = BindSkills x { skillsEvidenced = on } }
                          _ -> s
                      )
                  , Shell.muted "Skills are ranked by the target's weights, then by how many entries in the document carry them, and printed one line per tag group. A tag the target weights below zero is left out."
                  ]
              BindReferences ->
                Shell.muted "Lists people who agreed to be references, those you worked with on the most entries in this document first. Contact details print only for people you allow."
          , D.div_
              [ Shell.muted case section.sectionBinding of
                  BindSkills _ -> "Include tags that on their own satisfy:"
                  BindReferences -> "Include people whose tags satisfy:"
                  _ -> "Include items whose tags satisfy:"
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

