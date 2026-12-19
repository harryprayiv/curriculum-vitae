module Pages.Paragraphs (page) where

import Prelude

import Data.Array (find, sortWith)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks (cycle, (<#~>))
import Effect (Effect)
import Store (Store)
import Types.Api (LibraryView)
import Types.Core (Paragraph)
import Types.Events (Command(..))
import UI.Field (button, dangerButton, intField, smallButton, textField)
import UI.Shell as Shell
import UI.Tags (tagPicker)
import UI.Variants (variantsEditor)
import Utils.Hot (newHot, part, whole)
import Utils.UUID (newId)

-- Cover letter paragraphs. They are tagged and have register variants like
-- entries, and are assembled by the same resolver, but they only ever
-- appear in cover letters.
page :: Store -> Effect Nut
page store = do
  panel <- newHot (mempty :: Nut)
  let
    close = panel.push mempty

    open :: LibraryView -> Paragraph -> Boolean -> Effect Unit
    open library paragraph isNew = do
      draft <- newHot paragraph
      panel.push $ draft.poll <#~> \current ->
        let
          all = whole draft current
        in
          Shell.card
            [ Shell.heading (if isNew then "New paragraph" else "Edit paragraph")
            , Shell.row
                [ textField "Label" current.paragraphLabel (\t -> all.quiet (_ { paragraphLabel = t }))
                , intField "Priority" current.paragraphPriority (\n -> all.quiet (_ { paragraphPriority = n }))
                ]
            , D.h3_ [ text_ "Tags" ]
            , tagPicker store (part all _.paragraphTags (\t p -> p { paragraphTags = t }))
            , D.h3_ [ text_ "Text" ]
            , variantsEditor library.viewRegisters (part all _.paragraphText (\v p -> p { paragraphText = v }))
            , Shell.row
                ( [ button "Save" (draft.read >>= \p -> store.send [ ParagraphSaved p ] close)
                  , button "Cancel" close
                  ]
                    <>
                      if isNew then []
                      else [ dangerButton "Delete paragraph" (store.send [ ParagraphDeleted current.paragraphId ] close) ]
                )
            ]

    create library = do
      paragraphId <- newId
      for_ (find _.registerIsDefault library.viewRegisters) \general ->
        open library
          { paragraphId
          , paragraphLabel: ""
          , paragraphTags: []
          , paragraphText: [ { variantRegister: general.registerId, variantText: "" } ]
          , paragraphPriority: Nothing
          }
          true
  pure $ Shell.page "Paragraphs"
    [ Shell.whenLoaded store \library ->
        D.div_
          [ button "New paragraph" (create library)
          , D.table [ DA.klass_ "list" ]
              [ D.tbody_
                  ( sortWith _.paragraphLabel library.viewParagraphs <#> \p ->
                      D.tr_
                        [ D.td_ [ D.strong_ [ text_ p.paragraphLabel ] ]
                        , D.td_ [ smallButton "Edit" (open library p false) ]
                        ]
                  )
              ]
          ]
    , D.div [ DA.klass_ "panel" ] [ cycle panel.poll ]
    ]
