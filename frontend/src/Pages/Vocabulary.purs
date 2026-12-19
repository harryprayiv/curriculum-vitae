module Pages.Vocabulary (page) where

import Prelude

import Data.Array (filter, find, length, null, sortWith)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (trim)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Deku.Hooks ((<#~>))
import Effect (Effect)
import Store (Store)
import Types.Api (LibraryView)
import Types.Core (Id, Namespace(..), Tag, TagT, namespaceLabel, namespaceName, namespaces, tagLabel, unId)
import Types.Events (Command(..))
import UI.Field (button, dangerButton, selectField, smallButton, textField)
import UI.Shell as Shell
import Utils.Hot (newHot)
import Utils.UUID (newId)

-- Tags and registers: the two vocabularies everything else refers to.
page :: Store -> Effect Nut
page store = do
  newTag <- newHot { namespace: Skill, value: "" }
  newRegister <- newHot ""
  merging <- newHot (Nothing :: Maybe { from :: Tag, into :: Tag })
  let
    done = pure unit

    createTag = do
      draft <- newTag.read
      tagId <- newId
      store.send [ TagCreated { tagId, tagNamespace: draft.namespace, tagValue: trim draft.value } ] done

    createRegister = do
      name <- newRegister.read
      registerId <- newId
      store.send [ RegisterSaved { registerId, registerName: trim name, registerIsDefault: false } ] done

    -- How many items carry the tag. Targets and section queries that name
    -- it also count as uses on the backend, which is what refuses a delete.
    uses :: LibraryView -> Id TagT -> Int
    uses library t =
      length (filter (\e -> find (_ == t) e.entryTags /= Nothing) library.viewEntries)
        + length (filter (\b -> find (_ == t) b.bulletTags /= Nothing) library.viewBullets)
        + length (filter (\p -> find (_ == t) p.paragraphTags /= Nothing) library.viewParagraphs)

    tagRow library tag =
      D.tr_
        [ D.td_ [ text_ (namespaceLabel tag.tagNamespace) ]
        , D.td_
            [ D.input
                [ DA.xtype_ "text"
                , DA.value_ tag.tagValue
                , DA.title_ "Change the text and leave the box to rename the tag everywhere"
                , DL.valueOn_ DL.change \v ->
                    when (trim v /= tag.tagValue) (store.send [ TagRenamed { eventTag: tag.tagId, eventValue: trim v } ] done)
                ]
                []
            ]
        , D.td_ [ text_ (show (uses library tag.tagId) <> " items") ]
        , D.td_
            [ selectField "Merge into"
                ( [ { value: "", label: "choose a tag" } ]
                    <> (filter (\t -> t.tagId /= tag.tagId) (sortWith tagLabel library.viewTags) <#> \t -> { value: unId t.tagId, label: tagLabel t })
                )
                ""
                ( \chosen -> for_ (find (\t -> unId t.tagId == chosen) library.viewTags) \into ->
                    merging.push (Just { from: tag, into })
                )
            ]
        , D.td_ [ smallButton "Delete" (store.send [ TagDeleted tag.tagId ] done) ]
        ]
  pure $ Shell.page "Tags and registers"
    [ Shell.card
        [ Shell.heading "Tags"
        , Shell.row
            [ selectField "Namespace"
                (namespaces <#> \n -> { value: namespaceName n, label: namespaceLabel n })
                (namespaceName Skill)
                ( \name -> newTag.read >>= \d ->
                    newTag.poke d { namespace = fromMaybe Skill (find (\n -> namespaceName n == name) namespaces) }
                )
            , textField "Value" "" (\v -> newTag.read >>= \d -> newTag.poke d { value = v })
            , button "Create tag" createTag
            ]
        , merging.poll <#~> case _ of
            Nothing -> D.div_ []
            Just m ->
              D.div [ DA.klass_ "notice" ]
                [ text_
                    ( "Merge " <> tagLabel m.from <> " into " <> tagLabel m.into
                        <> "? Every item, target weight and section query that uses the first will use the second, and the first is removed. "
                    )
                , dangerButton "Merge"
                    (store.send [ TagMerged { eventFrom: m.from.tagId, eventInto: m.into.tagId } ] (merging.push Nothing))
                , button "Cancel" (merging.push Nothing)
                ]
        , Shell.whenLoaded store \library ->
            if null library.viewTags then Shell.muted "No tags yet."
            else
              D.table [ DA.klass_ "list" ]
                [ D.tbody_ (sortWith tagLabel library.viewTags <#> tagRow library) ]
        ]
    , Shell.card
        [ Shell.heading "Registers"
        , Shell.muted "A register is an audience for phrasing. The default register is fixed: every item has a text in it."
        , Shell.row
            [ textField "Name" "" newRegister.poke
            , button "Create register" createRegister
            ]
        , Shell.whenLoaded store \library ->
            D.table [ DA.klass_ "list" ]
              [ D.tbody_
                  ( sortWith _.registerName library.viewRegisters <#> \r ->
                      D.tr_
                        [ D.td_
                            [ D.input
                                [ DA.xtype_ "text"
                                , DA.value_ r.registerName
                                , DL.valueOn_ DL.change \v ->
                                    when (trim v /= r.registerName) (store.send [ RegisterSaved r { registerName = trim v } ] done)
                                ]
                                []
                            ]
                        , D.td_ [ text_ (if r.registerIsDefault then "default" else "") ]
                        , D.td_
                            ( if r.registerIsDefault then []
                              else [ smallButton "Delete" (store.send [ RegisterDeleted r.registerId ] done) ]
                            )
                        ]
                  )
              ]
        ]
    ]
