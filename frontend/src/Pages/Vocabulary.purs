module Pages.Vocabulary (page) where

import Prelude

import Data.Array (elem, filter, find, length, null, snoc, sortWith)
import Data.Array as Array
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
import Store (Notice(..), Store)
import Types.Api (LibraryView)
import Types.Core (Id, Namespace(..), Tag, TagT, namespaceLabel, namespaceName, namespaces, tagLabel, unId)
import Types.Events (Command(..))
import UI.Field (button, checkField, dangerButton, selectField, smallButton, textField)
import UI.Shell as Shell
import Utils.Hot (newHot)
import Utils.UUID (newId)

-- Tags and audiences: the two vocabularies everything else refers to. An
-- audience is what the backend and the spec call a register: one wording
-- of an item for one kind of reader.
page :: Store -> Effect Nut
page store = do
  newTag <- newHot { namespace: Skill, value: "" }
  newAudience <- newHot ""
  merging <- newHot (Nothing :: Maybe { from :: Tag, into :: Tag })
  selected <- newHot ([] :: Array (Id TagT))
  groupText <- newHot ""
  let
    done = pure unit

    createTag = do
      draft <- newTag.read
      tagId <- newId
      store.send [ TagCreated { tagId, tagNamespace: draft.namespace, tagValue: trim draft.value, tagGroup: Nothing } ] done

    createAudience = do
      name <- newAudience.read
      registerId <- newId
      store.send [ RegisterSaved { registerId, registerName: trim name, registerIsDefault: false } ] done

    toggle t on = selected.read >>= \current ->
      selected.push (if on then Array.nub (snoc current t) else filter (_ /= t) current)

    -- Set or clear the group of every selected tag. A skills section prints
    -- each group on its own line under the group's name.
    setGroup = do
      tags <- selected.read
      g <- groupText.read
      if null tags then store.say (Bad "Select at least one tag.")
      else
        store.send
          [ TagsGrouped { eventTags: tags, eventGroup: if trim g == "" then Nothing else Just (trim g) } ]
          (selected.push [])

    -- How many items and people carry the tag. Targets, section queries
    -- and roll queries that name it also count as uses on the backend,
    -- which is what refuses a delete.
    uses :: LibraryView -> Id TagT -> Int
    uses library t =
      length (filter (\e -> elem t e.entryTags) library.viewEntries)
        + length (filter (\b -> elem t b.bulletTags) library.viewBullets)
        + length (filter (\p -> elem t p.paragraphTags) library.viewParagraphs)
        + length (filter (\p -> elem t p.personTags) library.viewPeople)

    tagRow library chosen tag =
      D.tr_
        [ D.td_ [ checkField "" (elem tag.tagId chosen) (toggle tag.tagId) ]
        , D.td_ [ text_ (namespaceLabel tag.tagNamespace) ]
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
        , D.td_ [ text_ (fromMaybe "" tag.tagGroup) ]
        , D.td_ [ text_ (show (uses library tag.tagId) <> " uses") ]
        , D.td_
            [ selectField "Merge into"
                ( [ { value: "", label: "choose a tag" } ]
                    <> (filter (\t -> t.tagId /= tag.tagId) (sortWith tagLabel library.viewTags) <#> \t -> { value: unId t.tagId, label: tagLabel t })
                )
                ""
                ( \chosenTag -> for_ (find (\t -> unId t.tagId == chosenTag) library.viewTags) \into ->
                    merging.push (Just { from: tag, into })
                )
            ]
        , D.td_ [ smallButton "Delete" (store.send [ TagDeleted tag.tagId ] done) ]
        ]
  pure $ Shell.page "Tags and audiences"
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
                        <> "? Every item, person, target weight and query that uses the first will use the second, and the first is removed. "
                    )
                , dangerButton "Merge"
                    (store.send [ TagMerged { eventFrom: m.from.tagId, eventInto: m.into.tagId } ] (merging.push Nothing))
                , button "Cancel" (merging.push Nothing)
                ]
        , selected.poll <#~> \chosen ->
            if null chosen then Shell.muted "Tick tags to give them a group. A skills section prints each group on its own line, such as \"Lighting control: grandMA3, ETC Eos\"."
            else
              Shell.row
                [ Shell.muted (show (length chosen) <> " selected")
                , textField "Group (empty to clear)" "" groupText.poke
                , button "Set group" setGroup
                , smallButton "Select none" (selected.push [])
                ]
        , Shell.whenLoaded store \library ->
            if null library.viewTags then Shell.muted "No tags yet."
            else
              selected.poll <#~> \chosen ->
                D.table [ DA.klass_ "list" ]
                  [ D.tbody_ (sortWith tagLabel library.viewTags <#> tagRow library chosen) ]
        ]
    , Shell.card
        [ Shell.heading "Audiences"
        , Shell.muted "An audience is one way of wording the same item for one kind of reader, such as Technical or Plain. Every description, bullet and paragraph has a text for the default audience and can have one for each other audience. A target picks the audience it prints, falling back through the order it lists. The default audience is fixed."
        , Shell.row
            [ textField "Name" "" newAudience.poke
            , button "Create audience" createAudience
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
