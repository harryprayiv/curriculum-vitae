module UI.Tags
  ( tagPicker
  , tagName
  ) where

import Prelude

import Data.Array (delete, elem, filter, find, null, snoc, take)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), contains, toLower, trim)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Deku.Do as Deku
import Deku.Hooks (useHot, (<#~>))
import FRP.Poll (Poll)
import Store (Store, loaded)
import Types.Core (Id, Namespace(..), Tag, TagT, namespaceLabel, namespaceName, namespaces, tagLabel)
import Types.Events (Command(..))
import UI.Field (selectField, smallButton)
import Utils.Hot (Slot)
import Utils.UUID (newId)

tagName :: Array Tag -> Id TagT -> String
tagName tags t = maybe "(deleted tag)" tagLabel (find (\tag -> tag.tagId == t) tags)

-- Choose tags for an item. The list always comes from the Tag records, with
-- a search box, so a tag is never retyped from memory. Text that matches no
-- tag offers to create one; that is its own command, sent on its own, and
-- the new tag then appears in the list to be picked.
tagPicker :: Store -> Slot (Array (Id TagT)) -> Nut
tagPicker store chosen = Deku.do
  setQuery /\ query <- useHot ""
  setNamespace /\ namespace <- useHot Skill
  let
    tags :: Poll (Array Tag)
    tags = _.viewTags <$> loaded store

    matching q all =
      take 12
        ( filter
            (\t -> not (elem t.tagId chosen.value) && contains (Pattern (toLower q)) (toLower (tagLabel t)))
            all
        )

    create ns value = do
      tagId <- newId
      store.send [ TagCreated { tagId, tagNamespace: ns, tagValue: value, tagGroup: Nothing } ] (pure unit)
  D.div [ DA.klass_ "tag-picker" ]
    [ tags <#~> \all ->
        D.div [ DA.klass_ "chips" ]
          ( chosen.value <#> \t ->
              D.span [ DA.klass_ "chip" ]
                [ text_ (tagName all t)
                , D.button
                    [ DA.klass_ "chip-x", DA.xtype_ "button", DL.click_ \_ -> chosen.loud (delete t) ]
                    [ text_ "x" ]
                ]
          )
    , D.input [ DA.xtype_ "text", DA.placeholder_ "Search tags", DL.valueOn_ DL.input setQuery ] []
    , (Tuple <$> query <*> tags) <#~> \(Tuple q all) ->
        let
          found = matching q all
          wanted = trim q
        in
          D.div [ DA.klass_ "tag-options" ]
            ( ( found <#> \t ->
                  smallButton (tagLabel t) (chosen.loud (\current -> if elem t.tagId current then current else snoc current t.tagId))
              )
                <>
                  if wanted /= "" && null (filter (\t -> toLower t.tagValue == toLower wanted) all) then
                    [ D.span [ DA.klass_ "tag-create" ]
                        [ selectField "No such tag. Create it in"
                            (namespaces <#> \n -> { value: namespaceName n, label: namespaceLabel n })
                            (namespaceName Skill)
                            (\name -> setNamespace (fromMaybe Skill (find (\n -> namespaceName n == name) namespaces)))
                        , namespace <#~> \ns ->
                            smallButton ("Create " <> namespaceLabel ns <> ":" <> wanted) (create ns wanted)
                        ]
                    ]
                  else []
            )
    ]
