module UI.QueryEditor
  ( queryEditor
  , describeQuery
  ) where

import Prelude

import Data.Array (deleteAt, find, head, index, mapWithIndex, snoc, sortWith, updateAt)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Types.Compose (Query(..))
import Types.Core (Namespace(..), Tag, namespaceLabel, namespaceName, namespaces, tagLabel, unId)
import UI.Field (selectField, smallButton)
import UI.Tags (tagName)
import Utils.Hot (Slot, part)

-- The query as a sentence, for lists.
describeQuery :: Array Tag -> Query -> String
describeQuery tags = case _ of
  QTrue -> "everything"
  QTag t -> tagName tags t
  QNamespace n -> "any " <> namespaceLabel n <> " tag"
  QAnd [] -> "everything"
  QAnd qs -> "(" <> joinWith " and " (describeQuery tags <$> qs) <> ")"
  QOr [] -> "nothing"
  QOr qs -> "(" <> joinWith " or " (describeQuery tags <$> qs) <> ")"
  QNot q -> "not " <> describeQuery tags q

kindOf :: Query -> String
kindOf = case _ of
  QTrue -> "true"
  QTag _ -> "tag"
  QNamespace _ -> "namespace"
  QAnd _ -> "and"
  QOr _ -> "or"
  QNot _ -> "not"

-- Edit a query as a tree. Each node chooses what it is; AND and OR hold a
-- list of nodes; NOT holds one. This only builds the tree. What the tree
-- means is decided by the backend when it resolves.
queryEditor :: Array Tag -> Slot Query -> Nut
queryEditor tags query =
  D.div [ DA.klass_ "query-node" ]
    ( [ selectField ""
          ( [ { value: "true", label: "everything" } ]
              <> (if sorted == [] then [] else [ { value: "tag", label: "has tag" } ])
              <>
                [ { value: "namespace", label: "has any tag in" }
                , { value: "and", label: "all of" }
                , { value: "or", label: "any of" }
                , { value: "not", label: "not" }
                ]
          )
          (kindOf query.value)
          (\kind -> query.loud (const (fresh kind)))
      ]
        <> body
    )
  where
  sorted = sortWith tagLabel tags

  fresh = case _ of
    "tag" -> case head sorted of
      Just t -> QTag t.tagId
      Nothing -> QTrue
    "namespace" -> QNamespace Skill
    "and" -> QAnd [ QTrue ]
    "or" -> QOr [ QTrue ]
    "not" -> QNot QTrue
    _ -> QTrue

  children :: (Array Query -> Query) -> Array Query -> Array Nut
  children rebuild qs =
    mapWithIndex
      ( \i q ->
          D.div [ DA.klass_ "query-child" ]
            [ queryEditor tags
                ( part query
                    (\current -> fromMaybe q (index (childrenOf current) i))
                    (\child current -> rebuild (fromMaybe (childrenOf current) (updateAt i child (childrenOf current))))
                )
            , smallButton "Remove"
                (query.loud \current -> rebuild (fromMaybe (childrenOf current) (deleteAt i (childrenOf current))))
            ]
      )
      qs
      <> [ smallButton "Add condition" (query.loud \current -> rebuild (snoc (childrenOf current) QTrue)) ]

  childrenOf = case _ of
    QAnd qs -> qs
    QOr qs -> qs
    _ -> []

  body = case query.value of
    QTrue -> []
    QTag t ->
      [ selectField ""
          (sorted <#> \tag -> { value: unId tag.tagId, label: tagLabel tag })
          (unId t)
          (\chosen -> for_ (find (\tag -> unId tag.tagId == chosen) sorted) \tag -> query.quiet (const (QTag tag.tagId)))
      ]
    QNamespace n ->
      [ selectField ""
          (namespaces <#> \ns -> { value: namespaceName ns, label: namespaceLabel ns })
          (namespaceName n)
          (\chosen -> for_ (find (\ns -> namespaceName ns == chosen) namespaces) \ns -> query.quiet (const (QNamespace ns)))
      ]
    QAnd qs -> children QAnd qs
    QOr qs -> children QOr qs
    QNot q ->
      [ D.div [ DA.klass_ "query-child" ]
          [ queryEditor tags
              ( part query
                  ( case _ of
                      QNot inner -> inner
                      _ -> q
                  )
                  (\inner _ -> QNot inner)
              )
          ]
      ]
