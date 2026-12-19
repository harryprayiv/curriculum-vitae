module Domain.Query (
  satisfies,
  queryTags,
) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Types.Compose (Query (..))
import Types.Core (Tag (..))
import Types.Id (Id)

-- Whether a set of tags satisfies a query. The query is a hard filter.
--
--   QTrue          every tag set, including the empty one
--   QTag t         the set contains t
--   QNamespace n   the set contains at least one tag in namespace n
--   QAnd qs        every q in qs holds; QAnd [] holds
--   QOr qs         some q in qs holds; QOr [] does not hold
--   QNot q         q does not hold
--
-- A tag id that is not in the tag table belongs to no namespace. That cannot
-- happen for a library built from accepted events.
satisfies :: Map (Id Tag) Tag -> [Id Tag] -> Query -> Bool
satisfies tags have = go
  where
    go = \case
      QTrue -> True
      QTag t -> t `elem` have
      QNamespace n -> any (\t -> fmap tagNamespace (Map.lookup t tags) == Just n) have
      QAnd qs -> all go qs
      QOr qs -> any go qs
      QNot q -> not (go q)

queryTags :: Query -> [Id Tag]
queryTags = \case
  QTrue -> []
  QTag t -> [t]
  QNamespace _ -> []
  QAnd qs -> concatMap queryTags qs
  QOr qs -> concatMap queryTags qs
  QNot q -> queryTags q
