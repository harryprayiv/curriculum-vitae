module Service.ConvertLocations (
  locationSuggestions,
  groupLocations,
) where

import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Effectful

import Domain.Library (Library (..))
import Effect.Geocode
import Effect.LibraryStore
import Types.Api (LocationSuggestion (..))
import Types.Core
import Types.Id (Id)

-- For converting the locations entries carry as free text into places
-- (D72). Every entry that has a location text and no place is grouped by
-- its text, and each text is looked up in the local gazetteer. Nothing is
-- changed here: the user reviews the answer and sends PlacesSet for the
-- groups they accept.
locationSuggestions :: (LibraryStore :> es, Geocode :> es) => Eff es [LocationSuggestion]
locationSuggestions = do
  (_, lib) <- readLibrary
  let groups = groupLocations (Map.elems (libEntries lib))
  matches <- matchLocations (map fst groups)
  pure
    [ LocationSuggestion text (map fst entries) (map snd entries) places
    | ((text, entries), (_, places)) <- zip groups matches
    ]

-- The location texts of entries that have no place, each with the ids and
-- titles of its entries. Texts are compared with surrounding spaces
-- removed. The texts carried by the most entries come first, then by
-- text; within a text, entries are ordered by title and id.
groupLocations :: [Entry] -> [(Text, [(Id Entry, Text)])]
groupLocations entries =
  List.sortOn (\(text, found) -> (negate (length found), text)) . Map.toList . Map.map (List.sortOn (\(i, title) -> (title, i))) $
    Map.fromListWith
      (<>)
      [ (T.strip location, [(entryId e, entryTitle e)])
      | e <- entries
      , Nothing <- [entryPlace e]
      , Just location <- [entryLocation e]
      , not (T.null (T.strip location))
      ]
