module Domain.Coverage (
  coverage,
) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import Domain.Library
import Domain.Resolve (includedItems, resolveWith)
import Types.Api
import Types.Compose
import Types.Core

-- The coverage report over the current library. "Included" means present in
-- the resolution of some current Profile and Target pair with its stored
-- pins and exclusions and no render override.
coverage :: Library -> CoverageReport
coverage lib =
  CoverageReport
    { coverageUnusedTags = [t | t <- Map.keys (libTags lib), not (any (elem t . itemTags lib) items)]
    , coverageUntagged = filter (null . itemTags lib) items
    , coverageMissingVariants =
        [ MissingVariants (registerId r) missing
        | r <- Map.elems (libRegisters lib)
        , not (registerIsDefault r)
        , let missing = filter (not . hasVariant (registerId r)) items
        , not (null missing)
        ]
    , coverageNeverIncluded = filter (`Set.notMember` included) items
    , coverageIneffectivePins =
        [ PinRow (rdProfile doc) (rdTarget doc) item
        | doc <- documents
        , IneffectivePin item <- rdWarnings doc
        ]
    }
  where
    items = allItemRefs lib

    documents =
      [ resolveWith 0 lib p t (marksFor (profileId p) (targetId t) lib) emptyOverride Nothing
      | p <- Map.elems (libProfiles lib)
      , t <- Map.elems (libTargets lib)
      ]

    included = Set.fromList (concatMap includedItems documents)

    hasVariant r item = any ((== r) . variantRegister) (variantsOf item)

    variantsOf = \case
      EntryRef i -> maybe [] entryDescription (Map.lookup i (libEntries lib))
      BulletRef i -> maybe [] bulletText (Map.lookup i (libBullets lib))
      ParagraphRef i -> maybe [] paragraphText (Map.lookup i (libParagraphs lib))
