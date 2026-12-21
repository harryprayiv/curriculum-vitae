module Domain.ImportDiff (
  fieldText,
  currentFields,
  diffFields,
  needsReview,
  viewCandidate,
  similarEntries,
  acceptEvents,
  applyDiffEvents,
) where

import Data.Char (isAlphaNum)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)

import Domain.Library
import Types.Core
import Types.Events
import Types.Id (Id)
import Types.Import
import Types.Json (RawJson (..))

-- A field as text, for comparison and for showing in the diff.
fieldText :: ImportedFields -> ImportField -> Text
fieldText f = \case
  FieldTitle -> importedTitle f
  FieldOrganisation -> fromMaybe "" (importedOrganisation f)
  FieldLocation -> fromMaybe "" (importedLocation f)
  FieldUrl -> fromMaybe "" (importedUrl f)
  FieldDates -> datesText (importedDates f)
  FieldPriority -> maybe "" (T.pack . show) (importedPriority f)
  FieldDescription -> importedDescription f

datesText :: DateRange -> Text
datesText = \case
  Undated -> "undated"
  Dated start end -> month start <> " to " <> case end of
    Present -> "present"
    Until finish -> month finish
  where
    month ym = T.pack (show (ymYear ym)) <> maybe "" (\m -> "-" <> T.justifyRight 2 '0' (T.pack (show m))) (ymMonth ym)

-- The Entry's present values in the shape an adapter produces, so they can
-- be compared field by field. Bullets are not compared.
currentFields :: Library -> Entry -> ImportedFields
currentFields lib e =
  ImportedFields
    { importedTitle = entryTitle e
    , importedOrganisation = entryOrganisation e
    , importedLocation = entryLocation e
    , importedUrl = entryUrl e
    , importedDates = entryDates e
    , importedPriority = entryPriority e
    , importedDescription = maybe "" variantText (List.find isDefault (entryDescription e))
    , importedBullets = []
    }
  where
    isDefault v = fmap registerId (defaultRegister lib) == Just (variantRegister v)

-- Compare one linked Entry with an incoming record.
--
--   synced is what the adapter produced at the last sync, when there was one.
--   current is what the Entry holds now.
--   incoming is what the adapter produced this time.
--
--   Unchanged      current equals incoming
--   UserEdited     the source did not change, the user did
--   SourceChanged  the source changed and the user did not edit the field
--   Conflict       both changed, or there is no baseline and they differ
--
-- Only an explicit ApplyDiff naming the field ever overwrites it.
diffFields :: Maybe ImportedFields -> ImportedFields -> ImportedFields -> [FieldDiff]
diffFields synced current incoming =
  [ FieldDiff field (fmap (`fieldText` field) synced) c i (state (fmap (`fieldText` field) synced) c i)
  | field <- [minBound .. maxBound]
  , let c = fieldText current field
  , let i = fieldText incoming field
  ]
  where
    state baseline c i
      | c == i = Unchanged
      | otherwise = case baseline of
          Nothing -> Conflict
          Just s
            | i == s -> UserEdited
            | c == s -> SourceChanged
            | otherwise -> Conflict

needsReview :: [FieldDiff] -> Bool
needsReview = any ((`elem` [SourceChanged, Conflict]) . diffState)

linkFor :: Library -> Text -> Text -> Maybe SourceLink
linkFor lib adapter sourceId =
  List.find (\l -> linkAdapter l == adapter && linkSourceId l == sourceId) (Map.elems (libLinks lib))

-- The stored candidate as the review screen needs it.
viewCandidate :: Library -> StagedCandidate -> Candidate
viewCandidate lib staged =
  Candidate
    { candidateId = stagedId staged
    , candidateRun = stagedRun staged
    , candidateAdapter = stagedAdapter staged
    , candidateSourceId = stagedSourceId staged
    , candidateKind = stagedKind staged
    , candidateFields = stagedFields staged
    , candidateTags =
        [ ProposedTag namespace value (tagId <$> List.find (matches namespace value) (Map.elems (libTags lib)))
        | (namespace, value) <- stagedTags staged
        ]
    , candidateStatus = stagedStatus staged
    , candidateMatch = match
    , candidateSimilar = case match of
        NewItem -> similarEntries lib (stagedKind staged) (stagedFields staged)
        LinkedItem {} -> []
    }
  where
    matches namespace value t = tagNamespace t == namespace && T.toLower (tagValue t) == T.toLower value
    linked = linkFor lib (stagedAdapter staged) (stagedSourceId staged)
    match = case linked of
      Just l
        | Just e <- Map.lookup (linkEntry l) (libEntries lib) ->
            LinkedItem (entryId e) (diffFields (Just (linkSynced l)) (currentFields lib e) (stagedFields staged))
      _ -> case stagedMergeTarget staged >>= (`Map.lookup` libEntries lib) of
        Just e -> LinkedItem (entryId e) (diffFields Nothing (currentFields lib e) (stagedFields staged))
        Nothing -> NewItem

-- Entries that may be the same thing as an incoming record, so a credit
-- that arrives from two sources is seen before it is accepted twice. Same
-- kind, the same title with case, spaces and punctuation ignored, and
-- dates whose years overlap or that are undated on either side. In title
-- order, then by id, so the answer does not depend on map order.
similarEntries :: Library -> EntryKind -> ImportedFields -> [SimilarEntry]
similarEntries lib kind incoming =
  [ SimilarEntry
      { similarEntry = entryId e
      , similarTitle = entryTitle e
      , similarDates = entryDates e
      , similarLinkedTo = linkAdapter <$> Map.lookup (entryId e) (libLinks lib)
      }
  | e <- List.sortOn (\x -> (entryTitle x, entryId x)) (Map.elems (libEntries lib))
  , entryKind e == kind
  , squash (entryTitle e) == squash (importedTitle incoming)
  , yearsOverlap (entryDates e) (importedDates incoming)
  ]
  where
    squash = T.toLower . T.filter isAlphaNum

yearsOverlap :: DateRange -> DateRange -> Bool
yearsOverlap a b = case (span' a, span' b) of
  (Just (s1, e1), Just (s2, e2)) -> s1 <= e2 && s2 <= e1
  _ -> True
  where
    span' = \case
      Undated -> Nothing
      Dated start end ->
        Just
          ( ymYear start
          , case end of
              Present -> maxBound
              Until finish -> max (ymYear start) (ymYear finish)
          )

-- The events that turn an accepted candidate into an Entry with Bullets and
-- a source link. fields is what the user accepted, which may differ from
-- what the adapter produced; the link baseline is always the adapter's.
acceptEvents :: Id Register -> Id Entry -> [Id Bullet] -> UTCTime -> StagedCandidate -> ImportedFields -> [Id Tag] -> [DomainEvent]
acceptEvents general entry bulletIds now staged fields tags =
  EntrySaved
    Entry
      { entryId = entry
      , entryKind = stagedKind staged
      , entryTitle = importedTitle fields
      , entryOrganisation = importedOrganisation fields
      , entryLocation = importedLocation fields
      , entryPlace = Nothing
      , entryUrl = importedUrl fields
      , entryDates = importedDates fields
      , entryPriority = importedPriority fields
      , entryTags = tags
      , entryDescription = [Variant general (importedDescription fields)]
      , entryBullets = []
      }
    : [ BulletSaved (Bullet bullet entry [] [Variant general text] Nothing False)
      | (bullet, text) <- zip bulletIds (importedBullets fields)
      ]
      <> [SourceLinked (linkOf entry now staged)]

linkOf :: Id Entry -> UTCTime -> StagedCandidate -> SourceLink
linkOf entry now staged =
  SourceLink
    { linkEntry = entry
    , linkAdapter = stagedAdapter staged
    , linkSourceId = stagedSourceId staged
    , linkSynced = (stagedFields staged) {importedBullets = []}
    , linkRaw = RawJson (stagedRaw staged)
    , linkSyncedAt = now
    }

-- Overwrite exactly the named fields of the Entry with the incoming values
-- and move the link baseline to the incoming record. A field that is not
-- named keeps the Entry's value.
applyDiffEvents :: Id Register -> UTCTime -> StagedCandidate -> [ImportField] -> Entry -> [DomainEvent]
applyDiffEvents general now staged fields e =
  [EntrySaved updated | updated /= e] <> [SourceLinked (linkOf (entryId e) now staged)]
  where
    incoming = stagedFields staged
    updated = List.foldl' take' e (List.nub fields)
    take' entry = \case
      FieldTitle -> entry {entryTitle = importedTitle incoming}
      FieldOrganisation -> entry {entryOrganisation = importedOrganisation incoming}
      FieldLocation -> entry {entryLocation = importedLocation incoming}
      FieldUrl -> entry {entryUrl = importedUrl incoming}
      FieldDates -> entry {entryDates = importedDates incoming}
      FieldPriority -> entry {entryPriority = importedPriority incoming}
      FieldDescription ->
        entry
          { entryDescription =
              Variant general (importedDescription incoming)
                : filter ((/= general) . variantRegister) (entryDescription entry)
          }
