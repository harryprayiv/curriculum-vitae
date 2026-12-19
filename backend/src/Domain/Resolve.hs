module Domain.Resolve (
  resolve,
  resolveWith,
  orderSections,
  scoreTags,
  selectText,
  includedItems,
) where

import qualified Data.List as List
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import qualified Data.Text as T

import Domain.Library
import Domain.Lint (lintText)
import Domain.Query (satisfies)
import Types.Compose
import Types.Core
import Types.Id (Id)

-- Resolution for a draft. The only failure is a draft that names a Profile
-- or Target that does not exist; resolveWith itself is total.
resolve :: Int64 -> Library -> Draft -> Either Text ResolvedDocument
resolve position lib draft = do
  profile <- maybe (Left "The profile does not exist.") Right (Map.lookup (draftProfile draft) (libProfiles lib))
  target <- maybe (Left "The target does not exist.") Right (Map.lookup (draftTarget draft) (libTargets lib))
  let marks = marksFor (profileId profile) (targetId target) lib
  pure (resolveWith position lib profile target marks (draftOverride draft))

-- Step 1. Sections named in the override order come first, in that order;
-- the remaining sections follow in Profile order; disabled sections are
-- removed. Ids the Profile does not have are ignored. Score never moves a
-- section.
orderSections :: RenderOverride -> [Section] -> [Section]
orderSections override sections =
  filter ((`notElem` overrideDisabled override) . sectionId) (named <> rest)
  where
    named = mapMaybe (\i -> List.find ((== i) . sectionId) sections) (List.nub (overrideOrder override))
    rest = filter ((`notElem` overrideOrder override) . sectionId) sections

-- Step 3. The sum of the Target's weights over the tags given. A tag the
-- Target does not weight counts zero.
scoreTags :: Target -> [Id Tag] -> Int
scoreTags target tags = sum (mapMaybe (`Map.lookup` weights) tags)
  where
    weights = Map.fromList [(weightTag w, weightValue w) | w <- targetWeights target]

-- Step 6. The preferred register, then the fallback chain in order, then
-- the default register.
selectText :: Library -> Target -> [Variant] -> Maybe ResolvedText
selectText lib target variants =
  case mapMaybe pick order of
    (v : _) -> Just (ResolvedText (variantText v) (variantRegister v))
    [] -> Nothing
  where
    order = targetRegister target : targetFallback target <> maybe [] (pure . registerId) (defaultRegister lib)
    pick r = List.find ((== r) . variantRegister) variants

-- Dated after undated; later end after earlier end, Present last; then
-- later start. Used descending.
recency :: DateRange -> Maybe (RangeEnd, YearMonth)
recency = \case
  Undated -> Nothing
  Dated start end -> Just (end, start)

data Ranked a = Ranked
  { rankedItem :: a
  , rankedScore :: Int
  , rankedPinned :: Bool
  }

-- Step 5. Keep the first limit items of an already ranked list. Pinned
-- items rank first, so they are the first to be kept. When there are more
-- pinned items than the limit, every pinned item is kept, nothing else is,
-- and the caller is told how many pins there were.
trim :: Int -> [Ranked a] -> ([Ranked a], Maybe Int)
trim limit ranked
  | pinnedCount > limit = (pinnedOnes, Just pinnedCount)
  | otherwise = (take limit ranked, Nothing)
  where
    pinnedOnes = filter rankedPinned ranked
    pinnedCount = length pinnedOnes

resolveWith :: Int64 -> Library -> Profile -> Target -> Map ItemRef Mark -> RenderOverride -> ResolvedDocument
resolveWith position lib profile target marks override =
  ResolvedDocument
    { rdKind = profileDocument profile
    , rdProfile = profileId profile
    , rdTarget = targetId target
    , rdTemplate = profileTemplate profile
    , rdPosition = position
    , rdIdentity = libIdentity lib
    , rdSections = sections
    , rdWarnings = concatMap snd resolved <> ineffective <> repeated
    , rdLint = lint
    }
  where
    resolved = map resolveSection (orderSections override (profileSections profile))

    -- Step 7.
    sections = filter (not . emptyBody . rsBody) (map fst resolved)

    emptyBody = \case
      EntriesBody es -> null es
      ParagraphsBody ps -> null ps

    markOf item = Map.lookup item marks
    excluded item = markOf item == Just Excluded
    pinned item = markOf item == Just Pinned

    admits query tags = satisfies (libTags lib) tags query

    resolveSection :: Section -> (ResolvedSection, [ResolveWarning])
    resolveSection section = case sectionBinding section of
      BindEntries kinds ->
        let
          -- Step 2 for entries: bound kind, not excluded, entry tags
          -- satisfy the query.
          candidates =
            [ e
            | e <- Map.elems (libEntries lib)
            , entryKind e `elem` kinds
            , not (excluded (EntryRef (entryId e)))
            , admits (sectionQuery section) (entryTags e)
            ]
          ranked =
            List.sortBy
              (comparing entryKey)
              [ Ranked (e, bullets) (entryScore e bullets) (pinned (EntryRef (entryId e)))
              | e <- candidates
              , let bullets = eligibleBullets section e
              ]
          entryKey r =
            let (e, _) = rankedItem r
             in ( Down (rankedPinned r)
                , Down (rankedScore r)
                , Down (maybe 0 id (entryPriority e))
                , Down (recency (entryDates e))
                , entryId e
                )
          (kept, overflow) = trim (sectionMaxEntries section) ranked
          built = map (buildEntry section) kept
          warnings =
            [PinsExceedEntryLimit (sectionId section) n (sectionMaxEntries section) | Just n <- [overflow]]
              <> concatMap snd built
         in
          (ResolvedSection (sectionId section) (sectionHeading section) (EntriesBody (map fst built)), warnings)
      BindParagraphs ->
        let
          candidates =
            [ p
            | p <- Map.elems (libParagraphs lib)
            , not (excluded (ParagraphRef (paragraphId p)))
            , admits (sectionQuery section) (paragraphTags p)
            ]
          ranked =
            List.sortBy
              (comparing paragraphKey)
              [ Ranked p (scoreTags target (paragraphTags p)) (pinned (ParagraphRef (paragraphId p)))
              | p <- candidates
              ]
          paragraphKey r =
            ( Down (rankedPinned r)
            , Down (rankedScore r)
            , Down (maybe 0 id (paragraphPriority (rankedItem r)))
            , paragraphId (rankedItem r)
            )
          (kept, overflow) = trim (sectionMaxEntries section) ranked
          body =
            [ ResolvedParagraph (paragraphId p) text (rankedScore r) (rankedPinned r)
            | r <- kept
            , let p = rankedItem r
            , Just text <- [selectText lib target (paragraphText p)]
            ]
          warnings = [PinsExceedEntryLimit (sectionId section) n (sectionMaxEntries section) | Just n <- [overflow]]
         in
          (ResolvedSection (sectionId section) (sectionHeading section) (ParagraphsBody body), warnings)

    -- Step 2 for bullets: not excluded, and either untagged or admitted by
    -- the section query on the bullet's tags together with its entry's.
    -- The result keeps the entry's own bullet order, paired with position.
    eligibleBullets :: Section -> Entry -> [(Int, Bullet)]
    eligibleBullets section e =
      [ (position', b)
      | (position', bulletRef) <- zip [0 ..] (entryBullets e)
      , Just b <- [Map.lookup bulletRef (libBullets lib)]
      , not (excluded (BulletRef (bulletId b)))
      , null (bulletTags b) || admits (sectionQuery section) (List.nub (bulletTags b <> entryTags e))
      ]

    -- Step 3 for entries: the entry's own tag score plus the best eligible
    -- bullet score when that is positive.
    entryScore :: Entry -> [(Int, Bullet)] -> Int
    entryScore e bullets =
      scoreTags target (entryTags e)
        + List.foldl' max 0 (map (scoreTags target . bulletTags . snd) bullets)

    buildEntry :: Section -> Ranked (Entry, [(Int, Bullet)]) -> (ResolvedEntry, [ResolveWarning])
    buildEntry section r =
      let
        (e, bullets) = rankedItem r
        ranked =
          List.sortBy
            (comparing bulletKey)
            [ Ranked (position', b) (scoreTags target (bulletTags b)) (bulletPinned b || pinned (BulletRef (bulletId b)))
            | (position', b) <- bullets
            ]
        bulletKey br =
          let (position', b) = rankedItem br
           in ( Down (rankedPinned br)
              , Down (rankedScore br)
              , Down (maybe 0 id (bulletPriority b))
              , position'
              , bulletId b
              )
        (kept, overflow) = trim (sectionMaxBullets section) ranked
        description = case selectText lib target (entryDescription e) of
          Just text | not (T.null (T.strip (resolvedText text))) -> Just text
          _ -> Nothing
        entry =
          ResolvedEntry
            { reId = entryId e
            , reKind = entryKind e
            , reTitle = entryTitle e
            , reOrganisation = entryOrganisation e
            , reLocation = entryLocation e
            , reUrl = entryUrl e
            , reDates = entryDates e
            , reDescription = description
            , reBullets =
                [ ResolvedBullet (bulletId b) text (rankedScore br) (rankedPinned br)
                | br <- kept
                , let (_, b) = rankedItem br
                , Just text <- [selectText lib target (bulletText b)]
                ]
            , reScore = rankedScore r
            , rePinned = rankedPinned r
            }
        warnings =
          [ PinsExceedBulletLimit (sectionId section) (entryId e) n (sectionMaxBullets section)
          | Just n <- [overflow]
          ]
       in
        (entry, warnings)

    present = concatMap sectionItems sections

    -- A pin that put nothing in the document: the query rejected the item,
    -- no enabled section binds its kind, or a pinned bullet's entry is not
    -- in the document.
    ineffective =
      [ IneffectivePin item
      | (item, Pinned) <- Map.toList marks
      , item `notElem` present
      ]

    repeated =
      [ RepeatedEntry e (map fst occurrences)
      | occurrences@((_, e) : _ : _) <-
          List.groupBy (\a b -> snd a == snd b) $
            List.sortOn
              snd
              [ (rsId s, reId re)
              | s <- sections
              , EntriesBody es <- [rsBody s]
              , re <- es
              ]
      ]

    -- Step 8.
    lint =
      concat
        [ case rsBody s of
          EntriesBody es ->
            concat
              [ maybe [] (lintOne LintDescriptions (EntryRef (reId re))) (reDescription re)
                <> concatMap (\rb -> lintOne LintBullets (BulletRef (rbId rb)) (rbText rb)) (reBullets re)
              | re <- es
              ]
          ParagraphsBody ps ->
            concatMap (\rp -> lintOne LintParagraphs (ParagraphRef (rpId rp)) (rpText rp)) ps
        | s <- sections
        ]

    lintOne scope item text =
      lintText (libLint lib) scope item (resolvedRegister text) (resolvedText text)

sectionItems :: ResolvedSection -> [ItemRef]
sectionItems s = case rsBody s of
  EntriesBody es -> concatMap (\re -> EntryRef (reId re) : map (BulletRef . rbId) (reBullets re)) es
  ParagraphsBody ps -> map (ParagraphRef . rpId) ps

-- Every item that appears in a resolved document.
includedItems :: ResolvedDocument -> [ItemRef]
includedItems = concatMap sectionItems . rdSections
