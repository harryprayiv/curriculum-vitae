module Domain.Resolve (
  resolve,
  resolveWith,
  orderSections,
  scoreTags,
  selectText,
  fillPlaceholders,
  includedItems,
  rollYears,
  Ranked (..),
  trim,
  rankEntries,
  rankBullets,
  rankParagraphs,
  eligibleBullets,
  RollPlan (..),
  rollPlan,
  Holdings (..),
  holdings,
  evidenceFor,
  rankSkills,
  rankReferences,
  recency,
) where

import qualified Data.Char as Char
import qualified Data.List as List
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..), comparing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Domain.Library
import Domain.Lint (lintText)
import Domain.Address (homeLines, placeLine, postalLines)
import Domain.Sheet (dateText, styleSheet)
import Domain.Query (satisfies)
import Types.Compose
import Types.Core
import Types.Id (Id)
import Types.Style (Style (..), defaultStyle)

-- Resolution for a draft. The only failure is a draft that names a Profile
-- or Target that does not exist; resolveWith itself is total.
resolve :: Int64 -> Library -> Draft -> Either Text ResolvedDocument
resolve position lib draft = do
  profile <- maybe (Left "The profile does not exist.") Right (Map.lookup (draftProfile draft) (libProfiles lib))
  target <- maybe (Left "The target does not exist.") Right (Map.lookup (draftTarget draft) (libTargets lib))
  let marks = marksFor (profileId profile) (targetId target) lib
  pure (resolveWith position lib profile target marks (draftOverride draft) (draftRecipient draft))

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

-- Step 6b. Fill the placeholders in one selected text.
--
-- A placeholder is an opening brace, one or more lower-case ASCII letters
-- or underscores, and a closing brace. Three are known:
--
--   {company}  recipientCompany
--   {role}     recipientRole
--   {contact}  recipientContact
--
-- A known placeholder whose value is absent or blank, or any placeholder
-- when there is no recipient, is left in the text as written and reported
-- as unfilled. Any other name is left as written and reported as unknown.
-- Braces that do not form a placeholder are ordinary text.
--
-- The result is the filled text, the unfilled names and the unknown names,
-- each in the order they occur.
fillPlaceholders :: Maybe Recipient -> Text -> (Text, [Text], [Text])
fillPlaceholders recipient = go
  where
    go text =
      case T.breakOn "{" text of
        (before, rest)
          | T.null rest -> (before, [], [])
          | otherwise ->
              let afterBrace = T.drop 1 rest
                  (name, close) = T.span isNameChar afterBrace
               in if not (T.null name) && "}" `T.isPrefixOf` close
                    then
                      let (filled, unfilled, unknown) = go (T.drop 1 close)
                          written = "{" <> name <> "}"
                       in case valueOf name of
                            Known (Just value) -> (before <> value <> filled, unfilled, unknown)
                            Known Nothing -> (before <> written <> filled, name : unfilled, unknown)
                            Unknown -> (before <> written <> filled, unfilled, name : unknown)
                    else
                      let (filled, unfilled, unknown) = go afterBrace
                       in (before <> "{" <> filled, unfilled, unknown)

    isNameChar c = Char.isAsciiLower c || c == '_'

    present t = if T.null (T.strip t) then Nothing else Just (T.strip t)

    valueOf = \case
      "company" -> Known (recipient >>= present . recipientCompany)
      "role" -> Known (recipient >>= present . recipientRole)
      "contact" -> Known (recipient >>= recipientContact >>= present)
      _ -> Unknown

data PlaceholderValue
  = Known (Maybe Text)
  | Unknown

-- Dated after undated; later end after earlier end, Present last; then
-- later start. Used descending.
recency :: DateRange -> Maybe (RangeEnd, YearMonth)
recency = \case
  Undated -> Nothing
  Dated start end -> Just (end, start)

-- What a list says about the items it left out: "and 109 more". Nothing
-- when the list has no overflow setting or left nothing out (D69).
moreText :: Maybe Overflow -> Int -> Maybe Text
moreText overflow left = case overflow of
  Just (Overflow wording) | left > 0 -> Just ("and " <> T.pack (show left) <> " " <> T.strip wording)
  _ -> Nothing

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

-- The ranking steps, shared with Domain.Explain so that an explanation and
-- the document cannot disagree about order.

-- Step 2 and 3 for the entries of one section: bound kind, not excluded,
-- entry tags satisfy the query; best first.
rankEntries :: Library -> Target -> Map ItemRef Mark -> Section -> [EntryKind] -> [Ranked (Entry, [(Int, Bullet)])]
rankEntries lib target marks section kinds =
  List.sortBy
    (comparing entryKey)
    [ Ranked (e, bullets) (entryScore e bullets) (Map.lookup (EntryRef (entryId e)) marks == Just Pinned)
    | e <- Map.elems (libEntries lib)
    , entryKind e `elem` kinds
    , Map.lookup (EntryRef (entryId e)) marks /= Just Excluded
    , satisfies (libTags lib) (entryTags e) (sectionQuery section)
    , let bullets = eligibleBullets lib marks section e
    ]
  where
    entryKey r =
      let (e, _) = rankedItem r
       in ( Down (rankedPinned r)
          , Down (rankedScore r)
          , Down (maybe 0 id (entryPriority e))
          , Down (recency (entryDates e))
          , entryId e
          )
    -- Step 3 for entries: the entry's own tag score plus the best eligible
    -- bullet score when that is positive.
    entryScore e bullets =
      scoreTags target (entryTags e)
        + List.foldl' max 0 (map (scoreTags target . bulletTags . snd) bullets)

-- Step 2 for bullets: not excluded, and either untagged or admitted by
-- the section query on the bullet's tags together with its entry's.
-- The result keeps the entry's own bullet order, paired with position.
eligibleBullets :: Library -> Map ItemRef Mark -> Section -> Entry -> [(Int, Bullet)]
eligibleBullets lib marks section e =
  [ (position', b)
  | (position', bulletRef) <- zip [0 ..] (entryBullets e)
  , Just b <- [Map.lookup bulletRef (libBullets lib)]
  , Map.lookup (BulletRef (bulletId b)) marks /= Just Excluded
  , null (bulletTags b) || satisfies (libTags lib) (List.nub (bulletTags b <> entryTags e)) (sectionQuery section)
  ]

rankBullets :: Target -> Map ItemRef Mark -> [(Int, Bullet)] -> [Ranked (Int, Bullet)]
rankBullets target marks bullets =
  List.sortBy
    (comparing bulletKey)
    [ Ranked (position', b) (scoreTags target (bulletTags b)) (bulletPinned b || Map.lookup (BulletRef (bulletId b)) marks == Just Pinned)
    | (position', b) <- bullets
    ]
  where
    bulletKey br =
      let (position', b) = rankedItem br
       in ( Down (rankedPinned br)
          , Down (rankedScore br)
          , Down (maybe 0 id (bulletPriority b))
          , position'
          , bulletId b
          )

rankParagraphs :: Library -> Target -> Map ItemRef Mark -> Section -> [Ranked Paragraph]
rankParagraphs lib target marks section =
  List.sortBy
    (comparing paragraphKey)
    [ Ranked p (scoreTags target (paragraphTags p)) (Map.lookup (ParagraphRef (paragraphId p)) marks == Just Pinned)
    | p <- Map.elems (libParagraphs lib)
    , Map.lookup (ParagraphRef (paragraphId p)) marks /= Just Excluded
    , satisfies (libTags lib) (paragraphTags p) (sectionQuery section)
    ]
  where
    paragraphKey r =
      ( Down (rankedPinned r)
      , Down (rankedScore r)
      , Down (maybe 0 id (paragraphPriority (rankedItem r)))
      , paragraphId (rankedItem r)
      )

-- What a document holds once its sections and rolls are filled: every
-- entry printed in full or listed in a roll, in document order and each
-- once, and for each the tags it shows, which are its own and those of
-- its printed bullets. Skills and references are worked out from this.
data Holdings = Holdings
  { holdOrder :: [Id Entry]
  , holdTags :: Map (Id Entry) [Id Tag]
  }

holdings :: Library -> [ResolvedSection] -> Holdings
holdings lib sections = Holdings order shown
  where
    full = [re | s <- sections, EntriesBody es <- [rsBody s], re <- es]
    order = List.nub (concat [reId re : map riEntry (reRoll re) | re <- full])
    bulletTagsOf rb = maybe [] bulletTags (Map.lookup (rbId rb) (libBullets lib))
    ownTags e = maybe [] entryTags (Map.lookup e (libEntries lib))
    shown =
      Map.fromListWith
        (\new old -> old <> new)
        ([(e, ownTags e) | e <- order] <> [(reId re, concatMap bulletTagsOf (reBullets re)) | re <- full])

-- The entries of the document that show a tag, in document order.
evidenceFor :: Holdings -> Id Tag -> [Id Entry]
evidenceFor h t = [e | e <- holdOrder h, t `elem` Map.findWithDefault [] e (holdTags h)]

-- Skills (D50): tags of the bound namespaces that the section query
-- admits on their own, without a negative weight, and with evidence when
-- asked. Best first: weight, then evidence, then name, then id. The score
-- of a ranked skill is its weight.
rankSkills :: Library -> Target -> Holdings -> Section -> [Namespace] -> Bool -> [Ranked Tag]
rankSkills lib target held section spaces evidenced =
  [ Ranked tag w False
  | (tag, w, _) <-
      List.sortBy
        (comparing (\(tag, w, ev) -> (Down w, Down ev, T.toLower (tagValue tag), tagId tag)))
        [ (tag, w, ev)
        | tag <- Map.elems (libTags lib)
        , tagNamespace tag `elem` spaces
        , satisfies (libTags lib) [tagId tag] (sectionQuery section)
        , let w = scoreTags target [tagId tag]
        , w >= 0
        , let ev = length (evidenceFor held (tagId tag))
        , not evidenced || ev > 0
        ]
  ]

-- References (D52): people who agreed to be references and whose tags the
-- section query admits. Most shared entries in this document first, then
-- name, then id. The score of a ranked person is that number of entries.
rankReferences :: Library -> Holdings -> Section -> [Ranked Person]
rankReferences lib held section =
  List.sortBy
    (comparing (\r -> (Down (rankedScore r), personName (rankedItem r), personId (rankedItem r))))
    [ Ranked p (length [() | i <- holdOrder held, i `elem` personEntries p]) False
    | p <- Map.elems (libPeople lib)
    , Agreed _ <- [personReference p]
    , satisfies (libTags lib) (personTags p) (sectionQuery section)
    ]

-- What one roll lists, given the entries already in the document
-- (claimed) and the days worked per entry. planMatched is every entry the
-- roll would list with no limit, best first; planChosen is what it lists.
data RollPlan = RollPlan
  { planPins :: [Entry]
  , planMatched :: [Entry]
  , planRoom :: Int
  , planChosen :: [Entry]
  }

rollPlan :: Library -> Map ItemRef Mark -> Map (Id Entry) Int -> Set.Set (Id Entry) -> Roll -> RollPlan
rollPlan lib marks days claimed r = RollPlan pins matched room chosen
  where
    dayCount e = Map.findWithDefault 0 e days
    usable e =
      entryId e /= rollEntry r
        && entryId e `notElem` rollExclusions r
        && Map.lookup (EntryRef (entryId e)) marks /= Just Excluded
        && entryId e `Set.notMember` claimed
    pins = [e | i <- rollPins r, Just e <- [Map.lookup i (libEntries lib)], usable e]
    matched =
      List.sortBy
        (comparing key)
        [ e
        | e <- Map.elems (libEntries lib)
        , entryKind e `elem` rollKinds r
        , entryId e `notElem` rollPins r
        , satisfies (libTags lib) (entryTags e) (rollQuery r)
        , dayCount (entryId e) >= rollMinDays r
        , usable e
        ]
    key e =
      ( Down (if rollOrder r == MostDaysFirst then dayCount (entryId e) else 0)
      , Down (recency (entryDates e))
      , entryTitle e
      , entryId e
      )
    room = max 0 (rollMax r - length pins)
    chosen = List.sortBy (comparing key) (pins <> take room matched)

resolveWith :: Int64 -> Library -> Profile -> Target -> Map ItemRef Mark -> RenderOverride -> Maybe Recipient -> ResolvedDocument
resolveWith position lib profile target marks override recipient =
  ResolvedDocument
    { rdKind = profileDocument profile
    , rdProfile = profileId profile
    , rdTarget = targetId target
    , rdTemplate = profileTemplate profile
    , rdPosition = position
    , rdIdentity = libIdentity lib
    , rdRecipient = recipient
    , rdStyle = Just (styleSheet style)
    , rdAddress = Just (homeLines (identityHome (libIdentity lib)) (identityPlace (libIdentity lib)))
    , rdRecipientAddress = Just (maybe [] postalLines (recipient >>= recipientAddress))
    , rdSections = map fst filled
    , rdWarnings = concatMap snd resolved <> rollWarnings <> ineffective <> repeated <> concatMap snd filled
    , rdLint = lint
    }
  where
    -- A profile with no style prints as documents did before styles.
    style = maybe defaultStyle id (profileStyle profile)

    resolved = map resolveSection (orderSections override (profileSections profile))

    -- Step 7. Skills and references sections are filled in step 7c, once
    -- the document's entries are known, so they are kept here.
    kept7 = filter (\s -> filledLater s || not (emptyBody (rsBody s))) (map fst resolved)

    filledLater s = case sectionBinding <$> Map.lookup (rsId s) sectionsById of
      Just (BindSkills {}) -> True
      Just BindReferences -> True
      _ -> False

    -- Step 7b. Rolls (D45), walked in document order. An entry that is in
    -- the document in full, or already listed by an earlier roll, is not
    -- listed again.
    (sections, rollWarnings) =
      let fullIds = Set.fromList [reId re | s <- kept7, EntriesBody es <- [rsBody s], re <- es]
          (_, done) = List.mapAccumL rollSection fullIds kept7
       in (map fst done, concatMap snd done)

    rollSection claimed s = case rsBody s of
      ParagraphsBody _ -> (claimed, (s, []))
      SkillsBody _ -> (claimed, (s, []))
      ReferencesBody _ -> (claimed, (s, []))
      EntriesBody es ->
        let (claimed', done) = List.mapAccumL rollOne claimed es
         in (claimed', (s {rsBody = EntriesBody (map fst done)}, concatMap snd done))

    rollOne claimed re = case Map.lookup (reId re) (libRolls lib) of
      Nothing -> (claimed, (re, []))
      Just r ->
        let plan = rollPlan lib marks days claimed r
            pins = planPins plan
            matched = planMatched plan
            room = planRoom plan
            chosen = planChosen plan
            -- The entries the roll would list with no limit, less the ones
            -- it lists (D69).
            more = moreText (rollOverflow r) (length matched - min room (length matched))
            years e = if rollHideYears r == Just True then "" else rollYears (entryDates e)
            items = [RollItem (entryId e) (entryTitle e) (years e) (dayCount (entryId e)) | e <- chosen]
            warnings = [PinsExceedRollLimit (rollEntry r) (length pins) (rollMax r) | length pins > rollMax r]
         in (Set.union claimed (Set.fromList (map entryId chosen)), (re {reRoll = items, reRollMore = more}, warnings))

    days = daysWorked lib
    dayCount e = Map.findWithDefault 0 e days

    -- Step 7c. Skills (D50) and references (D52), from the entries the
    -- document holds after rolls. A section that ends up empty is dropped.
    derived = filter (not . emptyBody . rsBody) (map derive sections)

    sectionsById = Map.fromList [(sectionId x, x) | x <- profileSections profile]

    derive s = case sectionBinding <$> Map.lookup (rsId s) sectionsById of
      Just (BindSkills spaces evidenced) ->
        let (ls, more) = skillLines (sectionsById Map.! rsId s) spaces evidenced
         in s {rsBody = SkillsBody ls, rsMore = more}
      Just BindReferences -> s {rsBody = ReferencesBody (references (sectionsById Map.! rsId s))}
      _ -> s

    held = holdings lib sections

    skillLines section spaces evidenced =
      let ranked = rankSkills lib target held section spaces evidenced
          kept = take (sectionMaxEntries section) ranked
          groupOrder = List.nub [tagGroup (rankedItem r) | r <- kept]
       in ( [ SkillLine
                g
                [ ResolvedSkill (tagId tag) (tagValue tag) (length (evidenceFor held (tagId tag))) (rankedScore r)
                | r <- kept
                , let tag = rankedItem r
                , tagGroup tag == g
                ]
            | g <- groupOrder
            ]
          , moreText (sectionOverflow section) (length ranked - length kept)
          )

    -- Contact details only for people who allow them.
    references section =
      [ ResolvedReference
          { refPerson = personId p
          , refName = personName p
          , refRelationship = personRelationship p
          , refTitle = personTitle p
          , refOrganisation = personOrganisation p
          , refEmail = if personShareContact p then personEmail p else Nothing
          , refPhone = if personShareContact p then personPhone p else Nothing
          , refWorkedOn = map entryTitle (rankedItem r `sharedWith` held)
          }
      | r <- take (sectionMaxEntries section) (rankReferences lib held section)
      , let p = rankedItem r
      ]
    sharedWith p h = [e | i <- holdOrder h, i `elem` personEntries p, Just e <- [Map.lookup i (libEntries lib)]]

    -- Step 6b, applied to every text that survived trimming.
    filled = map fillSection derived

    fillSection :: ResolvedSection -> (ResolvedSection, [ResolveWarning])
    fillSection s = case rsBody s of
      EntriesBody es ->
        let done = map fillEntry es
         in (s {rsBody = EntriesBody (map fst done)}, concatMap snd done)
      ParagraphsBody ps ->
        let done = [fillOne (ParagraphRef (rpId p)) (rpText p) (\t -> p {rpText = t}) | p <- ps]
         in (s {rsBody = ParagraphsBody (map fst done)}, concatMap snd done)
      SkillsBody _ -> (s, [])
      ReferencesBody _ -> (s, [])

    fillEntry :: ResolvedEntry -> (ResolvedEntry, [ResolveWarning])
    fillEntry e =
      let (description, descriptionWarnings) = case reDescription e of
            Nothing -> (Nothing, [])
            Just d -> let (d', w) = fillOne (EntryRef (reId e)) d id in (Just d', w)
          bullets = [fillOne (BulletRef (rbId b)) (rbText b) (\t -> b {rbText = t}) | b <- reBullets e]
       in ( e {reDescription = description, reBullets = map fst bullets}
          , descriptionWarnings <> concatMap snd bullets
          )

    fillOne :: ItemRef -> ResolvedText -> (ResolvedText -> a) -> (a, [ResolveWarning])
    fillOne item text rebuild =
      let (value, unfilled, unknown) = fillPlaceholders recipient (resolvedText text)
       in ( rebuild text {resolvedText = value}
          , map (UnfilledPlaceholder item) (List.nub unfilled) <> map (UnknownPlaceholder item) (List.nub unknown)
          )

    emptyBody = \case
      EntriesBody es -> null es
      ParagraphsBody ps -> null ps
      SkillsBody ls -> null ls
      ReferencesBody rs -> null rs



    resolveSection :: Section -> (ResolvedSection, [ResolveWarning])
    resolveSection section = case sectionBinding section of
      BindEntries kinds ->
        let
          ranked = rankEntries lib target marks section kinds
          (kept, overflow) = trim (sectionMaxEntries section) ranked
          built = map (buildEntry section) kept
          warnings =
            [PinsExceedEntryLimit (sectionId section) n (sectionMaxEntries section) | Just n <- [overflow]]
              <> concatMap snd built
         in
          ( ResolvedSection
              (sectionId section)
              (sectionHeading section)
              (EntriesBody (map fst built))
              (moreText (sectionOverflow section) (length ranked - length kept))
          , warnings
          )
      BindSkills {} -> (ResolvedSection (sectionId section) (sectionHeading section) (SkillsBody []) Nothing, [])
      BindReferences -> (ResolvedSection (sectionId section) (sectionHeading section) (ReferencesBody []) Nothing, [])
      BindParagraphs ->
        let
          ranked = rankParagraphs lib target marks section
          (kept, overflow) = trim (sectionMaxEntries section) ranked
          body =
            [ ResolvedParagraph (paragraphId p) text (rankedScore r) (rankedPinned r)
            | r <- kept
            , let p = rankedItem r
            , Just text <- [selectText lib target (paragraphText p)]
            ]
          warnings = [PinsExceedEntryLimit (sectionId section) n (sectionMaxEntries section) | Just n <- [overflow]]
         in
          (ResolvedSection (sectionId section) (sectionHeading section) (ParagraphsBody body) Nothing, warnings)

    buildEntry :: Section -> Ranked (Entry, [(Int, Bullet)]) -> (ResolvedEntry, [ResolveWarning])
    buildEntry section r =
      let
        (e, bullets) = rankedItem r
        ranked = rankBullets target marks bullets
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
            , reLocation = case entryPlace e of
                Just place -> Just (placeLine (stylePlaces style) place)
                Nothing -> entryLocation e
            , reUrl = entryUrl e
            , reDates = entryDates e
            , reDateText = Just (dateText (styleDates style) (entryDates e))
            , reDescription = description
            , reBullets =
                [ ResolvedBullet (bulletId b) text (rankedScore br) (rankedPinned br)
                | br <- kept
                , let (_, b) = rankedItem br
                , Just text <- [selectText lib target (bulletText b)]
                ]
            , reRoll = []
            , reRollMore = Nothing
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
          SkillsBody _ -> []
          ReferencesBody _ -> []
        | s <- map fst filled
        ]

    lintOne scope item text =
      lintText (libLint lib) scope item (resolvedRegister text) (resolvedText text)

-- The years of a date range as a roll prints them: "2016", "2019-2020" and
-- "2024-" with an en dash, empty when undated.
rollYears :: DateRange -> Text
rollYears = \case
  Undated -> ""
  Dated start Present -> year start <> "\x2013"
  Dated start (Until finish)
    | ymYear finish == ymYear start -> year start
    | otherwise -> year start <> "\x2013" <> year finish
  where
    year = T.pack . show . ymYear

-- An entry listed in a roll is in the document, so it counts as included.
sectionItems :: ResolvedSection -> [ItemRef]
sectionItems s = case rsBody s of
  EntriesBody es ->
    concatMap (\re -> EntryRef (reId re) : map (BulletRef . rbId) (reBullets re) <> map (EntryRef . riEntry) (reRoll re)) es
  ParagraphsBody ps -> map (ParagraphRef . rpId) ps
  SkillsBody _ -> []
  ReferencesBody _ -> []

-- Every item that appears in a resolved document.
includedItems :: ResolvedDocument -> [ItemRef]
includedItems = concatMap sectionItems . rdSections
