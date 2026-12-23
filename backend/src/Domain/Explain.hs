module Domain.Explain (
  explainLists,
  explainItem,
  explainList,
  ruleLines,
  ruleSentence,
) where

import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..), comparing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Domain.Library
import Domain.Query (satisfies)
import Domain.Resolve
import Types.Compose
import Types.Core
import Types.Id (Id)
import Types.Why

-- Why an item is or is not in a document (D75).
--
-- The document itself is always the one Domain.Resolve produces. This
-- module walks the same checks the resolver applies, one at a time, and
-- says which one stopped an item. Ranking comes from the resolver's own
-- functions. Whether an item is printed is read from the resolved
-- document, never worked out a second time: if the checks here and the
-- document ever disagree, the trace says so in a StepUnexplained step
-- and reports what the document does.

data Ctx = Ctx
  { cLib :: Library
  , cProfile :: Profile
  , cTarget :: Target
  , cMarks :: Map ItemRef Mark
  , cOverride :: RenderOverride
  , cDoc :: ResolvedDocument
  , cDays :: Map (Id Entry) Int
  , cHeld :: Holdings
  }

context :: Library -> Draft -> Either Text Ctx
context lib draft = do
  profile <- maybe (Left "The profile does not exist.") Right (Map.lookup (draftProfile draft) (libProfiles lib))
  target <- maybe (Left "The target does not exist.") Right (Map.lookup (draftTarget draft) (libTargets lib))
  let marks = marksFor (profileId profile) (targetId target) lib
      doc = resolveWith 0 lib profile target marks (draftOverride draft) (draftRecipient draft)
  pure
    Ctx
      { cLib = lib
      , cProfile = profile
      , cTarget = target
      , cMarks = marks
      , cOverride = draftOverride draft
      , cDoc = doc
      , cDays = daysWorked lib
      , cHeld = holdings lib (rdSections doc)
      }

-- A list with its ranking worked out once, so that asking about many
-- items does not rank again for each.
data Prepared
  = PEntries Section [EntryKind] [Ranked (Entry, [(Int, Bullet)])] (Standing (Id Entry))
  | PParagraphs Section (Standing (Id Paragraph))
  | PRoll Roll Entry Bool (Map (Id Entry) Text) RollPlan
  | PSkills Section [Namespace] Bool (Standing (Id Tag))
  | PReferences Section (Standing (Id Person))

prepare :: Ctx -> ListRef -> Maybe Prepared
prepare ctx = \case
  SectionList s -> do
    section <- List.find ((== s) . sectionId) (profileSections (cProfile ctx))
    pure $ case sectionBinding section of
      BindEntries kinds ->
        let ranked = rankEntries (cLib ctx) (cTarget ctx) (cMarks ctx) section kinds
         in PEntries section kinds ranked (standing (sectionMaxEntries section) (entryId . fst) (entryTitle . fst) ranked)
      BindParagraphs ->
        let ranked = rankParagraphs (cLib ctx) (cTarget ctx) (cMarks ctx) section
         in PParagraphs section (standing (sectionMaxEntries section) paragraphId paragraphLabel ranked)
      BindSkills spaces evidenced ->
        PSkills section spaces evidenced (standing (sectionMaxEntries section) tagId tagLabel (rankSkills (cLib ctx) (cTarget ctx) (cHeld ctx) section spaces evidenced))
      BindReferences ->
        PReferences section (standing (sectionMaxEntries section) personId personName (rankReferences (cLib ctx) (cHeld ctx) section))
  RollList parent -> do
    roll <- Map.lookup parent (libRolls (cLib ctx))
    entry <- Map.lookup parent (libEntries (cLib ctx))
    let (printed, claimed) = claimedBefore ctx parent
    pure (PRoll roll entry printed claimed (rollPlan (cLib ctx) (cMarks ctx) (cDays ctx) (Map.keysSet claimed) roll))

-- The entries in the document in full, and the entries listed under
-- entries that come before the given one, each with where it is. Also
-- whether the given entry is printed at all. This is the resolver's
-- "claimed" set at the moment it fills the given entry's list.
claimedBefore :: Ctx -> Id Entry -> (Bool, Map (Id Entry) Text)
claimedBefore ctx parent = (isJust (List.find ((== parent) . reId . snd) flat), Map.union full earlier)
  where
    flat = [(s, re) | s <- rdSections (cDoc ctx), EntriesBody es <- [rsBody s], re <- es]
    full = Map.fromListWith (\_ old -> old) [(reId re, "printed in full in the section \x201C" <> rsHeading s <> "\x201D") | (s, re) <- flat]
    before = takeWhile ((/= parent) . reId . snd) flat
    earlier =
      Map.fromListWith
        (\_ old -> old)
        [(riEntry ri, "already listed under \x201C" <> reTitle re <> "\x201D") | (_, re) <- before, ri <- reRoll re]

data Outcome
  = Pass Text
  | Fail Text
  | NotChecked Text

data Check = Check StepKey Outcome [RuleLine]

stepTitleOf :: StepKey -> Text
stepTitleOf = \case
  StepSwitch -> "The section is switched on"
  StepParent -> "The entry it sits under is printed"
  StepSelf -> "It is not the entry the list belongs to"
  StepKind -> "It is a kind this list takes"
  StepAgreed -> "The person has agreed to be a reference"
  StepWeight -> "The target does not weigh it below zero"
  StepEvidence -> "Something the document prints shows it"
  StepListExcluded -> "It was not removed from this list"
  StepExcluded -> "It is not excluded for this profile and target"
  StepRule -> "Its tags meet the list's rule"
  StepDays -> "It has enough work days"
  StepElsewhere -> "It is not already in the document"
  StepLimit -> "It fits within the limit"
  StepText -> "It has text for this audience"
  StepUnexplained -> "The document agrees with these checks"

-- Checks after the first failure are reported as not reached.
runChecks :: [Check] -> [Step]
runChecks = go False
  where
    go _ [] = []
    go failed (Check key outcome rule : rest)
      | failed = Step key (stepTitleOf key) StepSkipped "" [] : go True rest
      | otherwise = case outcome of
          Pass detail -> Step key (stepTitleOf key) StepPassed detail rule : go False rest
          NotChecked detail -> Step key (stepTitleOf key) StepSkipped detail [] : go False rest
          Fail detail -> Step key (stepTitleOf key) StepFailed detail rule : go True rest

firstFailure :: [Check] -> Maybe StepKey
firstFailure checks = listToMaybe [key | Check key (Fail _) _ <- checks]

-- The checks one item goes through in one list, in order. Nothing when
-- the list cannot hold that sort of item at all.
judge :: Ctx -> Prepared -> Subject -> Maybe [Check]
judge ctx prepared subject = case (prepared, subject) of
  (PSkills section spaces evidenced placed, SubjectTag i) -> do
    tag <- Map.lookup i (libTags lib)
    let weight = scoreTags (cTarget ctx) [i]
        shown = evidenceFor (cHeld ctx) i
        names = [entryTitle e | e <- take 3 (mapMaybe (`Map.lookup` libEntries lib) shown)]
    pure
      [ switch section
      , Check
          StepKind
          ( if tagNamespace tag `elem` spaces
              then Pass ("It is a " <> namespaceLabel (tagNamespace tag) <> " tag.")
              else Fail ("The section lists " <> orList (map namespaceLabel spaces) <> " tags. This is a " <> namespaceLabel (tagNamespace tag) <> " tag.")
          )
          []
      , ruleCheck "tag, taken on its own," (sectionQuery section) [i]
      , Check
          StepWeight
          ( if weight >= 0
              then Pass ("The target \x201C" <> targetName (cTarget ctx) <> "\x201D gives it " <> T.pack (show weight) <> ".")
              else Fail ("The target \x201C" <> targetName (cTarget ctx) <> "\x201D gives it " <> T.pack (show weight) <> ". A skill the target weighs below zero is never listed.")
          )
          []
      , Check
          StepEvidence
          ( if not evidenced
              then NotChecked "This section lists a skill whether or not anything printed shows it."
              else
                if null shown
                  then Fail "No entry in this document has this tag, and no printed point has it. This section only lists skills the document shows."
                  else Pass (count (length shown) "entry" <> " in the document " <> (if length shown == 1 then "shows" else "show") <> " it: " <> T.intercalate ", " names <> (if length shown > 3 then " and others" else "") <> ".")
          )
          []
      , Check StepLimit (limitCheck skillWords (sectionMaxEntries section) placed i) []
      ]
  (PReferences section placed, SubjectPerson i) -> do
    p <- Map.lookup i (libPeople lib)
    pure
      [ switch section
      , Check
          StepAgreed
          ( case personReference p of
              Agreed _ -> Pass ""
              _ -> Fail "The person is not marked as having agreed to be a reference. Only people who agreed are printed."
          )
          []
      , ruleCheck "person" (sectionQuery section) (personTags p)
      , Check StepLimit (limitCheck referenceWords (sectionMaxEntries section) placed i) []
      ]
  (_, SubjectItem item) -> judgeChosen ctx prepared item
  _ -> Nothing
  where
    lib = cLib ctx

    switch section =
      Check
        StepSwitch
        ( if sectionId section `elem` overrideDisabled (cOverride ctx)
            then Fail "This section is switched off in the composer for this document."
            else Pass ""
        )
        []

    ruleCheck = ruleCheckWith lib

    skillWords = Wording "section" "The order is the target's weight, then how many entries in the document show the skill, then the name." (\n -> "The target gives this one " <> T.pack (show n) <> ".") (\t n -> "The last one printed is \x201C" <> t <> "\x201D, which the target gives " <> T.pack (show n) <> ".")
    referenceWords = Wording "section" "The order is how many entries in the document the person worked on with you, then the name." (\n -> "This person shares " <> count n "entry" <> " with the document.") (\t n -> "The last one printed is " <> t <> ", who shares " <> T.pack (show n) <> ".")

-- The tag rule of a list against a set of tags.
ruleCheckWith :: Library -> Text -> Query -> [Id Tag] -> Check
ruleCheckWith lib what query tags =
  let rule = ruleLines (libTags lib) tags query
      names = [tagLabel t | i <- tags, Just t <- [Map.lookup i (libTags lib)]]
      has = if null names then "The " <> what <> " has no tags." else "The " <> what <> " has the tags " <> T.intercalate ", " names <> "."
   in if satisfies (libTags lib) tags query
        then Check StepRule (Pass (if query == QTrue then "The list has no rule." else has)) rule
        else Check StepRule (Fail (has <> " The rule is \x201C" <> ruleSentence (libTags lib) query <> "\x201D. The lines marked below are the ones it does not meet.")) rule

-- The checks for an entry, bullet or paragraph.
judgeChosen :: Ctx -> Prepared -> ItemRef -> Maybe [Check]
judgeChosen ctx prepared item = case (prepared, item) of
  (PEntries section kinds _ placed, EntryRef i) -> do
    e <- Map.lookup i (libEntries lib)
    pure
      [ switch section
      , Check StepKind (kindCheck kinds e) []
      , excludedCheck item
      , ruleCheck "entry" (sectionQuery section) (entryTags e)
      , Check StepLimit (limitCheck (chosenWords "section") (sectionMaxEntries section) placed i) []
      ]
  (PEntries section kinds ranked placed, BulletRef i) -> do
    b <- Map.lookup i (libBullets lib)
    e <- Map.lookup (bulletEntry b) (libEntries lib)
    if entryKind e `notElem` kinds
      then Nothing
      else
        let inSection = List.find ((== entryId e) . entryId . fst . rankedItem) ranked
            eligible = maybe [] (snd . rankedItem) inSection
            placedBullets = standing (sectionMaxBullets section) (bulletId . snd) (bulletName . snd) (rankBullets (cTarget ctx) (cMarks ctx) eligible)
            tags = List.nub (bulletTags b <> entryTags e)
         in Just
              [ switch section
              , Check
                  StepParent
                  ( if entryId e `Set.member` stKept placed
                      then Pass ("Its entry \x201C" <> entryTitle e <> "\x201D is printed in this section.")
                      else Fail ("Its entry \x201C" <> entryTitle e <> "\x201D is not printed in this section. Ask why about the entry.")
                  )
                  []
              , excludedCheck item
              , if null (bulletTags b)
                  then Check StepRule (Pass "The point has no tags of its own, so it goes where its entry goes.") []
                  else ruleCheck "point together with its entry" (sectionQuery section) tags
              , Check StepLimit (limitCheck (chosenWords "entry") (sectionMaxBullets section) placedBullets i) []
              , textCheck (bulletText b)
              ]
  (PParagraphs section placed, ParagraphRef i) -> do
    p <- Map.lookup i (libParagraphs lib)
    pure
      [ switch section
      , excludedCheck item
      , ruleCheck "paragraph" (sectionQuery section) (paragraphTags p)
      , Check StepLimit (limitCheck (chosenWords "section") (sectionMaxEntries section) placed i) []
      , textCheck (paragraphText p)
      ]
  (PRoll roll parent printed claimed plan, EntryRef i) -> do
    e <- Map.lookup i (libEntries lib)
    let pin = i `elem` rollPins roll
        unlessPinned outcome = if pin then NotChecked "Pinned to this list, so this is not checked." else outcome
        days = Map.findWithDefault 0 i (cDays ctx)
    pure
      [ Check
          StepParent
          ( if printed
              then Pass ("\x201C" <> entryTitle parent <> "\x201D is printed in this document.")
              else Fail ("\x201C" <> entryTitle parent <> "\x201D is not printed in this document, so the list under it is not printed either. Ask why about that entry.")
          )
          []
      , Check StepSelf (if i == rollEntry roll then Fail "This is the entry the list belongs to. An entry is never listed under itself." else Pass "") []
      , Check StepKind (unlessPinned (kindCheck (rollKinds roll) e)) []
      , Check
          StepListExcluded
          (if i `elem` rollExclusions roll then Fail "It was removed from this list by hand. The list's settings name it under the entries to leave out." else Pass "")
          []
      , excludedCheck item
      , if pin
          then Check StepRule (NotChecked "Pinned to this list, so this is not checked.") []
          else ruleCheck "entry" (rollQuery roll) (entryTags e)
      , Check
          StepDays
          ( unlessPinned $
              if days >= rollMinDays roll
                then Pass (if rollMinDays roll > 0 then "The list needs " <> count (rollMinDays roll) "work day" <> "; this entry has " <> T.pack (show days) <> "." else "The list sets no minimum.")
                else Fail ("The list needs at least " <> count (rollMinDays roll) "work day" <> ". The work log has " <> T.pack (show days) <> " for this entry.")
          )
          []
      , Check
          StepElsewhere
          ( case Map.lookup i claimed of
              Just place -> Fail ("It is " <> place <> ". An entry is printed once in a document.")
              Nothing -> Pass ""
          )
          []
      , Check StepLimit (if pin then Pass "Pinned entries are always listed." else rollLimit roll plan e) []
      ]
  _ -> Nothing
  where
    lib = cLib ctx

    switch section =
      Check
        StepSwitch
        ( if sectionId section `elem` overrideDisabled (cOverride ctx)
            then Fail "This section is switched off in the composer for this document."
            else Pass ""
        )
        []

    kindCheck kinds e
      | entryKind e `elem` kinds = Pass ("It is " <> kindName (entryKind e) <> ".")
      | otherwise = Fail ("The list takes " <> orList (map kindName kinds) <> ". This entry is " <> kindName (entryKind e) <> ".")

    excludedCheck ref =
      Check
        StepExcluded
        ( if Map.lookup ref (cMarks ctx) == Just Excluded
            then Fail ("It is excluded by hand for the profile \x201C" <> profileName (cProfile ctx) <> "\x201D and the target \x201C" <> targetName (cTarget ctx) <> "\x201D. The composer can put it back.")
            else Pass ""
        )
        []

    ruleCheck = ruleCheckWith lib

    textCheck variants =
      Check
        StepText
        ( case selectText lib (cTarget ctx) variants of
            Just _ -> Pass ""
            Nothing -> Fail "It has no text for this target's audience, for the fallback audiences, or for the default audience, so nothing is printed. It still takes one of the places the limit allows."
        )
        []

    rollLimit roll plan e =
      let matched = planMatched plan
          room = planRoom plan
          n = length matched
          describe x = bracket (rollYears (entryDates x)) (Map.findWithDefault 0 (entryId x) (cDays ctx))
          bracket years days = T.intercalate ", " (filter (not . T.null) [years, count days "work day"])
          order = case rollOrder roll of
            MostDaysFirst -> "most work days first, then most recent"
            NewestFirst -> "most recent first"
          capacity =
            "The list holds at most " <> T.pack (show (rollMax roll))
              <> (if null (planPins plan) then "" else ", and " <> T.pack (show (length (planPins plan))) <> " of those places go to pinned entries")
              <> "."
       in case List.findIndex ((== entryId e) . entryId) matched of
            Nothing -> Fail "It did not reach the ranking."
            Just k
              | k < room -> Pass ("It ranks " <> T.pack (show (k + 1)) <> " of " <> T.pack (show n) <> " that pass. " <> capacity)
              | otherwise ->
                  Fail $
                    "It ranks " <> T.pack (show (k + 1)) <> " of " <> T.pack (show n) <> " that pass. " <> capacity
                      <> " The order is " <> order <> ". This entry: " <> describe e <> "."
                      <> case drop (room - 1) (take room matched) of
                        [lastIn] -> " The last one listed is \x201C" <> entryTitle lastIn <> "\x201D: " <> describe lastIn <> "."
                        _ -> ""

-- Where each item of a ranked list stands, worked out once per list: its
-- rank and score, which items the limit keeps, and the last one kept.
data Standing i = Standing
  { stTotal :: Int
  , stPins :: Int
  , stWhere :: Map i (Int, Int)
  , stKept :: Set.Set i
  , stLast :: Maybe (Text, Int)
  }

standing :: (Ord i) => Int -> (a -> i) -> (a -> Text) -> [Ranked a] -> Standing i
standing limit ident title ranked =
  Standing
    { stTotal = length ranked
    , stPins = length (filter rankedPinned ranked)
    , stWhere = Map.fromList [(ident (rankedItem r), (k, rankedScore r)) | (k, r) <- zip [1 ..] ranked]
    , stKept = Set.fromList (map (ident . rankedItem) kept)
    , stLast = (\r -> (title (rankedItem r), rankedScore r)) <$> listToMaybe (reverse kept)
    }
  where
    (kept, _) = trim limit ranked

-- Whether an item fits a section's limit, from the resolver's ranking.
data Wording = Wording
  { wHolder :: Text
  , wOrder :: Text
  , wThis :: Int -> Text
  , wLast :: Text -> Int -> Text
  }

chosenWords :: Text -> Wording
chosenWords holder =
  Wording
    holder
    "The order is pinned first, then score for this target, then priority, then position or recency."
    (\n -> "This one scores " <> T.pack (show n) <> ".")
    (\t n -> "The last one printed is \x201C" <> t <> "\x201D, which scores " <> T.pack (show n) <> ".")

limitCheck :: (Ord i) => Wording -> Int -> Standing i -> i -> Outcome
limitCheck wording limit placed i =
  case Map.lookup i (stWhere placed) of
    Nothing -> Fail "It did not reach the ranking."
    Just (k, score) ->
      let place = "It ranks " <> T.pack (show k) <> " of " <> T.pack (show (stTotal placed)) <> " that pass. The " <> wHolder wording <> " prints at most " <> T.pack (show limit) <> "."
       in if i `Set.member` stKept placed
            then Pass place
            else
              Fail $
                place
                  <> ( if stPins placed > limit
                        then " " <> T.pack (show (stPins placed)) <> " items are pinned, which is more than the limit, so only the pinned ones are printed."
                        else
                          " " <> wOrder wording <> " " <> wThis wording score
                            <> maybe "" (\(t, sc) -> " " <> wLast wording t sc) (stLast placed)
                     )

-- A tag rule written out one line per part, each marked with whether the
-- given tags meet it. Depth is the nesting, for indenting.
ruleLines :: Map (Id Tag) Tag -> [Id Tag] -> Query -> [RuleLine]
ruleLines tags have = go 0
  where
    holds = satisfies tags have
    go depth query = case query of
      QTrue -> [RuleLine depth "Everything passes" True]
      QTag t -> [RuleLine depth ("Has the tag " <> tagName tags t) (holds query)]
      QNamespace n -> [RuleLine depth ("Has any " <> namespaceLabel n <> " tag") (holds query)]
      QAnd qs -> RuleLine depth "All of these" (holds query) : concatMap (go (depth + 1)) qs
      QOr qs -> RuleLine depth "At least one of these" (holds query) : concatMap (go (depth + 1)) qs
      QNot (QTag t) -> [RuleLine depth ("Does not have the tag " <> tagName tags t) (holds query)]
      QNot (QNamespace n) -> [RuleLine depth ("Has no " <> namespaceLabel n <> " tag") (holds query)]
      QNot q -> RuleLine depth "Not what follows" (holds query) : go (depth + 1) q

ruleSentence :: Map (Id Tag) Tag -> Query -> Text
ruleSentence tags = \case
  QTrue -> "everything"
  QTag t -> tagName tags t
  QNamespace n -> "any " <> namespaceLabel n <> " tag"
  QAnd qs -> "all of (" <> T.intercalate "; " (map (ruleSentence tags) qs) <> ")"
  QOr qs -> "at least one of (" <> T.intercalate "; " (map (ruleSentence tags) qs) <> ")"
  QNot q -> "not " <> ruleSentence tags q

tagName :: Map (Id Tag) Tag -> Id Tag -> Text
tagName tags t = maybe "a deleted tag" tagLabel (Map.lookup t tags)

kindName :: EntryKind -> Text
kindName = T.toLower . T.pack . show

orList :: [Text] -> Text
orList = \case
  [] -> "nothing"
  [a] -> a
  xs -> T.intercalate ", " (init xs) <> " or " <> last xs

count :: Int -> Text -> Text
count n noun = T.pack (show n) <> " " <> noun <> (if n == 1 then "" else "s")

bulletName :: Bullet -> Text
bulletName b = case bulletText b of
  v : _ -> let t = T.strip (variantText v) in if T.length t > 70 then T.take 69 t <> "\x2026" else t
  [] -> "a point with no text"

subjectTitle :: Library -> Subject -> Text
subjectTitle lib = \case
  SubjectItem item -> itemTitle lib item
  SubjectTag i -> tagName (libTags lib) i
  SubjectPerson i -> maybe "a deleted person" personName (Map.lookup i (libPeople lib))

itemTitle :: Library -> ItemRef -> Text
itemTitle lib = \case
  EntryRef i -> maybe "a deleted entry" entryName (Map.lookup i (libEntries lib))
  BulletRef i -> maybe "a deleted point" bulletName (Map.lookup i (libBullets lib))
  ParagraphRef i -> maybe "a deleted paragraph" paragraphLabel (Map.lookup i (libParagraphs lib))

entryName :: Entry -> Text
entryName e = entryTitle e <> maybe "" (", " <>) (entryOrganisation e)

-- What the document does, read from the document.
printedIn :: ResolvedDocument -> ListRef -> [Subject]
printedIn doc = \case
  SectionList s ->
    concat
      [ case rsBody section of
        EntriesBody es -> concatMap (\re -> entry (reId re) : map (SubjectItem . BulletRef . rbId) (reBullets re)) es
        ParagraphsBody ps -> map (SubjectItem . ParagraphRef . rpId) ps
        SkillsBody ls -> [SubjectTag (skTag sk) | l <- ls, sk <- slSkills l]
        ReferencesBody rs -> map (SubjectPerson . refPerson) rs
      | section <- rdSections doc
      , rsId section == s
      ]
  RollList parent ->
    [ entry (riEntry ri)
    | section <- rdSections doc
    , EntriesBody es <- [rsBody section]
    , re <- es
    , reId re == parent
    , ri <- reRoll re
    ]
  where
    entry = SubjectItem . EntryRef

listNameOf :: Ctx -> ListRef -> Text
listNameOf ctx = \case
  SectionList s -> maybe "a deleted section" (\x -> "Section: " <> sectionHeading x) (List.find ((== s) . sectionId) (profileSections (cProfile ctx)))
  RollList parent -> "List under: " <> maybe "a deleted entry" entryName (Map.lookup parent (libEntries (cLib ctx)))

traceFor :: Ctx -> ListRef -> Prepared -> Subject -> Maybe Trace
traceFor ctx ref prepared item = do
  checks <- judge ctx prepared item
  let steps = runChecks checks
      derived = all ((/= StepFailed) . stepResult) steps
      actual = item `elem` printedIn (cDoc ctx) ref
      mismatch =
        [ Step
          StepUnexplained
          (stepTitleOf StepUnexplained)
          StepFailed
          ( "These checks say it "
              <> (if derived then "is" else "is not")
              <> " printed here, and the document "
              <> (if actual then "prints it" else "does not print it")
              <> ". The document is right. This is a defect in the explanation; please report it."
          )
          []
        | derived /= actual
        ]
      summary
        | not (null mismatch) = if actual then "Printed here, for a reason these checks do not show." else "Left out, for a reason these checks do not show."
        | actual = "Printed here."
        | otherwise = maybe "Left out." stepDetail (List.find ((== StepFailed) . stepResult) steps)
  pure (Trace ref (listNameOf ctx ref) actual summary (steps <> mismatch))

allLists :: Ctx -> [ListRef]
allLists ctx =
  map (SectionList . sectionId) (profileSections (cProfile ctx))
    <> map RollList (Map.keys (libRolls (cLib ctx)))

explainItem :: Library -> Draft -> Subject -> Either Text ItemWhy
explainItem lib draft subject = do
  ctx <- context lib draft
  let traces = mapMaybe (\ref -> prepare ctx ref >>= \p -> traceFor ctx ref p subject) (allLists ctx)
      passed t = length (takeWhile ((/= StepFailed) . stepResult) (traceSteps t))
      tags = case subject of
        SubjectItem item -> itemTags lib item
        SubjectTag t -> [t]
        SubjectPerson p -> maybe [] personTags (Map.lookup p (libPeople lib))
      weights = Map.fromList [(weightTag w, weightValue w) | w <- targetWeights (cTarget ctx)]
      entries ids = [Named (SubjectItem (EntryRef (entryId e))) (entryName e) | i <- ids, Just e <- [Map.lookup i (libEntries lib)]]
      (evidenceTitle, evidence) = case subject of
        SubjectTag t -> ("Entries in this document that show it", entries (evidenceFor (cHeld ctx) t))
        SubjectPerson p ->
          ( "Entries in this document worked on together"
          , entries [i | i <- holdOrder (cHeld ctx), i `elem` maybe [] personEntries (Map.lookup p (libPeople lib))]
          )
        SubjectItem _ -> ("", [])
  pure
    ItemWhy
      { whyItem = subject
      , whyTitle = subjectTitle lib subject
      , whyShown = any traceShown traces
      , whyTags = [tagName (libTags lib) t | t <- tags]
      , whyScore = [ScorePart (tagName (libTags lib) t) w | t <- tags, Just w <- [Map.lookup t weights], w /= 0]
      , whyTraces = List.sortBy (comparing (\t -> (Down (traceShown t), Down (passed t)))) traces
      , whyEvidenceTitle = evidenceTitle
      , whyEvidence = evidence
      }

-- The lists of a document in reading order: each section, then the lists
-- under the entries it prints; last the lists whose entry is not printed.
explainLists :: Library -> Draft -> Either Text [ListSummary]
explainLists lib draft = do
  ctx <- context lib draft
  let doc = cDoc ctx
      resolvedById = Map.fromList [(rsId s, s) | s <- rdSections doc]
      rollsOf s =
        [ ListSummary (RollList (reId re)) (listNameOf ctx (RollList (reId re))) (length (reRoll re)) Nothing
        | EntriesBody es <- [rsBody s]
        , re <- es
        , Map.member (reId re) (libRolls lib)
        ]
      printedParents = Set.fromList [reId re | s <- rdSections doc, EntriesBody es <- [rsBody s], re <- es]
      sectionRow section =
        let ref = SectionList (sectionId section)
            resolved = Map.lookup (sectionId section) resolvedById
            printed = case rsBody <$> resolved of
              Just (EntriesBody es) -> length es
              Just (ParagraphsBody ps) -> length ps
              Just (SkillsBody ls) -> sum [length (slSkills l) | l <- ls]
              Just (ReferencesBody rs) -> length rs
              Nothing -> 0
            note
              | sectionId section `elem` overrideDisabled (cOverride ctx) = Just "Switched off in the composer."
              | printed == 0 = Just "Empty, so the heading is not printed."
              | otherwise = Nothing
         in ListSummary ref (listNameOf ctx ref) printed note : maybe [] rollsOf resolved
      orphans =
        [ ListSummary (RollList parent) (listNameOf ctx (RollList parent)) 0 (Just "Not printed: the entry it sits under is not in this document.")
        | parent <- Map.keys (libRolls lib)
        , parent `Set.notMember` printedParents
        ]
  pure (concatMap sectionRow (orderSections emptyOverride {overrideOrder = overrideOrder (cOverride ctx)} (profileSections (cProfile ctx))) <> orphans)

stoppedCap :: Int
stoppedCap = 300

-- One list seen from its own side: every item that could be in it, and
-- the check that stopped each one that is not.
explainList :: Library -> Draft -> ListRef -> Either Text ListWhy
explainList lib draft ref = do
  ctx <- context lib draft
  prepared <- maybe (Left "The list does not exist.") Right (prepare ctx ref)
  let universe = case prepared of
        PParagraphs {} -> map (SubjectItem . ParagraphRef . paragraphId) (Map.elems (libParagraphs lib))
        PSkills {} -> map (SubjectTag . tagId) (List.sortOn (T.toLower . tagLabel) (Map.elems (libTags lib)))
        PReferences {} -> map (SubjectPerson . personId) (List.sortOn personName (Map.elems (libPeople lib)))
        _ -> map (SubjectItem . EntryRef . entryId) (List.sortBy (comparing (\e -> (Down (recency (entryDates e)), entryTitle e, entryId e))) (Map.elems (libEntries lib)))
      judged = [(item, checks) | item <- universe, Just checks <- [judge ctx prepared item]]
      keys = case judged of
        (_, checks) : _ -> [key | Check key _ _ <- checks]
        [] -> []
      stoppedAt key = [item | (item, checks) <- judged, firstFailure checks == Just key]
      stages = snd (List.mapAccumL stage (length judged) keys)
      stage reached key =
        let stopped = stoppedAt key
            n = length stopped
         in (reached - n, Stage key (stepTitleOf key) reached (reached - n) (map named (take stoppedCap stopped)) n)
      named item = Named item (subjectTitle lib item)
      own = \case
        SubjectItem (BulletRef _) -> False
        _ -> True
  pure
    ListWhy
      { listWhyRef = ref
      , listWhyName = listNameOf ctx ref
      , listWhySettings = settings ctx prepared
      , listWhyStages = stages
      , listWhyPrinted = map named (filter own (printedIn (cDoc ctx) ref))
      }

settings :: Ctx -> Prepared -> [Text]
settings ctx = \case
  PEntries section kinds _ _ ->
    [ "Takes " <> orList (map kindName kinds) <> "."
    , "Rule: " <> ruleSentence tags (sectionQuery section) <> "."
    , "Prints at most " <> count (sectionMaxEntries section) "entry" <> ", each with at most " <> count (sectionMaxBullets section) "point" <> "."
    , "Order: pinned first, then score for the target \x201C" <> targetName (cTarget ctx) <> "\x201D, then priority, then most recent."
    ]
  PParagraphs section _ ->
    [ "Takes paragraphs."
    , "Rule: " <> ruleSentence tags (sectionQuery section) <> "."
    , "Prints at most " <> T.pack (show (sectionMaxEntries section)) <> "."
    ]
  PRoll roll _ _ _ plan ->
    [ "Takes " <> orList (map kindName (rollKinds roll)) <> "."
    , "Rule: " <> ruleSentence tags (rollQuery roll) <> "."
    , if rollMinDays roll > 0 then "Needs at least " <> count (rollMinDays roll) "work day" <> "." else "Sets no minimum of work days."
    , "Lists at most " <> T.pack (show (rollMax roll)) <> "; " <> T.pack (show (length (planPins plan))) <> " pinned, " <> T.pack (show (length (rollExclusions roll))) <> " removed by hand."
    , case rollOrder roll of
        MostDaysFirst -> "Order: most work days first, then most recent."
        NewestFirst -> "Order: most recent first."
    , "An entry already printed elsewhere in the document is not listed again."
    ]
  PSkills section spaces evidenced _ ->
    [ "Takes " <> orList (map namespaceLabel spaces) <> " tags."
    , "Rule, tested on each tag by itself: " <> ruleSentence tags (sectionQuery section) <> "."
    , "A tag the target weighs below zero is left out."
    , if evidenced then "Lists only skills that an entry or printed point in the document shows." else "Lists skills whether or not the document shows them."
    , "Prints at most " <> T.pack (show (sectionMaxEntries section)) <> "."
    , "Order: the target's weight, then how many entries in the document show the skill, then the name."
    ]
  PReferences section _ ->
    [ "Takes people who have agreed to be a reference."
    , "Rule, tested on the person's tags: " <> ruleSentence tags (sectionQuery section) <> "."
    , "Prints at most " <> T.pack (show (sectionMaxEntries section)) <> "."
    , "Order: how many entries in the document the person worked on with you, then the name."
    ]
  where
    tags = libTags (cLib ctx)
