module Domain.Decide (
  Refusal (..),
  refusalText,
  decide,
  decideAll,
  seedEvents,
  defaultLint,
) where

import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

import Domain.Library
import Domain.Address (placeProblems)
import Domain.Query (queryTags)
import Types.Compose
import Types.Core
import Types.Events
import Types.Id (Id)
import Types.Import (SourceLink (..))
import Types.Work (Attribution (..), WorkDay (..))
import Data.Time (LocalTime (..))

-- One reason a command was refused, in words for the user.
newtype Refusal = Refusal Text
  deriving stock (Eq, Show)

refusalText :: Refusal -> Text
refusalText (Refusal t) = t

-- The events that bring an empty log to a usable library: the default
-- register and the default lint settings. They are appended once, at first
-- start, without passing through decide, because decide refuses the
-- creation of a default register.
seedEvents :: Id Register -> [DomainEvent]
seedEvents general =
  [ RegisterSaved (Register general "general" True)
  , LintConfigured defaultLint
  ]

defaultLint :: [LintSetting]
defaultLint =
  [ LintSetting (MaxLength 220) [LintBullets]
  , LintSetting NoFirstPerson [LintBullets, LintDescriptions]
  , LintSetting
      ( StartsWithVerb
          [ "built", "designed", "led", "wrote", "shipped", "ran", "created"
          , "implemented", "maintained", "migrated", "reduced", "improved"
          , "automated", "operated", "programmed", "managed", "delivered"
          ]
      )
      [LintBullets]
  , LintSetting (BannedWords ["synergy", "rockstar", "ninja", "passionate"]) [LintBullets, LintDescriptions, LintParagraphs]
  ]

-- Accept a batch of commands in order, each against the library the
-- previous ones produced. The batch is all or nothing.
decideAll :: [Template] -> Library -> [DomainEvent] -> Either [Refusal] Library
decideAll templates = go
  where
    go lib [] = Right lib
    go lib (e : es) = case decide templates lib e of
      [] -> go (apply e lib) es
      refusals -> Left refusals

-- The refusals for one command against one library. An empty list means the
-- command is accepted and becomes an event.
decide :: [Template] -> Library -> DomainEvent -> [Refusal]
decide templates lib = \case
  IdentitySet i ->
    concat
      [ check (all (filled . contactLabel) (identityContacts i)) "Every contact line needs a label."
      , check (all (filled . contactValue) (identityContacts i)) "Every contact line needs a value."
      , maybe [] (map Refusal . placeProblems "Your own") (identityPlace i)
      ]
  TagCreated t ->
    concat
      [ check (Map.notMember (tagId t) (libTags lib)) "A tag with this id already exists."
      , tagValueChecks (tagId t) (tagNamespace t) (tagValue t)
      , optionalText "group" (tagGroup t)
      ]
  TagRenamed {eventTag = t, eventValue = v} ->
    case Map.lookup t (libTags lib) of
      Nothing -> refuse "The tag does not exist."
      Just tag -> tagValueChecks t (tagNamespace tag) v
  TagMerged {eventFrom = from, eventInto = into} ->
    concat
      [ check (Map.member from (libTags lib)) "The tag to merge does not exist."
      , check (Map.member into (libTags lib)) "The tag to merge into does not exist."
      , check (from /= into) "A tag cannot be merged into itself."
      ]
  TagDeleted t ->
    case Map.lookup t (libTags lib) of
      Nothing -> refuse "The tag does not exist."
      Just tag ->
        let uses = tagUses t lib
         in check
              (uses == 0)
              ( "The tag "
                  <> tagLabel tag
                  <> " is used in "
                  <> T.pack (show uses)
                  <> " places. Merge it into another tag instead."
              )
  RegisterSaved r ->
    let existing = Map.lookup (registerId r) (libRegisters lib)
        others = filter ((/= registerId r) . registerId) (Map.elems (libRegisters lib))
     in concat
          [ check (trimmed (registerName r)) "An audience needs a name with no surrounding spaces."
          , check
              (all ((/= T.toLower (registerName r)) . T.toLower . registerName) others)
              "Another audience already has this name."
          , check
              (registerIsDefault r == maybe False registerIsDefault existing)
              "The default audience is fixed. An audience cannot become or stop being the default."
          ]
  RegisterDeleted r ->
    case Map.lookup r (libRegisters lib) of
      Nothing -> refuse "The audience does not exist."
      Just register ->
        concat
          [ check (not (registerIsDefault register)) "The default audience cannot be deleted."
          , check (not (registerUsed r)) "The audience has texts or a target uses it. Remove those first."
          ]
  EntrySaved e ->
    let existing = Map.lookup (entryId e) (libEntries lib)
        bulletsBefore = maybe [] entryBullets existing
     in concat
          [ check (filled (entryTitle e)) "An entry needs a title."
          , optionalText "organisation" (entryOrganisation e)
          , optionalText "location" (entryLocation e)
          , maybe [] (map Refusal . placeProblems "The entry's") (entryPlace e)
          , optionalText "URL" (entryUrl e)
          , dateChecks (entryDates e)
          , tagChecks (entryTags e)
          , variantChecks True (entryDescription e)
          , check
              (List.sort (entryBullets e) == List.sort bulletsBefore)
              "Saving an entry may reorder its bullets but cannot add or remove them."
          ]
  EntryDeleted e ->
    let counted = Map.findWithDefault 0 e (daysWorked lib)
     in concat
          [ check (Map.member e (libEntries lib)) "The entry does not exist."
          , check
              (counted == 0)
              ( T.pack (show counted)
                  <> " work days count toward this entry. Move them to another entry or mark them unassigned first."
              )
          ]
  BulletSaved b ->
    concat
      [ check (Map.member (bulletEntry b) (libEntries lib)) "The bullet's entry does not exist."
      , check
          (maybe True ((== bulletEntry b) . bulletEntry) (Map.lookup (bulletId b) (libBullets lib)))
          "A bullet cannot move to another entry."
      , tagChecks (bulletTags b)
      , variantChecks False (bulletText b)
      ]
  BulletDeleted b ->
    check (Map.member b (libBullets lib)) "The bullet does not exist."
  ParagraphSaved p ->
    concat
      [ check (filled (paragraphLabel p)) "A paragraph needs a label."
      , tagChecks (paragraphTags p)
      , variantChecks False (paragraphText p)
      ]
  ParagraphDeleted p ->
    check (Map.member p (libParagraphs lib)) "The paragraph does not exist."
  ProfileSaved p ->
    let sections = profileSections p
        template = List.find ((== profileTemplate p) . templateId) templates
     in concat
          [ check (filled (profileName p)) "A profile needs a name."
          , check
              (maybe True ((== profileDocument p) . profileDocument) (Map.lookup (profileId p) (libProfiles lib)))
              "A profile cannot change between resume and cover letter."
          , case template of
              Nothing -> refuse "The template does not exist."
              Just t ->
                check
                  (profileDocument p `elem` templateDocuments t)
                  "The template does not support this kind of document."
          , check (distinct (map sectionId sections)) "Two sections share an id."
          , concatMap (sectionChecks (profileDocument p)) sections
          ]
  ProfileDeleted p ->
    check (Map.member p (libProfiles lib)) "The profile does not exist."
  TargetSaved t ->
    let chain = targetFallback t
        preferredIsDefault = fmap registerId (defaultRegister lib) == Just (targetRegister t)
     in concat
          [ check (filled (targetName t)) "A target needs a name."
          , check (all (\w -> Map.member (weightTag w) (libTags lib)) (targetWeights t)) "A weight names a tag that does not exist."
          , check (distinct (map weightTag (targetWeights t))) "A tag is weighted twice."
          , check (Map.member (targetRegister t) (libRegisters lib)) "The preferred audience does not exist."
          , check (all (`Map.member` libRegisters lib) chain) "The fallback order names an audience that does not exist."
          , check (distinct chain) "The fallback order repeats an audience."
          , check
              (fmap registerId (defaultRegister lib) == lastOf chain)
              "The fallback order must end in the default audience."
          , check
              (preferredIsDefault || targetRegister t `notElem` chain)
              "The preferred audience must not also be in the fallback order."
          ]
  TargetDeleted t ->
    check (Map.member t (libTargets lib)) "The target does not exist."
  MarkSet {eventProfile = p, eventTarget = t, eventItem = item} ->
    case Map.lookup p (libProfiles lib) of
      Nothing -> refuse "The profile does not exist."
      Just profile ->
        concat
          [ check (Map.member t (libTargets lib)) "The target does not exist."
          , case (item, profileDocument profile) of
              (EntryRef e, Resume) -> check (Map.member e (libEntries lib)) "The entry does not exist."
              (BulletRef b, Resume) -> check (Map.member b (libBullets lib)) "The bullet does not exist."
              (ParagraphRef g, CoverLetter) -> check (Map.member g (libParagraphs lib)) "The paragraph does not exist."
              (ParagraphRef _, Resume) -> refuse "A paragraph cannot be pinned or excluded in a resume."
              (_, CoverLetter) -> refuse "Only paragraphs can be pinned or excluded in a cover letter."
          ]
  LintConfigured settings ->
    concatMap lintChecks settings
  SourceLinked l ->
    concat
      [ check (Map.member (linkEntry l) (libEntries lib)) "The entry does not exist."
      , check
          ( not
              ( any
                  (\o -> linkEntry o /= linkEntry l && linkAdapter o == linkAdapter l && linkSourceId o == linkSourceId l)
                  (Map.elems (libLinks lib))
              )
          )
          "Another entry is already linked to this source record."
      ]
  SourceUnlinked e ->
    check (Map.member e (libLinks lib)) "The entry has no source link."
  RollSaved r ->
    let listed = rollPins r <> rollExclusions r
     in concat
          [ check (Map.member (rollEntry r) (libEntries lib)) "The entry does not exist."
          , check (not (null (rollKinds r))) "A roll must list at least one entry kind."
          , check (distinct (rollKinds r)) "A roll lists an entry kind twice."
          , check (rollMax r >= 1) "A roll must allow at least one entry."
          , check (rollMinDays r >= 0) "The minimum number of days cannot be negative."
          , overflowChecks (rollOverflow r)
          , check (all (`Map.member` libTags lib) (queryTags (rollQuery r))) "A roll query names a tag that does not exist."
          , check (all (`Map.member` libEntries lib) listed) "A roll pins or excludes an entry that does not exist."
          , check (rollEntry r `notElem` listed) "A roll cannot pin or exclude its own entry."
          , check (distinct listed) "A roll pins or excludes an entry twice, or both pins and excludes it."
          ]
  RollRemoved e ->
    check (Map.member e (libRolls lib)) "The entry has no roll."
  WorkDaySaved d ->
    concat
      [ check (filled (workTitle d)) "A work day needs a title."
      , optionalText "production" (workProduction d)
      , optionalText "location" (workLocation d)
      , attributionChecks (workAttribution d)
      , case (workCall d, workWrap d) of
          (Nothing, Just _) -> refuse "A wrap time needs a call time."
          (Just call, Just wrap) ->
            check (wrap > LocalTime (workDate d) call) "The wrap must come after the call."
          _ -> []
      , check
          ( case workCalendarUid d of
              Nothing -> True
              Just uid ->
                not
                  ( any
                      (\o -> workDayId o /= workDayId d && workCalendarUid o == Just uid)
                      (Map.elems (libWorkDays lib))
                  )
          )
          "Another work day already comes from this calendar event."
      ]
  WorkDaysAttributed {eventDays = days, eventAttribution = a} ->
    concat
      [ check (not (null days)) "Choose at least one work day."
      , check (distinct days) "A work day is listed twice."
      , check (all (`Map.member` libWorkDays lib) days) "A work day does not exist."
      , attributionChecks a
      ]
  WorkDayDeleted d ->
    check (Map.member d (libWorkDays lib)) "The work day does not exist."
  TagsGrouped {eventTags = tags, eventGroup = g} ->
    concat
      [ check (not (null tags)) "Choose at least one tag."
      , check (distinct tags) "A tag is listed twice."
      , check (all (`Map.member` libTags lib) tags) "A tag does not exist."
      , optionalText "group" g
      ]
  PersonSaved p ->
    concat
      [ check (filled (personName p)) "A person needs a name."
      , optionalText "title" (personTitle p)
      , optionalText "organisation" (personOrganisation p)
      , optionalText "email" (personEmail p)
      , optionalText "phone" (personPhone p)
      , check (all (`Map.member` libTags lib) (personTags p)) "A person carries a tag that does not exist."
      , check (distinct (personTags p)) "A person carries a tag twice."
      , check (all (`Map.member` libEntries lib) (personEntries p)) "A person is linked to an entry that does not exist."
      , check (distinct (personEntries p)) "A person is linked to an entry twice."
      ]
  PersonDeleted p ->
    check (Map.member p (libPeople lib)) "The person does not exist."
  TagsApplied {eventItems = items, eventAdd = add, eventRemove = remove} ->
    concat
      [ check (not (null items)) "Choose at least one item."
      , check (distinct items) "An item is listed twice."
      , check (all itemExists items) "An item does not exist."
      , check (not (null (add <> remove))) "Choose at least one tag to add or remove."
      , check (distinct (add <> remove)) "A tag is listed twice, or both added and removed."
      , check (all (`Map.member` libTags lib) (add <> remove)) "A tag does not exist."
      ]
  PlacesSet {eventEntries = entries, eventPlace = place} ->
    concat
      [ check (not (null entries)) "Choose at least one entry."
      , check (distinct entries) "An entry is listed twice."
      , check (all (`Map.member` libEntries lib) entries) "An entry does not exist."
      , map Refusal (placeProblems "The" place)
      ]
  where
    itemExists = \case
      EntryRef i -> Map.member i (libEntries lib)
      BulletRef i -> Map.member i (libBullets lib)
      ParagraphRef i -> Map.member i (libParagraphs lib)
    attributionChecks = \case
      CountsToward e -> check (Map.member e (libEntries lib)) "The entry the work counts toward does not exist."
      _ -> []

    tagValueChecks self namespace value =
      concat
        [ check (trimmed value) "A tag needs a value with no surrounding spaces."
        , check
            ( not
                ( any
                    (\o -> tagId o /= self && tagNamespace o == namespace && T.toLower (tagValue o) == T.toLower value)
                    (Map.elems (libTags lib))
                )
            )
            "That tag already exists in this namespace."
        ]

    tagChecks tags =
      concat
        [ check (all (`Map.member` libTags lib) tags) "An item names a tag that does not exist. Create the tag first."
        , check (distinct tags) "An item lists a tag twice."
        ]

    -- Exactly one variant in the default register, at most one in each
    -- other register, no empty text. An entry description is the one place
    -- the default text may be empty: an entry may have no description.
    variantChecks allowEmptyDefault variants =
      let registers = map variantRegister variants
          isDefault v = fmap registerId (defaultRegister lib) == Just (variantRegister v)
          defaults = filter isDefault variants
          others = filter (not . isDefault) variants
       in concat
            [ check (all (`Map.member` libRegisters lib) registers) "A text names an audience that does not exist."
            , check (distinct registers) "An item has two texts for one audience."
            , check (length defaults == 1) "An item needs exactly one text for the default audience."
            , check (allowEmptyDefault || all (filled . variantText) defaults) "The default audience text is empty."
            , check (all (filled . variantText) others) "A text for an audience other than the default is empty. Remove it instead."
            ]

    dateChecks = \case
      Undated -> []
      Dated start end ->
        concat
          [ monthCheck start
          , case end of
              Present -> []
              Until finish ->
                monthCheck finish
                  <> check (finish `notBefore` start) "The end of a date range must not come before its start."
          ]

    monthCheck ym =
      check (maybe True (\m -> m >= 1 && m <= 12) (ymMonth ym) && ymYear ym >= 1900 && ymYear ym <= 2200) "A date needs a plausible year and, when it has a month, a month from 1 to 12."

    overflowChecks = \case
      Nothing -> []
      Just (Overflow wording) ->
        check (filled wording) "The words after the count of left-out items cannot be empty. Use \"more\", or switch the count off."
          <> check (T.length wording <= 40) "The words after the count of left-out items are limited to 40 characters."

    sectionChecks document s =
      concat
        [ check (filled (sectionHeading s)) "A section needs a heading."
        , check (sectionMaxEntries s >= 1) "A section must allow at least one entry."
        , check (sectionMaxBullets s >= 0) "The bullet limit cannot be negative."
        , overflowChecks (sectionOverflow s)
        , check (all (`Map.member` libTags lib) (queryTags (sectionQuery s))) "A section query names a tag that does not exist."
        , case (sectionBinding s, document) of
            (BindEntries kinds, Resume) ->
              check (not (null kinds)) "A resume section must bind at least one entry kind."
                <> check (distinct kinds) "A section lists an entry kind twice."
            (BindParagraphs, CoverLetter) -> []
            (BindParagraphs, Resume) -> refuse "A resume section cannot bind paragraphs."
            (BindEntries _, CoverLetter) -> refuse "A cover letter section cannot bind entries."
            (BindSkills {skillsNamespaces = spaces}, Resume) ->
              check (not (null spaces)) "A skills section must list at least one tag namespace."
                <> check (distinct spaces) "A skills section lists a namespace twice."
            (BindSkills {}, CoverLetter) -> refuse "A cover letter section cannot list skills."
            (BindReferences, Resume) -> []
            (BindReferences, CoverLetter) -> refuse "A cover letter section cannot list references."
        ]

    lintChecks setting =
      concat
        [ check (not (null (lintScopes setting))) "A lint rule must apply to something."
        , check (distinct (lintScopes setting)) "A lint rule lists a scope twice."
        , case lintRule setting of
            MaxLength n -> check (n > 0) "A maximum length must be positive."
            StartsWithVerb verbs -> check (not (null verbs) && all filled verbs) "The verb list must hold at least one word and no empty ones."
            NoFirstPerson -> []
            BannedWords ws -> check (not (null ws) && all filled ws) "The banned word list must hold at least one word and no empty ones."
        ]

    registerUsed r =
      let variants =
            concatMap entryDescription (Map.elems (libEntries lib))
              <> concatMap bulletText (Map.elems (libBullets lib))
              <> concatMap paragraphText (Map.elems (libParagraphs lib))
          inTarget t = targetRegister t == r || r `elem` targetFallback t
       in any ((== r) . variantRegister) variants || any inTarget (Map.elems (libTargets lib))

    optionalText name value =
      check (maybe True filled value) ("The " <> name <> " is present but empty. Leave it out instead.")

refuse :: Text -> [Refusal]
refuse t = [Refusal t]

check :: Bool -> Text -> [Refusal]
check ok t = if ok then [] else refuse t

filled :: Text -> Bool
filled = not . T.null . T.strip

trimmed :: Text -> Bool
trimmed t = filled t && T.strip t == t

distinct :: (Ord a) => [a] -> Bool
distinct xs = length (List.nub (List.sort xs)) == length xs

lastOf :: [a] -> Maybe a
lastOf = List.foldl' (\_ x -> Just x) Nothing

