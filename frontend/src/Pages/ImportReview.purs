module Pages.ImportReview (page) where

import Prelude

import API.Editor as Api
import API.Request as Request
import Data.Array as Data.Array
import Data.Tuple (Tuple(..))
import Data.Array (delete, elem, filter, find, length, mapMaybe, null, snoc, sortWith)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith, trim)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks ((<#~>))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Foreign.Object as Object
import Store (Notice(..), Store, ask)
import Types.Api (LibraryView)
import Types.Core (entryKindName, namespaceLabel, unId)
import Types.Events (Command(..))
import Types.Import (Candidate, CandidateMatch(..), Decision(..), DiffState(..), FieldDiff, ImportField, ImportedFields, SourceSpec(..), importFieldLabel)
import UI.Field (button, checkField, dangerButton, selectField, smallButton, tallAreaField, textField)
import UI.Shell as Shell
import Utils.Format (formatDates)
import Utils.Hot (newHot)
import Utils.UUID (newId)

type Form =
  { adapter :: String
  , githubUser :: String
  , includeForks :: Boolean
  , tmdbPerson :: String
  , imdbName :: String
  , principals :: String
  , basics :: String
  , pasted :: String
  }

-- Import: run an adapter, then decide each staged candidate. Running an
-- adapter never changes the library. Only a decision does.
page :: Store -> Effect Nut
page store = do
  form <- newHot
    ( { adapter: "github", githubUser: "", includeForks: false, tmdbPerson: "", imdbName: "", principals: "", basics: "", pasted: "" } :: Form
    )
  staged <- newHot ({ candidates: [], library: Nothing } :: { candidates :: Array Candidate, library :: Maybe LibraryView })
  -- What the user typed over a candidate's fields, and which diff fields
  -- are ticked, by candidate id. Kept outside the list so reading the list
  -- again does not lose them.
  edits <- Ref.new (Object.empty :: Object.Object ImportedFields)
  ticks <- Ref.new (Object.empty :: Object.Object (Array ImportField))
  let
    -- Read the candidates and the library together, so a card is always
    -- drawn against the library its diff was computed from. Text the user
    -- typed over a candidate is put back into what is shown.
    reload = ask store Api.candidates \all -> ask store Api.library \library -> do
      typed <- Ref.read edits
      staged.push
        { candidates: all <#> \c -> c { candidateFields = fromMaybe c.candidateFields (Object.lookup (unId c.candidateId) typed) }
        , library: Just library
        }

    edit f = form.read >>= (form.poke <<< f)

    specOf :: Form -> Maybe SourceSpec
    specOf f = case f.adapter of
      "github" | trim f.githubUser /= "" ->
        Just (GitHubSource { githubUser: trim f.githubUser, githubIncludeForks: f.includeForks })
      "tmdb" -> (\n -> TmdbSource { tmdbPersonId: n }) <$> Int.fromString (trim f.tmdbPerson)
      "imdb" | trim f.imdbName /= "" ->
        Just
          ( ImdbFilesSource
              { imdbNameId: trim f.imdbName, imdbPrincipalsPath: trim f.principals, imdbBasicsPath: trim f.basics }
          )
      "imdb-paste" | trim f.pasted /= "" -> Just (ImdbPasteSource { imdbPasteText: f.pasted })
      _ -> Nothing

    run = do
      current <- form.read
      case specOf current of
        Nothing -> store.say (Bad "Fill in the source first.")
        Just spec -> do
          store.say (Good "Fetching. This can take a while.")
          ask store (Api.runImport spec) \result -> do
            store.say (Good ("Fetched " <> show result.runFetched <> " records, staged " <> show result.runStaged <> " for review."))
            reload

    decide :: Candidate -> Decision -> Effect Unit
    decide c decision = ask store (Api.decide c.candidateId decision) \_ -> do
      store.refresh
      reload

    fieldsOf :: Candidate -> Effect ImportedFields
    fieldsOf c = fromMaybe c.candidateFields <<< Object.lookup (unId c.candidateId) <$> Ref.read edits

    setField :: Candidate -> (ImportedFields -> ImportedFields) -> Effect Unit
    setField c f = do
      current <- fieldsOf c
      Ref.modify_ (Object.insert (unId c.candidateId) (f current)) edits

    -- Source changes are ticked to begin with. Conflicts are not: taking
    -- the incoming value over the user's edit has to be chosen.
    ticked :: Candidate -> Array FieldDiff -> Effect (Array ImportField)
    ticked c diff =
      fromMaybe (_.diffField <$> filter (\d -> d.diffState == SourceChanged) diff)
        <<< Object.lookup (unId c.candidateId) <$> Ref.read ticks

    tick c diff field on = do
      current <- ticked c diff
      Ref.modify_ (Object.insert (unId c.candidateId) (if on then snoc (delete field current) field else delete field current)) ticks

    createTag proposed = do
      tagId <- newId
      store.send
        [ TagCreated { tagId, tagNamespace: proposed.proposedNamespace, tagValue: proposed.proposedValue, tagGroup: Nothing } ]
        reload

    -- Entries that may already hold this credit, from another source or
    -- from an earlier accept. An unlinked one can take a merge; a linked
    -- one cannot, so the choice is to reject this candidate or keep both.
    similar :: Candidate -> Nut
    similar c =
      if null c.candidateSimilar then text_ ""
      else
        D.div_
          ( c.candidateSimilar <#> \s ->
              Shell.row
                ( [ Shell.muted ("Possibly already in the library: " <> s.similarTitle <> " (" <> formatDates s.similarDates <> ").") ]
                    <> case s.similarLinkedTo of
                      Nothing -> [ smallButton "Merge into it" (decide c (MergeInto { mergeEntry: s.similarEntry })) ]
                      Just adapter ->
                        [ Shell.muted
                            ( "It is linked to the " <> adapter
                                <> " source, so it cannot be merged into. Reject this candidate to keep one entry, or accept it to keep both."
                            )
                        ]
                )
          )

    -- Linked candidates whose diff holds source changes and no conflict.
    -- Applying their source changes takes nothing the user edited.
    sourceOnly :: Array Candidate -> Array { candidate :: Candidate, fields :: Array ImportField }
    sourceOnly = mapMaybe \c -> case c.candidateMatch of
      LinkedItem linked
        | not (elem Conflict (_.diffState <$> linked.matchDiff))
        , changed <- _.diffField <$> filter (\d -> d.diffState == SourceChanged) linked.matchDiff
        , not (null changed) -> Just { candidate: c, fields: changed }
      _ -> Nothing

    -- One decision at a time, in list order. A refusal stops the run and
    -- is shown; the decisions before it stand.
    applyAll :: Array { candidate :: Candidate, fields :: Array ImportField } -> Effect Unit
    applyAll pending = launchAff_ do
      let
        go done = case _ of
          [] -> pure (Right done)
          more -> case Data.Array.uncons more of
            Nothing -> pure (Right done)
            Just { head: p, tail } -> do
              result <- Api.decide p.candidate.candidateId (ApplyDiff { applyFields: p.fields })
              case result of
                Left err -> pure (Left (Tuple done err))
                Right _ -> go (done + 1) tail
      outcome <- go 0 pending
      liftEffect do
        case outcome of
          Right n -> store.say (Good ("Applied the source changes of " <> show n <> " candidates."))
          Left (Tuple n err) -> store.say (Bad ("Applied " <> show n <> ", then: " <> Request.describe err))
        store.refresh
        reload

    card :: LibraryView -> Candidate -> Nut
    card library c =
      Shell.card
        ( [ D.h3_ [ text_ (c.candidateFields.importedTitle <> " ") , Shell.muted (c.candidateAdapter <> " " <> c.candidateSourceId) ] ]
            <> case c.candidateMatch of
              NewItem ->
                [ Shell.row
                    [ textField "Title" c.candidateFields.importedTitle (\t -> setField c (_ { importedTitle = t }))
                    , textField "Description" c.candidateFields.importedDescription (\t -> setField c (_ { importedDescription = t }))
                    ]
                , Shell.muted
                    ( joinWith " | "
                        ( [ entryKindName c.candidateKind, formatDates c.candidateFields.importedDates ]
                            <> c.candidateFields.importedBullets
                        )
                    )
                , D.div [ DA.klass_ "chips" ]
                    ( c.candidateTags <#> \t -> case t.proposedExisting of
                        Just _ -> D.span [ DA.klass_ "chip" ] [ text_ (namespaceLabel t.proposedNamespace <> ":" <> t.proposedValue) ]
                        Nothing ->
                          smallButton
                            ("Create tag " <> namespaceLabel t.proposedNamespace <> ":" <> t.proposedValue)
                            (createTag t)
                    )
                , similar c
                , Shell.muted "Accepting attaches the tags that exist. A proposed tag that does not exist is only attached after you create it."
                , Shell.row
                    [ button "Accept as a new entry"
                        ( fieldsOf c >>= \fields ->
                            decide c (Accept { acceptFields: fields, acceptTags: mapMaybe _.proposedExisting c.candidateTags })
                        )
                    , selectField "or merge into"
                        ( [ { value: "", label: "choose an entry" } ]
                            <> (sortWith _.entryTitle library.viewEntries <#> \e -> { value: unId e.entryId, label: e.entryTitle })
                        )
                        ""
                        ( \chosen -> for_ (find (\e -> unId e.entryId == chosen) library.viewEntries) \e ->
                            decide c (MergeInto { mergeEntry: e.entryId })
                        )
                    , dangerButton "Reject" (decide c Reject)
                    ]
                ]
              LinkedItem linked ->
                [ Shell.muted
                    ( "Linked to "
                        <> maybe "an entry" _.entryTitle (find (\e -> e.entryId == linked.matchEntry) library.viewEntries)
                        <> ". Only ticked fields are overwritten."
                    )
                , D.table [ DA.klass_ "list" ]
                    [ D.thead_
                        [ D.tr_ (map (\h -> D.th_ [ text_ h ]) [ "Take incoming", "Field", "Yours now", "Incoming", "What happened" ]) ]
                    , D.tbody_
                        ( filter (\d -> d.diffState /= Unchanged) linked.matchDiff <#> \d ->
                            D.tr_
                              [ D.td_
                                  [ if elem d.diffState [ SourceChanged, Conflict ] then
                                      checkField "" (d.diffState == SourceChanged) (tick c linked.matchDiff d.diffField)
                                    else text_ ""
                                  ]
                              , D.td_ [ text_ (importFieldLabel d.diffField) ]
                              , D.td_ [ text_ d.diffCurrent ]
                              , D.td_ [ text_ d.diffIncoming ]
                              , D.td_
                                  [ text_ case d.diffState of
                                      SourceChanged -> "The source changed."
                                      UserEdited -> "You edited this. The source did not change. Kept."
                                      Conflict -> "You edited this and the source differs."
                                      Unchanged -> ""
                                  ]
                              ]
                        )
                    ]
                , Shell.row
                    [ button "Apply ticked fields"
                        (ticked c linked.matchDiff >>= \fields -> decide c (ApplyDiff { applyFields: fields }))
                    , dangerButton "Reject" (decide c Reject)
                    ]
                ]
        )
  reload
  pure $ Shell.page "Import"
    [ Shell.card
        [ Shell.heading "Run an adapter"
        , form.poll <#~> \f ->
            Shell.row
              ( [ selectField "Source"
                    [ { value: "github", label: "GitHub repositories" }
                    , { value: "tmdb", label: "TMDb credits" }
                    , { value: "imdb", label: "IMDb dataset files" }
                    , { value: "imdb-paste", label: "IMDb credits, copied and pasted" }
                    ]
                    f.adapter
                    (\a -> form.read >>= \current -> form.push current { adapter = a })
                ]
                  <> case f.adapter of
                    "tmdb" -> [ textField "TMDb person id" f.tmdbPerson (\t -> edit (_ { tmdbPerson = t })) ]
                    "imdb" ->
                      [ textField "IMDb name id (nm...)" f.imdbName (\t -> edit (_ { imdbName = t }))
                      , textField "Path to title.principals.tsv on the server" f.principals (\t -> edit (_ { principals = t }))
                      , textField "Path to title.basics.tsv on the server" f.basics (\t -> edit (_ { basics = t }))
                      ]
                    "imdb-paste" ->
                      [ tallAreaField 16
                          "Your credits, copied from your IMDb page from the first section heading to the last credit"
                          f.pasted
                          (\t -> edit (_ { pasted = t }))
                      ]
                    _ ->
                      [ textField "GitHub user" f.githubUser (\t -> edit (_ { githubUser = t }))
                      , checkField "Include forks" f.includeForks (\b -> edit (_ { includeForks = b }))
                      ]
                  <> [ button "Run" run ]
              )
        ]
    , staged.poll <#~> \state -> case state.library of
        Nothing -> Shell.muted "Loading."
        Just library ->
          if null state.candidates then Shell.muted "Nothing is staged for review."
          else
            let
              bulk = sourceOnly state.candidates
            in
              D.div_
                ( ( if null bulk then []
                    else
                      [ Shell.row
                          [ button
                              ("Apply the source changes of " <> show (length bulk) <> " linked candidates with no conflict")
                              (applyAll bulk)
                          ]
                      ]
                  )
                    <> (state.candidates <#> card library)
                )
    ]
