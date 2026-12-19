module Pages.Composer (page) where

import Prelude

import API.Editor as Api
import Data.Array (deleteAt, elem, filter, find, head, index, insertAt, length, mapWithIndex, null, sortWith)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Self as Self
import Deku.Hooks ((<#~>))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Effect.Timer (clearTimeout, setTimeout)
import FRP.Poll (Poll)
import API.Request as Request
import Store (Notice(..), Store, ask, loaded)
import Types.Api (LibraryView)
import Types.Compose (Draft, LintWarning, Mark(..), Profile, RenderOverride, ResolveWarning(..), ResolvedDocument, Section, emptyOverride)
import Types.Core (Id, ItemRef(..), ProfileT, SectionT, TargetT, unId)
import Types.Events (Command(..))
import Types.RemoteData (RemoteData(..))
import UI.Field (button, checkField, selectField, smallButton)
import UI.Preview (preview)
import UI.Shell as Shell
import Utils.Hot (newHot)

-- What the composer has chosen. Nothing means no Profile or no Target is
-- chosen yet.
type Choice =
  { profile :: Maybe (Id ProfileT)
  , target :: Maybe (Id TargetT)
  , override :: RenderOverride
  }

-- The composer.
--
-- Its state is one Poll, composer, derived from the choice of Profile and
-- Target, the render override, and the library's log position. Whenever
-- that Poll gives a new value the draft is sent to the backend, after a
-- short pause so a burst of changes makes one request, and the answer is
-- shown. The frontend does not resolve anything: pins and exclusions are
-- sent as commands, the library is read again, the position changes, and
-- the composer asks for a new resolution.
page :: Store -> Effect Nut
page store = do
  choice <- newHot ({ profile: Nothing, target: Nothing, override: emptyOverride } :: Choice)
  resolved <- newHot (NotAsked :: RemoteData ResolvedDocument)
  timer <- Ref.new Nothing
  -- Counts requests, so an answer that arrives after a newer request was
  -- sent is dropped.
  latest <- Ref.new 0
  let
    composer :: Poll { draft :: Maybe Draft, position :: Int }
    composer = ado
      c <- choice.poll
      library <- loaded store
      in
        { position: library.viewPosition
        , draft: ado
            draftProfile <- c.profile
            draftTarget <- c.target
            in { draftProfile, draftTarget, draftOverride: c.override }
        }

    request :: Maybe Draft -> Effect Unit
    request = case _ of
      Nothing -> resolved.push NotAsked
      Just draft -> do
        Ref.read timer >>= maybe (pure unit) clearTimeout
        id <- setTimeout 250 do
          ticket <- Ref.modify (_ + 1) latest
          launchAff_ do
            result <- Api.resolve draft
            liftEffect do
              current <- Ref.read latest
              when (current == ticket) $ resolved.push case result of
                Left err -> Failure (Request.describe err)
                Right document -> Success document
        Ref.write (Just id) timer

    change f = choice.read >>= (choice.push <<< f)

    setMark :: Draft -> ItemRef -> Maybe Mark -> Effect Unit
    setMark draft item mark =
      store.send
        [ MarkSet { eventProfile: draft.draftProfile, eventTarget: draft.draftTarget, eventItem: item, eventMark: mark } ]
        (pure unit)

    publish draft = ask store (Api.publish draft) \snapshot -> do
      library <- store.now
      let base = maybe "" _.viewShareBase (Shell.libraryOf library)
      store.say
        ( Good
            ( "Published. Share link: "
                <> maybe "" (\t -> base <> "/s/" <> t.tokenValue) (head snapshot.snapshotTokens)
            )
        )

    -- The Profile's sections in the order the override gives them.
    ordered :: Profile -> RenderOverride -> Array Section
    ordered profile override =
      filter (\s -> elem s.sectionId override.overrideOrder) (sortWith (position override) profile.profileSections)
        <> filter (\s -> not (elem s.sectionId override.overrideOrder)) profile.profileSections
      where
      position o s = fromMaybe 0 (indexOf s.sectionId o.overrideOrder)

    indexOf :: Id SectionT -> Array (Id SectionT) -> Maybe Int
    indexOf x xs = _.i <$> find (\p -> p.v == x) (mapWithIndex (\i v -> { i, v }) xs)

    move profile i delta = change \c ->
      let
        ids = _.sectionId <$> ordered profile c.override
      in
        fromMaybe c do
          x <- index ids i
          without <- deleteAt i ids
          moved <- insertAt (i + delta) x without
          pure c { override = c.override { overrideOrder = moved } }

    toggle sectionId enabled = change \c ->
      c
        { override = c.override
            { overrideDisabled =
                if enabled then filter (_ /= sectionId) c.override.overrideDisabled
                else filter (_ /= sectionId) c.override.overrideDisabled <> [ sectionId ]
            }
        }

    controls :: LibraryView -> Choice -> Nut
    controls library c =
      D.div [ DA.klass_ "composer-controls" ]
        [ selectField "Profile"
            ([ { value: "", label: "choose a profile" } ] <> (sortWith _.profileName library.viewProfiles <#> \p -> { value: unId p.profileId, label: p.profileName }))
            (maybe "" unId c.profile)
            ( \chosen -> change
                (_ { profile = _.profileId <$> find (\p -> unId p.profileId == chosen) library.viewProfiles, override = emptyOverride })
            )
        , selectField "Target"
            ([ { value: "", label: "choose a target" } ] <> (sortWith _.targetName library.viewTargets <#> \t -> { value: unId t.targetId, label: t.targetName }))
            (maybe "" unId c.target)
            (\chosen -> change (_ { target = _.targetId <$> find (\t -> unId t.targetId == chosen) library.viewTargets }))
        , case c.profile >>= \p -> find (\x -> x.profileId == p) library.viewProfiles of
            Nothing -> D.div_ []
            Just profile ->
              D.div_
                [ D.h3_ [ text_ "Sections in this draft" ]
                , Shell.muted "Reorder or switch off sections here without changing the profile."
                , D.ol_
                    ( mapWithIndex
                        ( \i s ->
                            D.li_
                              [ checkField s.sectionHeading (not (elem s.sectionId c.override.overrideDisabled)) (toggle s.sectionId)
                              , smallButton "Up" (when (i > 0) (move profile i (-1)))
                              , smallButton "Down" (move profile i 1)
                              ]
                        )
                        (ordered profile c.override)
                    )
                , smallButton "Reset to the profile" (change (_ { override = emptyOverride }))
                ]
        , marks library c
        ]

    -- Every pin and exclusion of the chosen pair, so an excluded item, which
    -- is not in the preview, can be brought back.
    marks library c = fromMaybe (D.div_ []) do
      p <- c.profile
      t <- c.target
      let
        draft = { draftProfile: p, draftTarget: t, draftOverride: c.override }
        mine = fromMaybe [] (_.selectionMarks <$> find (\s -> s.selectionProfile == p && s.selectionTarget == t) library.viewSelections)
      pure $
        if null mine then D.div_ []
        else
          D.div_
            [ D.h3_ [ text_ "Pins and exclusions" ]
            , D.ul_
                ( mine <#> \m ->
                    D.li_
                      [ text_
                          ( ( case m.markState of
                                Pinned -> "Pinned: "
                                Excluded -> "Excluded: "
                            ) <> itemName library m.markItem <> " "
                          )
                      , smallButton "Clear" (setMark draft m.markItem Nothing)
                      ]
                )
            ]

    itemName :: LibraryView -> ItemRef -> String
    itemName library = case _ of
      EntryRef i -> maybe "a deleted entry" _.entryTitle (find (\e -> e.entryId == i) library.viewEntries)
      BulletRef i -> fromMaybe "a deleted bullet" do
        b <- find (\x -> x.bulletId == i) library.viewBullets
        v <- head b.bulletText
        pure ("bullet \"" <> v.variantText <> "\"")
      ParagraphRef i -> maybe "a deleted paragraph" _.paragraphLabel (find (\x -> x.paragraphId == i) library.viewParagraphs)

    warningText :: LibraryView -> ResolveWarning -> String
    warningText library = case _ of
      PinsExceedEntryLimit w ->
        show w.warnPinned <> " items are pinned in a section limited to " <> show w.warnLimit <> ". All pinned items are shown and nothing else."
      PinsExceedBulletLimit w ->
        show w.warnPinned <> " bullets are pinned under " <> itemName library (EntryRef w.warnEntry) <> ", which is limited to " <> show w.warnLimit <> "."
      IneffectivePin w ->
        "The pin on " <> itemName library w.warnItem <> " has no effect: no enabled section admits it."
      RepeatedEntry w ->
        itemName library (EntryRef w.warnEntry) <> " appears in " <> show (length w.warnSections) <> " sections."

    lintText :: LibraryView -> LintWarning -> String
    lintText library w = itemName library w.lintItem <> ": " <> w.lintMessage

  pure $ Shell.page "Compose"
    [ -- Each new composer value mounts a new element, and mounting it sends
      -- the draft. This is the one place the composer Poll causes an effect.
      composer <#~> \state -> D.span [ Self.self_ \_ -> request state.draft ] []
    , D.div [ DA.klass_ "composer" ]
        [ (Tuple <$> loaded store <*> choice.poll) <#~> \(Tuple library c) -> controls library c
        , D.div [ DA.klass_ "composer-preview" ]
            [ (Tuple <$> resolved.poll <*> loaded store) <#~> \(Tuple state library) -> case state of
                NotAsked -> Shell.muted "Choose a profile and a target."
                Loading -> Shell.muted "Resolving."
                Failure reason -> D.div [ DA.klass_ "notice bad" ] [ text_ reason ]
                Success document ->
                  let
                    draft =
                      { draftProfile: document.rdProfile
                      , draftTarget: document.rdTarget
                      , draftOverride: emptyOverride
                      }
                  in
                    D.div_
                      [ Shell.row
                          [ button "Publish snapshot" (choice.read >>= \c -> publish draft { draftOverride = c.override })
                          , Shell.muted ("Resolved at log position " <> show document.rdPosition)
                          ]
                      , if null document.rdWarnings then D.div_ []
                        else D.ul [ DA.klass_ "warnings" ] (document.rdWarnings <#> \w -> D.li_ [ text_ (warningText library w) ])
                      , if null document.rdLint then D.div_ []
                        else
                          D.details_
                            [ D.summary_ [ text_ (show (length document.rdLint) <> " lint warnings. They never block publishing.") ]
                            , D.ul [ DA.klass_ "lint" ] (document.rdLint <#> \w -> D.li_ [ text_ (lintText library w) ])
                            ]
                      , preview library.viewTemplates (Just { set: setMark draft }) document
                      ]
            ]
        ]
    ]

