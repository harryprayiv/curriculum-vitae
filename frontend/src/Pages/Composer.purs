module Pages.Composer (page) where

import Prelude

import API.Editor as Api
import API.Request as Request
import Data.Array (deleteAt, elem, filter, find, head, index, insertAt, length, mapWithIndex, null, sortWith)
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (trim)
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
import Effect.Now (nowDate)
import Effect.Ref as Ref
import Effect.Timer (clearTimeout, setTimeout)
import FRP.Poll (Poll)
import Store (Choice, Notice(..), Store, ask, loaded)
import Types.Api (LibraryView)
import Types.Compose (Draft, LintWarning, Mark(..), Profile, Recipient, RenderOverride, ResolveWarning(..), ResolvedDocument, Section, emptyOverride)
import Types.Core (DocumentKind(..), Id, ItemRef(..), ProfileT, SectionT, TargetT, unId)
import Types.Events (Command(..))
import Types.Place (Place, PlaceSearchKind)
import Types.Publish (Application, ApplicationStatus(..), Snapshot)
import Types.RemoteData (RemoteData(..))
import UI.DatePick (dayPicker)
import UI.Downloads (downloads)
import UI.Field (button, checkField, selectField, smallButton, textField)
import UI.PlaceField (newPlaceSearch, placeField, tidyPlace)
import UI.Preview (preview)
import UI.Shell as Shell
import Utils.Format (dayText, parseDay)
import Utils.Hot (newHot)

-- The recipient as typed. Every box is text, so a half-typed date is not an
-- error until it is read.
type RecipientForm =
  { company :: String
  , role :: String
  , contact :: String
  , date :: String
  , address :: Maybe Place
  }

-- No recipient when company, role and contact are all blank. A recipient
-- needs a real date.
toRecipient :: RecipientForm -> Either String (Maybe Recipient)
toRecipient form
  | trim form.company == "" && trim form.role == "" && trim form.contact == "" = Right Nothing
  | otherwise = case parseDay form.date of
      Nothing -> Left "Choose the letter date."
      Just date ->
        Right
          ( Just
              { recipientCompany: trim form.company
              , recipientRole: trim form.role
              , recipientContact: Shell.optional form.contact
              , recipientDate: dayText date
              , recipientAddress: tidyPlace form.address
              }
          )

-- The composer.
--
-- Its state is one Poll, composer, derived from the choice of Profile and
-- Target, the render override, the recipient, and the library's log
-- position. Whenever that Poll gives a new value the draft is sent to the
-- backend, after a short pause so a burst of changes makes one request, and
-- the answer is shown. The frontend does not resolve anything and does not
-- fill placeholders: pins and exclusions are sent as commands, the library
-- is read again, the position changes, and the composer asks for a new
-- resolution.
page :: Store -> Effect Nut
page store = do
  today <- dayText <$> nowDate
  let choice = store.choice
  -- The recipient boxes. shown is what the boxes display and is pushed only
  -- when something other than typing changes them (filling from an
  -- application, clearing), so typing never rebuilds the box being typed
  -- in. live is pushed on every change and drives the composer.
  let blank = { company: "", role: "", contact: "", date: today, address: Nothing }
  places <- newPlaceSearch
  -- The snapshot published last from this page, for its links.
  published <- newHot (Nothing :: Maybe Snapshot)
  shown <- newHot blank
  live <- newHot blank
  applications <- newHot ([] :: Array Application)
  resolved <- newHot (NotAsked :: RemoteData ResolvedDocument)
  -- How many pages the draft makes as a PDF. Nothing while it is being
  -- counted or when the count failed.
  pageCount <- newHot (Nothing :: Maybe Int)
  timer <- Ref.new Nothing
  -- Counts requests, so an answer that arrives after a newer request was
  -- sent is dropped.
  latest <- Ref.new 0
  let
    draftOf :: Choice -> RecipientForm -> Maybe Draft
    draftOf c form = ado
      draftProfile <- c.profile
      draftTarget <- c.target
      in
        { draftProfile
        , draftTarget
        , draftOverride: c.override
        , draftRecipient: either (const Nothing) identity (toRecipient form)
        }

    composer :: Poll { draft :: Maybe Draft, position :: Int }
    composer = ado
      c <- choice.poll
      form <- live.poll
      library <- loaded store
      in { position: library.viewPosition, draft: draftOf c form }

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
            -- The page count needs the draft typeset, which takes longer
            -- than resolving it, so it is asked for after the preview has
            -- its answer and is shown when it arrives.
            liftEffect (pageCount.push Nothing)
            counted <- Api.pages draft
            liftEffect do
              current <- Ref.read latest
              when (current == ticket) $ pageCount.push case counted of
                Left _ -> Nothing
                Right answer -> Just answer.pageCount
        Ref.write (Just id) timer

    change f = choice.read >>= (choice.push <<< f)

    -- Typing: store the new text quietly and tell the composer.
    typed f = do
      form <- f <$> shown.read
      shown.poke form
      live.push form

    -- Filling or clearing: redraw the boxes and tell the composer.
    replaced form = do
      shown.push form
      live.push form

    fillFrom :: Application -> Effect Unit
    fillFrom a = do
      form <- shown.read
      replaced form { company = a.applicationCompany, role = a.applicationRole }

    setMark :: Id ProfileT -> Id TargetT -> ItemRef -> Maybe Mark -> Effect Unit
    setMark profile target item mark =
      store.send
        [ MarkSet { eventProfile: profile, eventTarget: target, eventItem: item, eventMark: mark } ]
        (pure unit)

    publish = do
      c <- choice.read
      form <- live.read
      case toRecipient form, draftOf c form of
        Left reason, _ -> store.say (Bad reason)
        _, Nothing -> store.say (Bad "Choose a profile and a target first.")
        Right _, Just draft -> ask store (Api.publish draft) \snapshot -> do
          published.push (Just snapshot)
          store.say (Good "Published. The links are above the preview.")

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
      D.div_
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
              let
                sections = ordered profile c.override
              in
                D.div_
                  [ D.h3_ [ text_ "Sections in this draft" ]
                  , Shell.muted "Reorder or switch off sections here without changing the profile."
                  , D.ol_
                      ( mapWithIndex
                          ( \i s ->
                              D.li_
                                [ checkField s.sectionHeading (not (elem s.sectionId c.override.overrideDisabled)) (toggle s.sectionId)
                                , smallButton "Up" (when (i > 0) (move profile i (-1)))
                                , smallButton "Down" (when (i < length sections - 1) (move profile i 1))
                                ]
                          )
                          sections
                      )
                  , smallButton "Reset to the profile" (change (_ { override = emptyOverride }))
                  , D.p_ [ D.a [ DA.href_ "#/why" ] [ text_ "Something missing? Ask why." ] ]
                  ]
        , marks library c
        ]

    -- The recipient boxes. Built again only when shown is pushed.
    recipientControls :: PlaceSearchKind -> Array Application -> RecipientForm -> Nut
    recipientControls searchable drafted form =
      D.div_
        [ D.h3_ [ text_ "Addressed to" ]
        , Shell.muted "Item texts can use {company}, {role} and {contact}. A cover letter also prints the date and the recipient."
        , if null drafted then D.div_ []
          else
            selectField "Fill from a drafted application"
              ( [ { value: "", label: "choose an application" } ]
                  <> (drafted <#> \a -> { value: unId a.applicationId, label: a.applicationRole <> " at " <> a.applicationCompany })
              )
              ""
              (\chosen -> maybe (pure unit) fillFrom (find (\a -> unId a.applicationId == chosen) drafted))
        , textField "Company" form.company (\t -> typed (_ { company = t }))
        , textField "Role" form.role (\t -> typed (_ { role = t }))
        , textField "Contact (optional)" form.contact (\t -> typed (_ { contact = t }))
        , dayPicker "Letter date" today form.date (\t -> typed (_ { date = t }))
        , placeField searchable "Recipient's address (a cover letter prints it)" places
            { value: form.address
            , quiet: \f -> typed (\x -> x { address = f x.address })
            , loud: \f -> shown.read >>= \x -> replaced x { address = f x.address }
            }
        , smallButton "Clear recipient" (replaced blank)
        ]

    recipientStatus :: RecipientForm -> Nut
    recipientStatus form = case toRecipient form of
      Left reason -> D.div [ DA.klass_ "notice bad" ] [ text_ reason ]
      Right Nothing -> Shell.muted "No recipient. Placeholders stay unfilled and publishing is refused while any text uses one."
      Right (Just _) -> D.div_ []

    -- Every pin and exclusion of the chosen pair, so an excluded item, which
    -- is not in the preview, can be brought back.
    marks library c = fromMaybe (D.div_ []) do
      p <- c.profile
      t <- c.target
      let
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
                      , smallButton "Clear" (setMark p t m.markItem Nothing)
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
      PinsExceedRollLimit w ->
        show w.warnPinned <> " entries are pinned in the list under " <> itemName library (EntryRef w.warnEntry) <> ", which is limited to " <> show w.warnLimit <> ". All pinned entries are listed and nothing else."
      UnfilledPlaceholder w ->
        itemName library w.warnItem <> " uses {" <> w.warnPlaceholder <> "}, which has no value. Publishing is refused until it is filled."
      UnknownPlaceholder w ->
        itemName library w.warnItem <> " uses {" <> w.warnPlaceholder <> "}, which is not a placeholder. Use {company}, {role} or {contact}. Publishing is refused until it is fixed."

    lintText :: LibraryView -> LintWarning -> String
    lintText library w = itemName library w.lintItem <> ": " <> w.lintMessage

  ask store Api.applications applications.push
  pure $ Shell.page "Compose"
    [ -- Each new composer value mounts a new element, and mounting it sends
      -- the draft. This is the one place the composer Poll causes an effect.
      composer <#~> \state -> D.span [ Self.self_ \_ -> request state.draft ] []
    , D.div [ DA.klass_ "composer" ]
        [ D.div [ DA.klass_ "composer-controls" ]
            [ (Tuple <$> loaded store <*> choice.poll) <#~> \(Tuple library c) -> controls library c
            , (Tuple <$> (Tuple <$> applications.poll <*> shown.poll) <*> loaded store) <#~> \(Tuple (Tuple all form) library) ->
                recipientControls library.viewPlaceSearch (filter (\a -> a.applicationStatus == Drafted) all) form
            , live.poll <#~> recipientStatus
            ]
        , D.div [ DA.klass_ "composer-preview" ]
            [ (Tuple <$> resolved.poll <*> loaded store) <#~> \(Tuple state library) -> case state of
                NotAsked -> Shell.muted "Choose a profile and a target."
                Loading -> Shell.muted "Resolving."
                Failure reason -> D.div [ DA.klass_ "notice bad" ] [ text_ reason ]
                Success document ->
                  D.div_
                    [ Shell.row
                        [ button "Publish snapshot" publish
                        , Shell.muted ("Resolved at log position " <> show document.rdPosition)
                        ]
                    , published.poll <#~> case _ of
                        Nothing -> mempty
                        Just snapshot ->
                          Shell.card
                            [ D.h3_ [ text_ "Published" ]
                            , case head snapshot.snapshotTokens of
                                Nothing -> mempty
                                Just token ->
                                  let
                                    link = library.viewShareBase <> "/s/" <> token.tokenValue
                                  in
                                    Shell.row [ Shell.muted "Share link:", D.a [ DA.href_ link, DA.target_ "_blank" ] [ text_ link ] ]
                            , downloads snapshot.snapshotId
                            , Shell.muted "This is the snapshot as published. Later changes to the library do not change it."
                            ]
                    , pageCount.poll <#~> case _ of
                        Nothing -> mempty
                        Just 1 -> Shell.muted "One page as a PDF."
                        Just n ->
                          if document.rdKind == Resume then
                            D.div [ DA.klass_ "notice warn" ]
                              [ text_ ("This resume runs to " <> show n <> " pages as a PDF. Lower a section's limit, or turn on the count of left-out entries, to bring it back to one.") ]
                          else Shell.muted (show n <> " pages as a PDF.")
                    , if null document.rdWarnings then D.div_ []
                      else D.ul [ DA.klass_ "warnings" ] (document.rdWarnings <#> \w -> D.li_ [ text_ (warningText library w) ])
                    , if null document.rdLint then D.div_ []
                      else
                        D.details_
                          [ D.summary_ [ text_ (show (length document.rdLint) <> " lint warnings. They never block publishing.") ]
                          , D.ul [ DA.klass_ "lint" ] (document.rdLint <#> \w -> D.li_ [ text_ (lintText library w) ])
                          ]
                    , preview library.viewTemplates (Just { set: setMark document.rdProfile document.rdTarget }) document
                    ]
            ]
        ]
    ]

