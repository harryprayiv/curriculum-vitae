module Pages.Why (page) where

import Prelude

import API.Editor as Api
import Data.Array (filter, find, head, length, null, sortWith, take)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), contains, joinWith, toLower, trim)
import Data.Tuple (Tuple(..))
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Deku.DOM.Self as Self
import Deku.Hooks ((<#~>))
import Effect (Effect)
import FRP.Poll (Poll)
import Store (Choice, Store, ask, loaded)
import Types.Api (LibraryView)
import Types.Compose (Draft, emptyOverride)
import Types.Core (ItemRef(..), entryKindName, tagLabel, unId)
import Types.Why (ItemWhy, ListRef, ListSummary, ListWhy, Named, Stage, Step, StepResult(..), Subject(..), Trace)
import UI.Field (selectField, smallButton, textField)
import UI.Shell as Shell
import UI.WhyChart (chart, funnelChart, gateChart)
import Utils.Hot (newHot)

-- Why an item is or is not in a document.
--
-- The page asks the backend three things about the document chosen in the
-- composer: which lists it has, what happened to one item in every list,
-- and what one list did with every item. The backend answers in finished
-- sentences. This page draws the answers and lets a click on any item or
-- list ask the next question. It never works out a reason itself.
type Picked = { item :: Maybe Subject, list :: Maybe ListRef }

type Found = { ref :: Subject, words :: String }

page :: Store -> Effect Nut
page store = do
  picked <- newHot ({ item: Nothing, list: Nothing } :: Picked)
  search <- newHot ""
  lists <- newHot ([] :: Array ListSummary)
  itemWhy <- newHot (Nothing :: Maybe ItemWhy)
  listWhy <- newHot (Nothing :: Maybe ListWhy)
  let
    choice = store.choice

    draftOf :: Choice -> Maybe Draft
    draftOf c = ado
      draftProfile <- c.profile
      draftTarget <- c.target
      in { draftProfile, draftTarget, draftOverride: c.override, draftRecipient: Nothing }

    -- What the three questions depend on: the document, what is picked,
    -- and the library's position, so an edit elsewhere asks again.
    question :: Poll { draft :: Maybe Draft, picked :: Picked, position :: Int }
    question = ado
      c <- choice.poll
      p <- picked.poll
      library <- loaded store
      in { draft: draftOf c, picked: p, position: library.viewPosition }

    request q = case q.draft of
      Nothing -> do
        lists.push []
        itemWhy.push Nothing
        listWhy.push Nothing
      Just draft -> do
        ask store (Api.whyLists draft) lists.push
        case q.picked.item of
          Nothing -> itemWhy.push Nothing
          Just item -> ask store (Api.whyItem { whyItemDraft: draft, whyItemAbout: item }) (itemWhy.push <<< Just)
        case q.picked.list of
          Nothing -> listWhy.push Nothing
          Just list -> ask store (Api.whyList { whyListDraft: draft, whyListAbout: list }) (listWhy.push <<< Just)

    pickItem ref = picked.read >>= \p -> picked.push p { item = Just ref }
    pickList ref = picked.read >>= \p -> picked.push p { list = Just ref }
    change f = choice.read >>= (choice.push <<< f)

    controls :: LibraryView -> Choice -> Nut
    controls library c =
      Shell.row
        [ selectField "Profile"
            ([ { value: "", label: "choose a profile" } ] <> (sortWith _.profileName library.viewProfiles <#> \p -> { value: unId p.profileId, label: p.profileName }))
            (maybe "" unId c.profile)
            (\chosen -> change (_ { profile = _.profileId <$> find (\p -> unId p.profileId == chosen) library.viewProfiles, override = emptyOverride }))
        , selectField "Target"
            ([ { value: "", label: "choose a target" } ] <> (sortWith _.targetName library.viewTargets <#> \t -> { value: unId t.targetId, label: t.targetName }))
            (maybe "" unId c.target)
            (\chosen -> change (_ { target = _.targetId <$> find (\t -> unId t.targetId == chosen) library.viewTargets }))
        ]

    -- Entries, points, paragraphs, tags and people whose words contain
    -- what was typed.
    matches :: LibraryView -> String -> Array Found
    matches library typed =
      let
        wanted = toLower (trim typed)
        has words = contains (Pattern wanted) (toLower words)
        entries = library.viewEntries <#> \e ->
          { ref: SubjectItem (EntryRef e.entryId), words: e.entryTitle <> maybe "" (", " <> _) e.entryOrganisation <> " (" <> toLower (entryKindName e.entryKind) <> ")" }
        paragraphs = library.viewParagraphs <#> \p -> { ref: SubjectItem (ParagraphRef p.paragraphId), words: "Paragraph: " <> p.paragraphLabel }
        points = library.viewBullets <#> \b ->
          { ref: SubjectItem (BulletRef b.bulletId)
          , words: "Point: " <> maybe "" _.variantText (head b.bulletText)
              <> maybe "" (\e -> " (under " <> e.entryTitle <> ")") (find (\e -> e.entryId == b.bulletEntry) library.viewEntries)
          }
        tags = library.viewTags <#> \t -> { ref: SubjectTag t.tagId, words: "Tag: " <> tagLabel t }
        people = library.viewPeople <#> \p -> { ref: SubjectPerson p.personId, words: "Person: " <> p.personName }
      in
        if wanted == "" then [] else filter (has <<< _.words) (entries <> paragraphs <> points <> tags <> people)

    itemButton :: Named -> Nut
    itemButton n =
      D.button [ DA.klass_ "why-link", DA.xtype_ "button", DL.click_ \_ -> pickItem n.namedItem ] [ text_ n.namedTitle ]

    stepRow :: Step -> Nut
    stepRow s =
      D.li
        [ DA.klass_ case s.stepResult of
            StepPassed -> "why-step passed"
            StepFailed -> "why-step failed"
            StepSkipped -> "why-step skipped"
        ]
        ( [ D.span [ DA.klass_ "why-step-title" ] [ text_ s.stepTitle ]
          , D.span [ DA.klass_ "why-step-mark" ]
              [ text_ case s.stepResult of
                  StepPassed -> "yes"
                  StepFailed -> "no"
                  StepSkipped -> "not checked"
              ]
          ]
            <> (if s.stepDetail == "" then [] else [ D.div [ DA.klass_ "why-step-detail" ] [ text_ s.stepDetail ] ])
            <>
              ( if null s.stepRule then []
                else
                  [ D.ul [ DA.klass_ "why-rule" ]
                      ( s.stepRule <#> \line ->
                          D.li
                            [ DA.klass_ (if line.ruleHolds then "holds" else "fails")
                            , DA.style_ ("margin-left:" <> show (line.ruleDepth * 18) <> "px")
                            ]
                            [ text_ ((if line.ruleHolds then "met: " else "not met: ") <> line.ruleText) ]
                      )
                  ]
              )
        )

    traceBlock :: Trace -> Nut
    traceBlock t =
      D.details [ DA.klass_ (if t.traceShown then "why-trace printed" else "why-trace left-out") ]
        [ D.summary_
            [ D.strong_ [ text_ t.traceName ]
            , text_ (if t.traceShown then ". Printed here." else ". " <> t.traceSummary)
            ]
        , D.ol [ DA.klass_ "why-steps" ] (stepRow <$> t.traceSteps)
        , smallButton "Show everything this list did" (pickList t.traceList)
        ]

    itemCard :: Maybe ItemWhy -> Nut
    itemCard = case _ of
      Nothing -> Shell.card [ Shell.heading "One item", Shell.muted "Find an entry, point, paragraph, tag or person on the left, or click one in a list below." ]
      Just why ->
        Shell.card
          [ Shell.heading why.whyTitle
          , D.p [ DA.klass_ (if why.whyShown then "why-verdict printed" else "why-verdict left-out") ]
              [ text_ (if why.whyShown then "This document prints this." else "This document does not print this.") ]
          , D.div_ [ Shell.muted (if null why.whyTags then "It has no tags." else "Tags: " <> joinWith ", " why.whyTags <> ".") ]
          , D.div_
              [ if null why.whyScore then Shell.muted "The target gives none of its tags any weight."
                else Shell.muted ("Worth to this target: " <> joinWith ", " (why.whyScore <#> \p -> p.scoreLabel <> " " <> signed p.scorePoints) <> ".")
              ]
          , if null why.whyEvidence then D.span_ []
            else D.div_
              [ D.h3_ [ text_ (why.whyEvidenceTitle <> " (" <> show (length why.whyEvidence) <> ")") ]
              , D.div [ DA.klass_ "why-items" ] (itemButton <$> why.whyEvidence)
              ]
          , if null why.whyTraces then Shell.muted "No list in this profile can hold this sort of item."
            else D.div_
              [ chart "why-gates" (gateChart pickList (take 18 why.whyTraces))
              , Shell.muted
                  ( "Each row is a place this item could be printed. Read a row from left to right: a filled dot is a check it passed, the large marked dot is the check that stopped it, and a hollow dot was not reached or does not apply. Click a row to see what that whole list did."
                      <> (if length why.whyTraces > 18 then " The picture shows the 18 places that came closest; all " <> show (length why.whyTraces) <> " are listed below." else "")
                  )
              , D.div_ (traceBlock <$> why.whyTraces)
              ]
          ]

    stageBlock :: Stage -> Nut
    stageBlock s =
      D.details [ DA.klass_ "why-stage" ]
        [ D.summary_
            [ D.strong_ [ text_ (show s.stageStoppedCount <> " did not pass the check: ") ]
            , text_ (s.stageTitle <> ". " <> show s.stageReached <> " reached it and " <> show s.stagePassed <> " passed.")
            ]
        , D.div [ DA.klass_ "why-items" ] (itemButton <$> s.stageStopped)
        , if s.stageStoppedCount > length s.stageStopped then Shell.muted ("And " <> show (s.stageStoppedCount - length s.stageStopped) <> " more, not shown.")
          else D.span_ []
        ]

    listCard :: Maybe ListWhy -> Nut
    listCard = case _ of
      Nothing -> Shell.card [ Shell.heading "One list", Shell.muted "Click a list on the left to see what it did with every item." ]
      Just why ->
        Shell.card
          [ Shell.heading why.listWhyName
          , D.ul [ DA.klass_ "why-settings" ] (why.listWhySettings <#> \line -> D.li_ [ text_ line ])
          , chart "why-flow" (funnelChart (const (pure unit)) why)
          , Shell.muted "Everything that could be in this list enters on the left. Each check that stops something sends a ribbon to a box that names the check. What reaches the right is printed. Ribbon widths are compressed so small counts stay visible; the numbers on the boxes are exact."
          , D.h3_ [ text_ ("Printed (" <> show (length why.listWhyPrinted) <> ")") ]
          , D.div [ DA.klass_ "why-items" ] (itemButton <$> why.listWhyPrinted)
          , D.h3_ [ text_ "Stopped, by the check that stopped them" ]
          , D.div_ (stageBlock <$> filter (\s -> s.stageStoppedCount > 0) why.listWhyStages)
          ]

  pure $ Shell.page "Why"
    [ -- Each new question mounts a new element, and mounting it asks the
      -- backend. This is the one place the question Poll causes an effect.
      question <#~> \q -> D.span [ Self.self_ \_ -> request q ] []
    , Shell.card
        [ (Tuple <$> loaded store <*> choice.poll) <#~> \(Tuple library c) -> controls library c
        , Shell.muted "This is the document chosen in the composer, with the sections switched off or reordered there. A recipient makes no difference to what is chosen, so none is used here."
        ]
    , D.div [ DA.klass_ "why-grid" ]
        [ D.div_
            [ Shell.card
                [ Shell.heading "Find an item"
                , textField "Title, words, tag or name" "" search.push
                , (Tuple <$> loaded store <*> search.poll) <#~> \(Tuple library typed) ->
                    let
                      found = matches library typed
                    in
                      D.div [ DA.klass_ "why-items column" ]
                        ( (take 14 found <#> \f -> itemButton { namedItem: f.ref, namedTitle: f.words })
                            <> (if length found > 14 then [ Shell.muted (show (length found - 14) <> " more match. Type more to narrow.") ] else [])
                        )
                ]
            , Shell.card
                [ Shell.heading "Lists in this document"
                , lists.poll <#~> \rows ->
                    if null rows then Shell.muted "Choose a profile and a target."
                    else D.div [ DA.klass_ "why-lists" ]
                      ( rows <#> \l ->
                          D.div [ DA.klass_ "why-list-row" ]
                            [ D.button [ DA.klass_ "why-link", DA.xtype_ "button", DL.click_ \_ -> pickList l.listRef ]
                                [ text_ (l.listName <> " (" <> show l.listPrinted <> ")") ]
                            , Shell.muted (fromMaybe "" l.listNote)
                            ]
                      )
                ]
            ]
        , D.div_
            [ itemWhy.poll <#~> itemCard
            , listWhy.poll <#~> listCard
            ]
        ]
    ]
  where
  signed n = if n > 0 then "+" <> show n else show n
