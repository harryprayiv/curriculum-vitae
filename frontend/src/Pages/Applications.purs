module Pages.Applications (page) where

import Prelude

import API.Editor as Api
import Data.Array (any, filter, find, null)
import Data.Maybe (maybe)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.Hooks ((<#~>))
import Effect (Effect)
import Effect.Now (nowDate)
import Store (Store, ask)
import Types.Core (DocumentKind(..), unId)
import Types.Publish (Application, ApplicationStatus(..), SnapshotSummary, commandLabel, legalCommands, statusName)
import UI.DatePick (dayPicker)
import UI.Field (button, commitField, selectField, smallButton, textField)
import Utils.Format (dayText)
import UI.Shell as Shell
import Utils.Hot (newHot)

-- Job applications. Company, role and date are fixed once the application
-- exists. Snapshots and notes can change while it is Drafted. The status
-- moves only along the backend's state machine, and each move is recorded
-- with its time.
page :: Store -> Effect Nut
page store = do
  applications <- newHot ([] :: Array Application)
  snapshots <- newHot ([] :: Array SnapshotSummary)
  today <- dayText <$> nowDate
  form <- newHot { newCompany: "", newRole: "", newDate: today, newNotes: "" }
  let
    reload = do
      ask store Api.applications applications.push
      ask store Api.snapshots snapshots.push

    edit f = form.read >>= (form.poke <<< f)

    create = do
      draft <- form.read
      ask store
        (Api.createApplication draft { newNotes = Shell.optional draft.newNotes })
        \_ -> reload

    choices kind all =
      [ { value: "", label: "none" } ]
        <> (filter (\s -> s.summaryKind == kind) all <#> \s ->
          { value: unId s.summaryId, label: s.summaryProfileName <> " for " <> s.summaryTargetName <> ", " <> s.summaryPublishedAt })

    pick all chosen = _.summaryId <$> find (\s -> unId s.summaryId == chosen) all

    card all a =
      Shell.card
        ( [ D.h3_ [ text_ (a.applicationRole <> " at " <> a.applicationCompany) ]
          , Shell.row [ D.strong_ [ text_ (statusName a.applicationStatus) ], Shell.muted ("Applied " <> a.applicationDate) ]
          ]
            <>
              ( if a.applicationStatus == Drafted then
                  [ Shell.row
                      [ selectField "Resume snapshot" (choices Resume all) (maybe "" unId a.applicationResume)
                          ( \chosen -> ask store
                              (Api.attach a.applicationId { attachResume: pick all chosen, attachLetter: a.applicationLetter })
                              \_ -> reload
                          )
                      , selectField "Cover letter snapshot" (choices CoverLetter all) (maybe "" unId a.applicationLetter)
                          ( \chosen -> ask store
                              (Api.attach a.applicationId { attachResume: a.applicationResume, attachLetter: pick all chosen })
                              \_ -> reload
                          )
                      ]
                  , notes a
                  ]
                else
                  [ Shell.muted
                      ( if any (\h -> h.changeTo == Sent) a.applicationHistory then
                          "Sent with "
                            <> maybe "no resume" (const "a resume") a.applicationResume
                            <> maybe "" (const " and a cover letter") a.applicationLetter
                            <> "."
                        else "Withdrawn without being sent."
                      )
                  , D.p_ [ text_ (Shell.present a.applicationNotes) ]
                  ]
              )
            <>
              [ Shell.row
                  ( legalCommands a.applicationStatus <#> \command ->
                      smallButton (commandLabel command) (ask store (Api.transition a.applicationId command) \_ -> reload)
                  )
              , if null a.applicationHistory then D.div_ []
                else
                  D.ul_
                    ( a.applicationHistory <#> \h ->
                        D.li_ [ text_ (statusName h.changeFrom <> " to " <> statusName h.changeTo <> " at " <> h.changeAt) ]
                    )
              ]
        )

    notes a = Shell.row
      [ commitField "Notes" (Shell.present a.applicationNotes) \t ->
          ask store (Api.updateNotes a.applicationId { notesText: Shell.optional t }) (const (pure unit))
      ]
  reload
  pure $ Shell.page "Applications"
    [ Shell.card
        [ Shell.heading "New application"
        , Shell.row
            [ textField "Company" "" (\t -> edit (_ { newCompany = t }))
            , textField "Role title" "" (\t -> edit (_ { newRole = t }))
            , dayPicker "Date" today today (\t -> edit (_ { newDate = t }))
            , textField "Notes" "" (\t -> edit (_ { newNotes = t }))
            , button "Create" create
            ]
        ]
    , (Pair <$> applications.poll <*> snapshots.poll) <#~> \(Pair all snaps) ->
        if null all then Shell.muted "No applications yet." else D.div_ (all <#> card snaps)
    ]

data Pair a b = Pair a b

