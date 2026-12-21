module Pages.WorkLog (page) where

import Prelude

import API.Editor as Api
import Data.Array (elem, filter, find, length, mapMaybe, null, sortWith)
import Data.Array as Array
import Data.Date (adjust)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), joinWith, split, take, trim)
import Data.Time.Duration (Days(..))
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Deku.Hooks ((<#~>))
import Effect (Effect)
import Effect.Now (nowDate)
import Store (Notice(..), Store, ask)
import Types.Api (LibraryView)
import Types.Core (DateRange(..), EntryT, Id(..), RangeEnd(..), WorkDayT, YearMonth, entryKindName, unId)
import Types.Core (EntryKind(..)) as Kind
import Types.Events (Command(..))
import Types.Work (Attribution(..), SuggestReason(..), WorkDay, WorkGroup, WorkLogView)
import UI.DatePick (dayPicker)
import UI.Field (button, checkField, dangerButton, selectField, smallButton, textField)
import UI.Shell as Shell
import Utils.FileText (readChosenFile)
import Utils.Format (dayText, formatDates, parseDay)
import Utils.Hot (newHot)
import Utils.UUID (newId)

-- The date range tool: every unassigned day from one date to another,
-- optionally only those with no production named, counts toward one entry.
type RangeForm = { from :: String, to :: String, entry :: String, unnamedOnly :: Boolean }

-- A day logged by hand. Times are HH:MM; a wrap earlier than the call is
-- on the next day.
type DayForm =
  { date :: String
  , call :: String
  , wrap :: String
  , production :: String
  , location :: String
  , note :: String
  , entry :: String
  }

blankDay :: DayForm
blankDay = { date: "", call: "", wrap: "", production: "", location: "", note: "", entry: "" }

-- The work log. Days come from the work calendar or are logged here. Each
-- day counts toward one entry, is marked as not work, or waits to be
-- assigned. Nothing here changes an entry except "Create credit".
page :: Store -> Effect Nut
page store = do
  today <- dayText <$> nowDate
  state <- newHot ({ log: Nothing, library: Nothing } :: { log :: Maybe WorkLogView, library :: Maybe LibraryView })
  open <- newHot ([] :: Array String)
  hideDone <- newHot true
  range <- newHot ({ from: "", to: "", entry: "", unnamedOnly: true } :: RangeForm)
  manual <- newHot blankDay
  let
    -- The forms are drawn again with the list, empty, so what they hold is
    -- emptied too.
    reload = ask store Api.workLog \log -> ask store Api.library \library -> do
      range.poke { from: "", to: "", entry: "", unnamedOnly: true }
      manual.poke blankDay
      state.push { log: Just log, library: Just library }

    send commands = store.send commands reload

    attribute :: Array (Id WorkDayT) -> Attribution -> Effect Unit
    attribute days a =
      if null days then store.say (Bad "There are no days to change.")
      else send [ WorkDaysAttributed { eventDays: days, eventAttribution: a } ]

    upload event = readChosenFile event case _ of
      Left reason -> store.say (Bad reason)
      Right text -> do
        store.say (Good "Reading the calendar.")
        ask store (Api.importCalendar { calendarText: text }) report

    sync = do
      store.say (Good "Fetching the calendar.")
      ask store Api.syncCalendar report

    report r = do
      store.say
        ( Good
            ( "Read " <> show r.resultEvents <> " events, " <> show r.resultWorkDays <> " of them work days: "
                <> show r.resultAdded
                <> " new, "
                <> show r.resultUpdated
                <> " updated, "
                <> show r.resultUnchanged
                <> " unchanged."
            )
        )
      store.refresh
      reload

    assignRange = do
      f <- range.read
      current <- state.read
      case current.log, parseDay f.from, parseDay f.to, entryOf f.entry of
        Just log, Just _, Just _, Just e ->
          attribute
            ( _.workDayId <$> filter
                ( \d -> d.workAttribution == Unassigned
                    && d.workDate >= trim f.from
                    && d.workDate <= trim f.to
                    && (not f.unnamedOnly || d.workProduction == Nothing)
                )
                log.logDays
            )
            (CountsToward e)
        _, _, _, _ -> store.say (Bad "Choose both dates and an entry.")

    saveManual = do
      f <- manual.read
      dayId <- newId
      case dayOf dayId f of
        Left reason -> store.say (Bad reason)
        Right day -> send [ WorkDaySaved day ]

    -- A new credit named after the group, dated from the month of its first
    -- unassigned day to the month of its last, and those days counted
    -- toward it. The title is the production as logged; rename it after.
    createCredit :: LibraryView -> WorkGroup -> Array WorkDay -> Effect Unit
    createCredit library group days = do
      entryId <- newId
      case find _.registerIsDefault library.viewRegisters, Array.head days, Array.last days of
        Just general, Just first, Just final ->
          send
            [ EntrySaved
                { entryId
                , entryKind: Kind.Credit
                , entryTitle: group.groupLabel
                , entryOrganisation: Nothing
                , entryLocation: Nothing
                , entryPlace: Nothing
                , entryUrl: Nothing
                , entryDates: Dated (monthOf first.workDate) (Until (monthOf final.workDate))
                , entryPriority: Nothing
                , entryTags: []
                , entryDescription: [ { variantRegister: general.registerId, variantText: "" } ]
                , entryBullets: []
                }
            , WorkDaysAttributed { eventDays: _.workDayId <$> days, eventAttribution: CountsToward entryId }
            ]
        _, _, _ -> store.say (Bad "There are no unassigned days in this group.")

    toggle key = open.read >>= \keys ->
      open.push (if elem key keys then filter (_ /= key) keys else Array.snoc keys key)

    entryOptions :: LibraryView -> Array { value :: String, label :: String }
    entryOptions library =
      sortWith _.label
        ( library.viewEntries <#> \e ->
            { value: unId e.entryId
            , label: e.entryTitle <> " (" <> entryKindName e.entryKind <> dates e <> ")"
            }
        )
      where
      dates e = case formatDates e.entryDates of
        "" -> ""
        d -> ", " <> d

    entryOf :: String -> Maybe (Id EntryT)
    entryOf value = case current of
      "" -> Nothing
      _ -> Just (idOf current)
      where
      current = trim value

    titleOf :: LibraryView -> Id EntryT -> String
    titleOf library e = maybe "a deleted entry" _.entryTitle (find (\x -> x.entryId == e) library.viewEntries)

    groupCard :: LibraryView -> WorkLogView -> Array String -> WorkGroup -> Nut
    groupCard library log expanded group =
      let
        days = mapMaybe (\i -> find (\d -> d.workDayId == i) log.logDays) group.groupDays
        unassigned = filter (\d -> d.workAttribution == Unassigned) days
        notWork = filter (\d -> d.workAttribution == NotWork) days
        counted = Array.nub (mapMaybe (\d -> case d.workAttribution of
            CountsToward e -> Just e
            _ -> Nothing) days)
        countFor e = length (filter (\d -> d.workAttribution == CountsToward e) days)
        isOpen = elem group.groupKey expanded
      in
        Shell.card
          ( [ D.h3_ [ text_ (group.groupLabel <> ", " <> plural (length days) "day") ]
            , Shell.muted (group.groupFirst <> " to " <> group.groupLast)
            , D.p_
                [ text_
                    ( joinWith "; "
                        ( (if null unassigned then [] else [ show (length unassigned) <> " unassigned" ])
                            <> (counted <#> \e -> show (countFor e) <> " count toward " <> titleOf library e)
                            <> (if null notWork then [] else [ show (length notWork) <> " not work" ])
                        )
                    )
                ]
            ]
              <>
                ( if null unassigned then []
                  else
                    [ Shell.row
                        ( group.groupSuggestions <#> \s ->
                            smallButton
                              ("Count toward " <> titleOf library s.suggestEntry <> " (" <> reasonText s.suggestReason <> ")")
                              (attribute (_.workDayId <$> unassigned) (CountsToward s.suggestEntry))
                        )
                    , Shell.row
                        [ selectField "Count the unassigned days toward"
                            ([ { value: "", label: "choose an entry" } ] <> entryOptions library)
                            ""
                            (\v -> for_ (entryOf v) \e -> attribute (_.workDayId <$> unassigned) (CountsToward e))
                        , smallButton "Not work" (attribute (_.workDayId <$> unassigned) NotWork)
                        , if group.groupKey == "" then text_ ""
                          else smallButton "Create credit from these days" (createCredit library group unassigned)
                        ]
                    ]
                )
              <>
                [ smallButton (if isOpen then "Hide days" else "Show days") (toggle group.groupKey)
                , if not isOpen then text_ ""
                  else
                    D.table [ DA.klass_ "list workdays" ]
                      [ D.tbody_ (days <#> dayRow library) ]
                ]
          )

    dayRow :: LibraryView -> WorkDay -> Nut
    dayRow library d =
      D.tr_
        [ D.td_ [ text_ d.workDate ]
        , D.td_ [ text_ (hours d) ]
        , D.td_ [ text_ d.workTitle ]
        , D.td_ [ text_ (fromMaybe "" d.workLocation) ]
        , D.td_
            [ selectField ""
                ( [ { value: "", label: "unassigned" }, { value: "not-work", label: "not work" } ]
                    <> entryOptions library
                )
                ( case d.workAttribution of
                    Unassigned -> ""
                    NotWork -> "not-work"
                    CountsToward e -> unId e
                )
                ( \v -> attribute [ d.workDayId ] case v of
                    "" -> Unassigned
                    "not-work" -> NotWork
                    other -> CountsToward (idOf other)
                )
            ]
        , D.td_
            [ if d.workCalendarUid == Nothing then dangerButton "Delete" (send [ WorkDayDeleted d.workDayId ])
              else text_ ""
            ]
        ]

  reload
  pure $ Shell.page "Work log"
    [ Shell.card
        [ Shell.heading "Calendar"
        , Shell.muted "Events whose title ends in \"Call Time\", or whose notes have a \"Project nickname:\" line, are work days. Importing again updates those days and keeps your assignments and notes."
        , Shell.row
            [ D.label [ DA.klass_ "field" ]
                [ D.span [ DA.klass_ "field-label" ] [ text_ "Import an .ics file" ]
                , D.input [ DA.xtype_ "file", DA.accept_ ".ics,text/calendar", DL.change_ upload ] []
                ]
            , state.poll <#~> \s ->
                if maybe false _.logCalendarConfigured s.log then button "Sync from the calendar link" sync
                else Shell.muted "Calendar sync is off: no calendar link is configured."
            ]
        ]
    , state.poll <#~> \s -> case s.library of
        Nothing -> Shell.muted "Loading."
        Just library ->
          D.div_
            [ Shell.card
                [ Shell.heading "Assign a date range"
                , Shell.muted "For days whose log names no production: every unassigned day between the two dates counts toward the entry you choose."
                , Shell.row
                    [ dayPicker "From" today "" (\t -> range.read >>= \f -> range.poke f { from = t })
                    , dayPicker "To" today "" (\t -> range.read >>= \f -> range.poke f { to = t })
                    , selectField "Entry"
                        ([ { value: "", label: "choose an entry" } ] <> entryOptions library)
                        ""
                        (\v -> range.read >>= \f -> range.poke f { entry = v })
                    , checkField "Only days with no production" true (\b -> range.read >>= \f -> range.poke f { unnamedOnly = b })
                    , button "Assign" assignRange
                    ]
                ]
            , Shell.card
                [ Shell.heading "Log a day by hand"
                , Shell.row
                    [ dayPicker "Date" today "" (\t -> manual.read >>= \f -> manual.poke f { date = t })
                    , textField "Call (HH:MM)" "" (\t -> manual.read >>= \f -> manual.poke f { call = t })
                    , textField "Wrap (HH:MM)" "" (\t -> manual.read >>= \f -> manual.poke f { wrap = t })
                    , textField "Production" "" (\t -> manual.read >>= \f -> manual.poke f { production = t })
                    ]
                , Shell.row
                    [ textField "Location" "" (\t -> manual.read >>= \f -> manual.poke f { location = t })
                    , textField "Note" "" (\t -> manual.read >>= \f -> manual.poke f { note = t })
                    , selectField "Counts toward"
                        ([ { value: "", label: "unassigned" } ] <> entryOptions library)
                        ""
                        (\v -> manual.read >>= \f -> manual.poke f { entry = v })
                    , button "Save day" saveManual
                    ]
                ]
            ]
    , Shell.row [ hideDone.poll <#~> \h -> checkField "Hide groups with nothing left to assign" h hideDone.push ]
    , ((\s keys h -> { s, keys, h }) <$> state.poll <*> open.poll <*> hideDone.poll) <#~> \v ->
        case v.s.log, v.s.library of
          Just log, Just library ->
            let
              shown = filter (\g -> not v.h || hasUnassigned log g) log.logGroups
            in
              if null log.logDays then Shell.muted "No work days yet. Import your calendar or log a day by hand."
              else if null shown then Shell.muted "Every day is assigned."
              else D.div_ (shown <#> groupCard library log v.keys)
          _, _ -> Shell.muted "Loading."
    ]
  where
  hasUnassigned log g =
    Array.any (\i -> maybe false (\d -> d.workAttribution == Unassigned) (find (\d -> d.workDayId == i) log.logDays)) g.groupDays

plural :: Int -> String -> String
plural n word = show n <> " " <> word <> (if n == 1 then "" else "s")

reasonText :: SuggestReason -> String
reasonText = case _ of
  SameProduction -> "other days of this production count toward it"
  TitleMatches -> "the title matches"
  InitialsMatch -> "the initials match"

-- "07:00 to 19:00", with the wrap's date when it is the next day.
hours :: WorkDay -> String
hours d = case d.workCall, d.workWrap of
  Just call, Just wrap ->
    let
      wrapDate = take 10 wrap
      wrapTime = take 5 (fromMaybe "" (Array.index (split (Pattern "T") wrap) 1))
    in
      take 5 call <> " to " <> wrapTime <> (if wrapDate /= d.workDate then " next day" else "")
  Just call, Nothing -> "call " <> take 5 call
  _, _ -> ""

-- The month of a YYYY-MM-DD date.
monthOf :: String -> YearMonth
monthOf date = case split (Pattern "-") date of
  [ y, m, _ ] -> { ymYear: fromMaybe 0 (Int.fromString y), ymMonth: Int.fromString m }
  _ -> { ymYear: 0, ymMonth: Nothing }

idOf :: forall a. String -> Id a
idOf = Id

-- A day from the hand-logging form, or why it cannot be one.
dayOf :: Id WorkDayT -> DayForm -> Either String WorkDay
dayOf dayId f = do
  date <- maybe (Left "The date needs to be YYYY-MM-DD.") Right (parseDay f.date)
  call <- optionalTime "call" f.call
  wrap <- optionalTime "wrap" f.wrap
  wrapAt <- case call, wrap of
    Nothing, Just _ -> Left "A wrap time needs a call time."
    Just c, Just w ->
      if w > c then Right (Just (dayText date <> "T" <> w))
      else maybe (Left "The date could not be moved to the next day.") (\next -> Right (Just (dayText next <> "T" <> w))) (adjust (Days 1.0) date)
    _, _ -> Right Nothing
  let production = Shell.optional f.production
  pure
    { workDayId: dayId
    , workDate: dayText date
    , workCall: call
    , workWrap: wrapAt
    , workProduction: production
    , workLocation: Shell.optional f.location
    , workTitle: fromMaybe "Work day" production
    , workNote: trim f.note
    , workCalendarUid: Nothing
    , workAttribution: case trim f.entry of
        "" -> Unassigned
        e -> CountsToward (idOf e)
    }
  where
  optionalTime name text = case trim text of
    "" -> Right Nothing
    t -> case split (Pattern ":") t of
      [ h, m ] | Just hh <- Int.fromString h, Just mm <- Int.fromString m, hh >= 0, hh < 24, mm >= 0, mm < 60 ->
        Right (Just (pad hh <> ":" <> pad mm <> ":00"))
      _ -> Left ("The " <> name <> " time needs to be HH:MM.")
  pad n = (if n < 10 then "0" else "") <> show n
