module UI.ConvertLocations
  ( convertLocations
  ) where

import Prelude

import API.Editor as Api
import Data.Array (catMaybes, index, length, mapWithIndex, null, take)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks ((<#~>))
import Effect (Effect)
import Store (Store, ask)
import Types.Api (LocationSuggestion)
import Types.Events (Command(..))
import Types.RemoteData (RemoteData(..))
import UI.Field (button, selectField, smallButton)
import UI.Shell as Shell
import Utils.Hot (newHot)

-- One location text, and which of its candidate places the user has
-- chosen for it, by position. Nothing leaves the entries as they are.
type Group = { suggestion :: LocationSuggestion, choice :: Maybe Int }

-- A text with exactly one candidate starts chosen. A text with several
-- starts unchosen, so nothing is converted on a guess: the user picks.
startGroup :: LocationSuggestion -> Group
startGroup suggestion =
  { suggestion, choice: if length suggestion.suggestionPlaces == 1 then Just 0 else Nothing }

-- The panel that turns the locations entries carry as free text into
-- places, many entries at a time. The backend groups the entries by their
-- text and looks each text up in the local gazetteer; this shows the
-- groups, lets the user choose a place for each, and sends one PlacesSet
-- command per chosen group. The location texts stay on the entries.
convertLocations :: Store -> Effect Unit -> Effect Nut
convertLocations store close = do
  rows <- newHot (Loading :: RemoteData (Array Group))
  let
    load = ask store Api.locationSuggestions \found -> rows.push (Success (startGroup <$> found))

    -- Choosing in a select changes the state without redrawing the table.
    choose i value = rows.read >>= case _ of
      Success current -> rows.poke (Success (mapWithIndex (\j r -> if j == i then r { choice = Int.fromString value } else r) current))
      _ -> pure unit

    apply = rows.read >>= case _ of
      Success current ->
        let
          commands = catMaybes $ current <#> \r -> do
            place <- r.choice >>= index r.suggestion.suggestionPlaces
            pure (PlacesSet { eventEntries: r.suggestion.suggestionEntries, eventPlace: place })
        in
          if null commands then pure unit else store.send commands load
      _ -> pure unit

    titles s =
      joinWith ", " (take 3 s.suggestionTitles)
        <> (if length s.suggestionTitles > 3 then ", and " <> show (length s.suggestionTitles - 3) <> " more" else "")
  load
  pure $ Shell.card
    [ Shell.heading "Convert location texts to places"
    , Shell.muted "Entries that have a location as text and no place, grouped by that text. Each text was looked up in the gazetteer on this machine. A text with one match is chosen already; a text with several is left for you to choose. The text stays on the entry."
    , rows.poll <#~> case _ of
        NotAsked -> mempty
        Loading -> Shell.muted "Looking up."
        Failure reason -> D.span [ DA.klass_ "bad-text" ] [ text_ reason ]
        Success [] -> Shell.muted "Every entry with a location text has a place."
        Success current ->
          D.div_
            [ D.table [ DA.klass_ "list" ]
                [ D.thead_ [ D.tr_ [ D.th_ [ text_ "Location text" ], D.th_ [ text_ "Entries" ], D.th_ [ text_ "Place" ] ] ]
                , D.tbody_
                    ( current # mapWithIndex \i r ->
                        D.tr_
                          [ D.td_ [ D.strong_ [ text_ r.suggestion.suggestionText ] ]
                          , D.td_
                              [ text_ (show (length r.suggestion.suggestionEntries) <> ": ")
                              , D.span [ DA.klass_ "muted" ] [ text_ (titles r.suggestion) ]
                              ]
                          , D.td_
                              [ if null r.suggestion.suggestionPlaces then Shell.muted "No city of this name. Set the place on the entry."
                                else
                                  selectField ""
                                    ( [ { value: "", label: "leave as text" } ]
                                        <> (r.suggestion.suggestionPlaces # mapWithIndex \j p -> { value: show j, label: p.placeLabel })
                                    )
                                    (fromMaybe "" (show <$> r.choice))
                                    (choose i)
                              ]
                          ]
                    )
                ]
            , Shell.row [ button "Convert the chosen texts" apply ]
            ]
    , Shell.row [ smallButton "Close" close ]
    ]
