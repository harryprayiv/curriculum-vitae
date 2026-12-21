module UI.PlaceField
  ( PlaceSearch
  , newPlaceSearch
  , placeField
  , placeSummary
  , tidyPlace
  ) where

import Prelude

import API.Editor as Api
import API.Request as Request
import Data.Array (catMaybes, null)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith, length, trim)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Deku.Hooks ((<#~>))
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Effect.Timer (clearTimeout, setTimeout)
import FRP.Poll (Poll)
import Types.Place (Place, PlaceSearchKind(..), emptyPlace)
import Types.RemoteData (RemoteData(..))
import UI.Field (labelled, smallButton, textField)
import UI.Shell as Shell
import Utils.Hot (Slot, newHot, part)

-- The place search of one place box.
--
--   results  what the search last answered, as a Poll: NotAsked while
--            fewer than two characters are typed, Loading while a
--            request is out, then the places or the reason there are none
--   typed    tell the search what the box now holds
--   reset    forget the results, after a place is chosen or cleared
--
-- A search is made in the Effect that opens an editor and handed to the
-- form, so it outlives the form's rebuilds: the results stay on screen
-- while other fields of the form change shape.
type PlaceSearch =
  { results :: Poll (RemoteData (Array Place))
  , typed :: String -> Effect Unit
  , reset :: Effect Unit
  }

-- Typing sends one request after the user has paused for a fifth of a
-- second, so a word typed quickly is one lookup, not one per letter. An
-- answer that arrives after a newer request went out is dropped.
newPlaceSearch :: Effect PlaceSearch
newPlaceSearch = do
  results <- newHot NotAsked
  timer <- Ref.new Nothing
  latest <- Ref.new 0
  let
    cancel = Ref.read timer >>= maybe (pure unit) clearTimeout

    reset = do
      cancel
      void (Ref.modify (_ + 1) latest)
      results.push NotAsked

    typed text
      | length (trim text) < 2 = reset
      | otherwise = do
          cancel
          results.push Loading
          id <- setTimeout 200 do
            ticket <- Ref.modify (_ + 1) latest
            launchAff_ do
              answer <- Api.places (trim text)
              liftEffect do
                current <- Ref.read latest
                when (current == ticket) $ results.push case answer of
                  Left err -> Failure (Request.describe err)
                  Right found -> Success found
          Ref.write (Just id) timer
  pure { results: results.poll, typed, reset }

-- One line saying where a place is, for lists and summaries.
placeSummary :: Place -> String
placeSummary place =
  case catMaybes [ place.placeCity, place.placeRegion, place.placeCountry ] of
    [] -> place.placeLabel
    parts -> joinWith ", " parts

-- A place as it is saved. A place entered by hand with every box left
-- empty is no place. A place with parts and no label is labelled by its
-- parts, because the backend refuses a place with no label.
tidyPlace :: Maybe Place -> Maybe Place
tidyPlace = case _ of
  Nothing -> Nothing
  Just place ->
    let
      label = if trim place.placeLabel == "" then placeSummary place { placeLabel = "" } else trim place.placeLabel
    in
      if label == "" then Nothing else Just place { placeLabel = label }

-- A place box. With no place chosen it is a search box: type, pause, pick
-- from the list. Choosing rebuilds the form with the place filled in,
-- shown as its parts, each of which can be corrected by hand. "Enter by
-- hand" skips the search, which is also the only way when the search is
-- switched off or cannot be reached.
--
-- kind is where the backend gets places from. The local gazetteer knows
-- cities, towns and villages; a street and a postcode are typed in the
-- boxes under "Street, postcode and the rest".
placeField :: PlaceSearchKind -> String -> PlaceSearch -> Slot (Maybe Place) -> Nut
placeField kind label search slot =
  D.div [ DA.klass_ "place" ]
    case slot.value of
      Nothing -> searching
      Just place -> chosen place
  where
  searchable = kind /= SearchOff

  -- Who to thank for the places, and where the typing went.
  credit = case kind of
    SearchRemote -> "Looked up on the configured Photon server. Place data: OpenStreetMap contributors."
    _ -> "Looked up on this machine. Place data: GeoNames, CC BY 4.0."

  pick :: Place -> Effect Unit
  pick place = search.reset *> slot.loud (const (Just place))

  searching =
    [ labelled label
        [ D.input
            [ DA.xtype_ "text"
            , DA.klass_ "wide"
            , DA.autocomplete_ "off"
            , DA.placeholder_ (if searchable then "Search for a city: boston ma" else "Place search is off")
            , DL.valueOn_ DL.input (if searchable then search.typed else const (pure unit))
            ]
            []
        ]
    , smallButton "Enter by hand" (pick emptyPlace { placeLabel = "" })
    , search.results <#~> case _ of
        NotAsked -> mempty
        Loading -> D.div [ DA.klass_ "place-results" ] [ Shell.muted "Searching." ]
        Failure reason -> D.div [ DA.klass_ "place-results" ] [ D.span [ DA.klass_ "bad-text" ] [ text_ reason ] ]
        Success found ->
          D.div [ DA.klass_ "place-results" ]
            ( if null found then [ Shell.muted "No place matches. Try fewer words, or enter it by hand." ]
              else
                ( found <#> \place ->
                    D.button
                      [ DA.klass_ "place-option", DA.xtype_ "button", DL.click_ \_ -> pick place ]
                      [ D.span [ DA.klass_ "place-option-name" ] [ text_ place.placeLabel ]
                      , D.span [ DA.klass_ "muted" ] [ text_ (fromMaybe "" place.placePostcode) ]
                      ]
                )
                  <> [ D.div [ DA.klass_ "place-credit" ] [ text_ credit ] ]
            )
    ]

  chosen place =
    let
      this :: Slot Place
      this = part slot (fromMaybe place) (\p _ -> Just p)

      box :: String -> (Place -> Maybe String) -> (Maybe String -> Place -> Place) -> Nut
      box name get set =
        textField name (Shell.present (get place)) (\t -> this.quiet (set (Shell.optional t)))
    in
      [ D.div [ DA.klass_ "place-chosen" ]
          [ D.span [ DA.klass_ "field-label" ] [ text_ label ]
          , Shell.row
              [ textField "Shown in the editor as" place.placeLabel (\t -> this.quiet (_ { placeLabel = t }))
              , box "City" _.placeCity (\v p -> p { placeCity = v })
              , box "State or region" _.placeRegion (\v p -> p { placeRegion = v })
              , box "Country" _.placeCountry (\v p -> p { placeCountry = v })
              ]
          , D.details_
              [ D.summary_ [ text_ "Street, postcode and the rest" ]
              , Shell.row
                  [ box "Name of the place" _.placeName (\v p -> p { placeName = v })
                  , box "Street" _.placeStreet (\v p -> p { placeStreet = v })
                  , box "Postcode" _.placePostcode (\v p -> p { placePostcode = v })
                  , box "Country code (two letters)" _.placeCountryCode (\v p -> p { placeCountryCode = v })
                  ]
              , Shell.muted
                  ( if isJust place.placeSource then "Found through the place search. Its coordinates are kept with it."
                    else "Entered by hand."
                  )
              ]
          , smallButton "Remove this place and search again" (search.reset *> slot.loud (const Nothing))
          ]
      ]
