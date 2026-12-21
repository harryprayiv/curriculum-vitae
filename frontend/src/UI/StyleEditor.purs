module UI.StyleEditor
  ( styleEditor
  ) where

import Prelude

import Data.Array (find)
import Data.Foldable (for_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Types.Style (Style, accentName, accentSwatch, accents, dateStyleLabel, dateStyleName, dateStyles, densities, densityLabel, densityName, fontChoiceLabel, fontChoiceName, fontChoices, paperLabel, paperName, papers, placeDetailLabel, placeDetailName, placeDetails)
import UI.Field (labelled, selectField)
import UI.Shell as Shell
import Utils.Hot (Slot)

-- The style of a profile: paper, density, accent colour, fonts, and how
-- places and dates are written. Every control chooses from a closed set,
-- so a style that no template can draw cannot be made here.
styleEditor :: Slot Style -> Nut
styleEditor slot =
  D.div_
    [ Shell.row
        [ choice "Paper" papers paperName paperLabel _.stylePaper (\v s -> s { stylePaper = v })
        , choice "Density" densities densityName densityLabel _.styleDensity (\v s -> s { styleDensity = v })
        , choice "Fonts" fontChoices fontChoiceName fontChoiceLabel _.styleFonts (\v s -> s { styleFonts = v })
        , choice "Places print as" placeDetails placeDetailName placeDetailLabel _.stylePlaces (\v s -> s { stylePlaces = v })
        , choice "Dates print as" dateStyles dateStyleName dateStyleLabel _.styleDates (\v s -> s { styleDates = v })
        ]
    , labelled "Accent colour"
        [ D.div [ DA.klass_ "swatches" ]
            ( accents <#> \accent ->
                D.button
                  [ DA.xtype_ "button"
                  , DA.klass_ (if accent == slot.value.styleAccent then "swatch chosen" else "swatch")
                  , DA.style_ ("background:" <> accentSwatch accent)
                  , DA.title_ (accentName accent)
                  , DA.ariaLabel_ (accentName accent)
                  , DL.click_ \_ -> slot.loud (_ { styleAccent = accent })
                  ]
                  []
            )
        ]
    , Shell.muted "The composer preview shows the result. The template decides the layout; the style decides everything above."
    ]
  where
  -- A select over one closed set of the style.
  choice :: forall a. Eq a => String -> Array a -> (a -> String) -> (a -> String) -> (Style -> a) -> (a -> Style -> Style) -> Nut
  choice label values name shown get set =
    selectField label
      (values <#> \v -> { value: name v, label: shown v })
      (name (get slot.value))
      (\chosen -> for_ (find (\v -> name v == chosen) values) \v -> slot.quiet (set v))
