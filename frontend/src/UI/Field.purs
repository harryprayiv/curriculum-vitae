module UI.Field
  ( textField
  , commitField
  , areaField
  , tallAreaField
  , intField
  , checkField
  , selectField
  , button
  , smallButton
  , dangerButton
  , labelled
  , Option
  ) where

import Prelude

import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe, maybe)
import Data.String as String
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.DOM.Listeners as DL
import Effect (Effect)
import Web.Event.Event (target)
import Web.HTML.HTMLTextAreaElement (fromEventTarget, value) as TextArea

-- Small form controls. Each takes the value to start with and a function
-- to call when the user changes it. None of them is rebuilt by its own
-- changes, so typing never loses focus.

labelled :: String -> Array Nut -> Nut
labelled label body =
  D.label [ DA.klass_ "field" ] ([ D.span [ DA.klass_ "field-label" ] [ text_ label ] ] <> body)

textField :: String -> String -> (String -> Effect Unit) -> Nut
textField label initial onChange =
  labelled label
    [ D.input [ DA.xtype_ "text", DA.value_ initial, DL.valueOn_ DL.input onChange ] [] ]

-- Like textField, but the function is called when the user leaves the box
-- or presses Enter, not on every key. For a box whose change is sent to
-- the backend straight away.
commitField :: String -> String -> (String -> Effect Unit) -> Nut
commitField label initial onCommit =
  labelled label
    [ D.input [ DA.xtype_ "text", DA.value_ initial, DL.valueOn_ DL.change onCommit ] [] ]

areaField :: String -> String -> (String -> Effect Unit) -> Nut
areaField = tallAreaField 3

-- A text area of the given height in rows.
tallAreaField :: Int -> String -> String -> (String -> Effect Unit) -> Nut
tallAreaField rows label initial onChange =
  labelled label
    [ D.textarea
        [ DA.rows_ (show rows)
        , DL.input_ \event ->
            for_ (target event >>= TextArea.fromEventTarget) (TextArea.value >=> onChange)
        ]
        [ text_ initial ]
    ]

-- An optional whole number. Empty text, or text that is not a number, is
-- Nothing.
intField :: String -> Maybe Int -> (Maybe Int -> Effect Unit) -> Nut
intField label initial onChange =
  labelled label
    [ D.input
        [ DA.xtype_ "number"
        , DA.klass_ "narrow"
        , DA.value_ (maybe "" show initial)
        , DL.valueOn_ DL.input (onChange <<< Int.fromString <<< String.trim)
        ]
        []
    ]

checkField :: String -> Boolean -> (Boolean -> Effect Unit) -> Nut
checkField label initial onChange =
  D.label [ DA.klass_ "check" ]
    [ D.input
        ( [ DA.xtype_ "checkbox", DL.checkedOn_ DL.change onChange ]
            <> if initial then [ DA.checked_ "true" ] else []
        )
        []
    , text_ label
    ]

type Option = { value :: String, label :: String }

selectField :: String -> Array Option -> String -> (String -> Effect Unit) -> Nut
selectField label options selected onChange =
  labelled label
    [ D.select [ DL.selectOn_ DL.change onChange ]
        ( options <#> \o ->
            D.option
              ([ DA.value_ o.value ] <> if o.value == selected then [ DA.selected_ "selected" ] else [])
              [ text_ o.label ]
        )
    ]

button :: String -> Effect Unit -> Nut
button label action =
  D.button [ DA.klass_ "btn", DA.xtype_ "button", DL.click_ \_ -> action ] [ text_ label ]

smallButton :: String -> Effect Unit -> Nut
smallButton label action =
  D.button [ DA.klass_ "btn small", DA.xtype_ "button", DL.click_ \_ -> action ] [ text_ label ]

dangerButton :: String -> Effect Unit -> Nut
dangerButton label action =
  D.button [ DA.klass_ "btn danger", DA.xtype_ "button", DL.click_ \_ -> action ] [ text_ label ]
