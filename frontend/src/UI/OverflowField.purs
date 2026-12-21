module UI.OverflowField
  ( overflowField
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Types.Compose (Overflow)
import UI.Field (checkField, textField)
import UI.Shell as Shell
import Utils.Hot (Slot)

-- What a list says about the items it has no room for. Unticked, it says
-- nothing. Ticked, it ends with a count and the words in the box: with
-- "more", a list cut from 112 items to 3 ends "and 109 more".
--
-- what names the items in the tick box's label: "credits", "entries".
overflowField :: String -> Slot (Maybe Overflow) -> Nut
overflowField what slot =
  D.div [ DA.klass_ "overflow" ]
    ( [ checkField ("Count the " <> what <> " left out") (slot.value /= Nothing)
          (\on -> slot.loud (const (if on then Just { overflowWords: "more" } else Nothing)))
      ]
        <> case slot.value of
          Nothing -> []
          Just overflow ->
            [ textField "Words after the count" overflow.overflowWords
                (\t -> slot.quiet (const (Just { overflowWords: t })))
            , Shell.muted ("Prints as: and 109 " <> overflow.overflowWords)
            ]
    )
