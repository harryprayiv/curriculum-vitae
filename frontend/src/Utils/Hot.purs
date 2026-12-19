module Utils.Hot
  ( Hot
  , newHot
  , Slot
  , whole
  , part
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.ST.Class (liftST)
import Control.Monad.ST.Internal as ST
import Effect (Effect)
import FRP.Poll (Poll)
import FRP.Poll as Poll

-- A value that changes over time and can be read at any moment.
--
--   poll   gives the current value to each new subscriber, then every push
--   push   sets the value and tells subscribers
--   poke   sets the value without telling anyone: for text typed into an
--          input, which must not rebuild the input it is typed into
--   read   the current value
type Hot a =
  { poll :: Poll a
  , push :: a -> Effect Unit
  , poke :: a -> Effect Unit
  , read :: Effect a
  }

newHot :: forall a. a -> Effect (Hot a)
newHot initial = do
  ref <- liftST (ST.new initial)
  io <- liftST Poll.create
  let poke a = liftST (void (ST.write a ref))
  pure
    { poll: Poll.stToPoll (ST.read ref) <|> io.poll
    , push: \a -> poke a *> io.push a
    , poke
    , read: liftST (ST.read ref)
    }

-- One part of a draft, as a form control sees it.
--
--   value  what the form showed when it was built
--   quiet  change the part without rebuilding the form: for typed text
--   loud   change the part and rebuild the form: for a change of shape,
--          such as a row added or removed
--
-- Both take a function, and that function is applied to the part as it is
-- when the change happens, not as it was when the form was built. Text
-- typed quietly into one control is therefore kept when another control
-- changes the shape.
type Slot a =
  { value :: a
  , quiet :: (a -> a) -> Effect Unit
  , loud :: (a -> a) -> Effect Unit
  }

-- The slot for a whole draft held in a Hot.
whole :: forall a. Hot a -> a -> Slot a
whole hot current =
  { value: current
  , quiet: \f -> hot.read >>= (hot.poke <<< f)
  , loud: \f -> hot.read >>= (hot.push <<< f)
  }

-- The slot for a part of a slot, given how to read the part and how to put
-- a new part back.
part :: forall a b. Slot a -> (a -> b) -> (b -> a -> a) -> Slot b
part outer get set =
  { value: get outer.value
  , quiet: \f -> outer.quiet (\a -> set (f (get a)) a)
  , loud: \f -> outer.loud (\a -> set (f (get a)) a)
  }
