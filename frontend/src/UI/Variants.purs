module UI.Variants
  ( variantsEditor
  ) where

import Prelude

import Data.Array (filter, find, null, snoc)
import Data.Maybe (Maybe(..), maybe)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Types.Core (Id, Register, RegisterT, Variant, unId)
import UI.Field (areaField, selectField, smallButton)
import Utils.Hot (Slot)

-- Edit the texts of one item, one per audience (a register in the backend's
-- terms). The default audience's text is always present and cannot be
-- removed. Each other audience has at most one text; adding offers only the
-- audiences that have none yet.
variantsEditor :: Array Register -> Slot (Array Variant) -> Nut
variantsEditor registers variants =
  D.div [ DA.klass_ "variants" ]
    ( (registers >>= row)
        <>
          if null missing then []
          else
            [ selectField "Add a text for"
                ([ { value: "", label: "choose an audience" } ] <> (missing <#> \r -> { value: unId r.registerId, label: r.registerName }))
                ""
                (\chosen -> case find (\r -> unId r.registerId == chosen) missing of
                    Just r -> variants.loud (setText r.registerId "")
                    Nothing -> pure unit
                )
            ]
    )
  where
  textFor :: Id RegisterT -> Maybe String
  textFor r = _.variantText <$> find (\v -> v.variantRegister == r) variants.value

  missing = filter (\r -> not r.registerIsDefault && textFor r.registerId == Nothing) registers

  -- Set one register's text in the variants as they are now, adding the
  -- variant when the register has none.
  setText r text current =
    if maybe false (const true) (find (\v -> v.variantRegister == r) current) then
      current <#> \v -> if v.variantRegister == r then v { variantText = text } else v
    else snoc current { variantRegister: r, variantText: text }

  row r = case textFor r.registerId, r.registerIsDefault of
    Nothing, false -> []
    text, isDefault ->
      [ D.div [ DA.klass_ "variant" ]
          ( [ areaField (r.registerName <> if isDefault then " (default)" else "") (maybe "" identity text)
                (\t -> variants.quiet (setText r.registerId t))
            ]
              <>
                if isDefault then []
                else
                  [ smallButton "Remove"
                      (variants.loud (filter (\v -> v.variantRegister /= r.registerId)))
                  ]
          )
      ]
