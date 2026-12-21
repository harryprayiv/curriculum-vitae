module Pages.Settings (page) where

import Prelude

import Data.Array (delete, deleteAt, elem, filter, find, index, mapWithIndex, snoc, updateAt)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, split, trim)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks (cycle, (<#~>))
import Effect (Effect)
import Store (Store)
import Types.Api (LibraryView)
import Types.Compose (LintRule(..), LintScope(..), LintSetting, lintScopes)
import Types.Core (Identity)
import Types.Events (Command(..))
import UI.Field (button, checkField, intField, selectField, smallButton, textField)
import UI.PlaceField (PlaceSearch, newPlaceSearch, placeField, tidyPlace)
import UI.Shell as Shell
import Types.Place (HomeDetail(..), PlaceSearchKind, homeDetailLabel, homeDetailName, homeDetails)
import Utils.Hot (Slot, newHot, part, whole)

-- Who the documents are about, and the lint rules.
page :: Store -> Effect Nut
page store = do
  panel <- newHot (mempty :: Nut)
  let
    done = pure unit

    words :: String -> Array String
    words = filter (_ /= "") <<< map trim <<< split (Pattern ",")

    scopeLabel = case _ of
      LintDescriptions -> "descriptions"
      LintBullets -> "bullets"
      LintParagraphs -> "paragraphs"

    open :: LibraryView -> Effect Unit
    open library = do
      identity <- newHot library.viewIdentity
      lint <- newHot library.viewLint
      places <- newPlaceSearch
      panel.push $ D.div_
        [ identity.poll <#~> \current -> identityCard library.viewPlaceSearch places (whole identity current) identity.read
        , lint.poll <#~> \current -> lintCard (whole lint current) lint.read
        ]

    identityCard :: PlaceSearchKind -> PlaceSearch -> Slot Identity -> Effect Identity -> Nut
    identityCard searchable places all read =
      let
        contacts = part all _.identityContacts (\c i -> i { identityContacts = c })
      in
        Shell.card
          [ Shell.heading "Identity"
          , textField "Name" all.value.identityName (\t -> all.quiet (_ { identityName = t }))
          , D.div_
              ( mapWithIndex
                  ( \i line ->
                      Shell.row
                        [ textField "Label" line.contactLabel
                            (\t -> contacts.quiet \cs -> fromMaybe cs (index cs i >>= \l -> updateAt i l { contactLabel = t } cs))
                        , textField "Value" line.contactValue
                            (\t -> contacts.quiet \cs -> fromMaybe cs (index cs i >>= \l -> updateAt i l { contactValue = t } cs))
                        , smallButton "Remove" (contacts.loud \cs -> fromMaybe cs (deleteAt i cs))
                        ]
                  )
                  all.value.identityContacts
              )
          , smallButton "Add contact line" (contacts.loud \cs -> snoc cs { contactLabel: "", contactValue: "" })
          , D.h3_ [ text_ "Your address" ]
          , Shell.muted "Kept in the library. Documents print none of it unless you choose how much below."
          , Shell.row
              [ placeField searchable "Address" places (part all _.identityPlace (\p i -> i { identityPlace = p })) ]
          , Shell.row
              [ selectField "In documents, the address is"
                  (homeDetails <#> \d -> { value: homeDetailName d, label: homeDetailLabel d })
                  (homeDetailName (fromMaybe HomeHidden all.value.identityHome))
                  ( \chosen -> for_ (find (\d -> homeDetailName d == chosen) homeDetails) \d ->
                      all.quiet (_ { identityHome = Just d })
                  )
              ]
          , Shell.row
              [ button "Save identity"
                  (read >>= \i -> store.send [ IdentitySet i { identityPlace = tidyPlace i.identityPlace } ] done)
              ]
          ]

    lintCard :: Slot (Array LintSetting) -> Effect (Array LintSetting) -> Nut
    lintCard all read =
      Shell.card
        [ Shell.heading "Lint rules"
        , Shell.muted "Lint produces warnings only. It never blocks resolving, rendering or publishing."
        , D.div_
            ( mapWithIndex
                ( \i setting ->
                    let
                      this = part all (\ss -> fromMaybe setting (index ss i)) (\s ss -> fromMaybe ss (updateAt i s ss))
                    in
                      D.div [ DA.klass_ "section-editor" ]
                        [ Shell.row
                            [ case setting.lintRule of
                                MaxLength n ->
                                  intField "Maximum length in characters" (Just n)
                                    (\v -> this.quiet (_ { lintRule = MaxLength (fromMaybe 0 v) }))
                                StartsWithVerb verbs ->
                                  textField "Must start with one of (comma separated)" (joinWith ", " verbs)
                                    (\t -> this.quiet (_ { lintRule = StartsWithVerb (words t) }))
                                NoFirstPerson -> D.span_ [ text_ "No first-person pronouns" ]
                                BannedWords ws ->
                                  textField "Banned words (comma separated)" (joinWith ", " ws)
                                    (\t -> this.quiet (_ { lintRule = BannedWords (words t) }))
                            , smallButton "Remove rule" (all.loud \ss -> fromMaybe ss (deleteAt i ss))
                            ]
                        , Shell.row
                            ( lintScopes <#> \scope ->
                                checkField ("Applies to " <> scopeLabel scope) (elem scope setting.lintScopes)
                                  ( \on -> this.quiet \s ->
                                      s { lintScopes = if on then snoc (delete scope s.lintScopes) scope else delete scope s.lintScopes }
                                  )
                            )
                        ]
                )
                all.value
            )
        , Shell.row
            [ selectField "Add a rule"
                [ { value: "", label: "choose a rule" }
                , { value: "max", label: "maximum length" }
                , { value: "verb", label: "must start with a verb" }
                , { value: "first", label: "no first-person pronouns" }
                , { value: "banned", label: "banned words" }
                ]
                ""
                ( \kind -> case kind of
                    "max" -> add (MaxLength 200)
                    "verb" -> add (StartsWithVerb [ "built" ])
                    "first" -> add NoFirstPerson
                    "banned" -> add (BannedWords [ "synergy" ])
                    _ -> pure unit
                )
            , button "Save lint rules" (read >>= \settings -> store.send [ LintConfigured settings ] done)
            ]
        ]
      where
      add rule = all.loud \ss -> snoc ss { lintRule: rule, lintScopes: [ LintBullets ] }
  pure $ Shell.page "Settings"
    [ Shell.whenLoaded store \library ->
        Shell.row
          [ button "Edit identity and lint rules" (open library)
          , Shell.muted ("Identity: " <> (if library.viewIdentity.identityName == "" then "not set" else library.viewIdentity.identityName))
          ]
    , D.div [ DA.klass_ "panel" ] [ cycle panel.poll ]
    ]
