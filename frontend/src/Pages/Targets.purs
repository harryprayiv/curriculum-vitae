module Pages.Targets (page) where

import Prelude

import Data.Array (deleteAt, elem, filter, find, insertAt, length, mapWithIndex, snoc, sortWith, updateAt)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks (cycle, (<#~>))
import Effect (Effect)
import Store (Store)
import Types.Api (LibraryView)
import Types.Compose (Target)
import Types.Core (Id, RegisterT, tagLabel, unId)
import Types.Events (Command(..))
import UI.Field (button, dangerButton, intField, selectField, smallButton, textField)
import UI.Shell as Shell
import UI.Tags (tagName)
import Utils.Hot (newHot, part, whole)
import Utils.UUID (newId)

-- A Target is an audience: weighted tags, a preferred register, and the
-- registers to fall back through. The same Target works with any Profile.
page :: Store -> Effect Nut
page store = do
  panel <- newHot (mempty :: Nut)
  let
    close = panel.push mempty

    defaultOf :: LibraryView -> Maybe (Id RegisterT)
    defaultOf library = _.registerId <$> find _.registerIsDefault library.viewRegisters

    create library = do
      targetId <- newId
      for_ (defaultOf library) \general ->
        open library { targetId, targetName: "", targetWeights: [], targetRegister: general, targetFallback: [ general ] } true

    -- The chain is edited without the default register and always saved
    -- with it at the end, and without the preferred register, which is the
    -- shape the backend requires.
    save draft = do
      target <- draft.read
      library <- store.now
      for_ (Shell.libraryOf library >>= defaultOf) \general ->
        store.send
          [ TargetSaved target
              { targetFallback =
                  filter (\r -> r /= general && r /= target.targetRegister) target.targetFallback <> [ general ]
              }
          ]
          close

    open :: LibraryView -> Target -> Boolean -> Effect Unit
    open library target isNew = do
      draft <- newHot target
      panel.push $ draft.poll <#~> \current ->
        let
          all = whole draft current
          weights = part all _.targetWeights (\w t -> t { targetWeights = w })
          chain = part all _.targetFallback (\c t -> t { targetFallback = c })
          registerName r = fromMaybe "(deleted)" (_.registerName <$> find (\x -> x.registerId == r) library.viewRegisters)
          general = defaultOf library
          middle = filter (\r -> Just r /= general && r /= current.targetRegister) current.targetFallback
          addable = filter
            (\r -> not r.registerIsDefault && r.registerId /= current.targetRegister && not (elem r.registerId middle))
            library.viewRegisters
          unweighted = filter (\t -> not (elem t.tagId (_.weightTag <$> current.targetWeights))) (sortWith tagLabel library.viewTags)
        in
              Shell.card
                [ Shell.heading (if isNew then "New target" else "Edit target")
                , Shell.row
                    [ textField "Name" current.targetName (\t -> all.quiet (_ { targetName = t }))
                    , selectField "Preferred register"
                        (library.viewRegisters <#> \r -> { value: unId r.registerId, label: r.registerName })
                        (unId current.targetRegister)
                        ( \chosen -> for_ (find (\r -> unId r.registerId == chosen) library.viewRegisters) \r ->
                            all.loud (_ { targetRegister = r.registerId })
                        )
                    ]
                , D.h3_ [ text_ "Fallback chain" ]
                , Shell.muted "When an item has no text in the preferred register, these are tried in order."
                , D.ol_
                    ( mapWithIndex
                        ( \i r ->
                            D.li_
                              [ text_ (registerName r <> " ")
                              , smallButton "Up"
                                  ( when (i > 0) $ chain.loud \c ->
                                      let
                                        ordered = filter (\x -> Just x /= general && x /= current.targetRegister) c
                                      in
                                        fromMaybe c (deleteAt i ordered >>= insertAt (i - 1) r)
                                  )
                              , smallButton "Remove" (chain.loud (filter (_ /= r)))
                              ]
                        )
                        middle
                        <> [ D.li_ [ text_ "the default register, always last" ] ]
                    )
                , if addable == [] then D.span_ []
                  else
                    selectField "Add a register to the chain"
                      ([ { value: "", label: "choose a register" } ] <> (addable <#> \r -> { value: unId r.registerId, label: r.registerName }))
                      ""
                      ( \chosen -> for_ (find (\r -> unId r.registerId == chosen) addable) \r ->
                          chain.loud \c -> snoc (filter (\x -> Just x /= general) c) r.registerId
                      )
                , D.h3_ [ text_ "Tag weights" ]
                , Shell.muted "An item's score is the sum of the weights of its tags. Negative weights push items down."
                , D.table [ DA.klass_ "list" ]
                    [ D.tbody_
                        ( mapWithIndex
                            ( \i w ->
                                D.tr_
                                  [ D.td_ [ text_ (tagName library.viewTags w.weightTag) ]
                                  , D.td_
                                      [ intField "" (Just w.weightValue)
                                          ( \n -> weights.quiet \ws ->
                                              fromMaybe ws (updateAt i w { weightValue = fromMaybe 0 n } ws)
                                          )
                                      ]
                                  , D.td_ [ smallButton "Remove" (weights.loud \ws -> fromMaybe ws (deleteAt i ws)) ]
                                  ]
                            )
                            current.targetWeights
                        )
                    ]
                , if unweighted == [] then D.span_ []
                  else
                    selectField "Weight a tag"
                      ([ { value: "", label: "choose a tag" } ] <> (unweighted <#> \t -> { value: unId t.tagId, label: tagLabel t }))
                      ""
                      ( \chosen -> for_ (find (\t -> unId t.tagId == chosen) unweighted) \t ->
                          weights.loud \ws -> snoc ws { weightTag: t.tagId, weightValue: 1 }
                      )
                , Shell.row
                    ( [ button "Save" (save draft), button "Cancel" close ]
                        <>
                          if isNew then []
                          else [ dangerButton "Delete target" (store.send [ TargetDeleted current.targetId ] close) ]
                    )
                ]
  pure $ Shell.page "Targets"
    [ Shell.whenLoaded store \library ->
        D.div_
          [ button "New target" (create library)
          , D.table [ DA.klass_ "list" ]
              [ D.tbody_
                  ( sortWith _.targetName library.viewTargets <#> \t ->
                      D.tr_
                        [ D.td_ [ D.strong_ [ text_ t.targetName ] ]
                        , D.td_
                            [ text_
                                ( fromMaybe "" (_.registerName <$> find (\r -> r.registerId == t.targetRegister) library.viewRegisters)
                                )
                            ]
                        , D.td_ [ text_ (show (length t.targetWeights) <> " weighted tags") ]
                        , D.td_ [ smallButton "Edit" (open library t false) ]
                        ]
                  )
              ]
          ]
    , D.div [ DA.klass_ "panel" ] [ cycle panel.poll ]
    ]
