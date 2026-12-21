module Pages.Snapshots (page) where

import Prelude

import API.Editor as Api
import Data.Array (null)
import Data.Maybe (Maybe(..))
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Deku.Hooks ((<#~>))
import Effect (Effect)
import Store (Store, ask, loaded)
import Types.Core (documentKindName)
import Types.Publish (SnapshotSummary, isRevoked)
import UI.Downloads (downloads)
import UI.Field (smallButton)
import UI.Shell as Shell
import Utils.Hot (newHot)

-- Published snapshots and their share links. A snapshot is never edited or
-- deleted. Revoking a link stops the link; the snapshot stays.
page :: Store -> Effect Nut
page store = do
  snapshots <- newHot ([] :: Array SnapshotSummary)
  let
    reload = ask store Api.snapshots snapshots.push
    issue s = ask store (Api.issueToken s.summaryId) \_ -> reload
    revoke t = ask store (Api.revokeToken t.tokenId) \_ -> reload
  reload
  pure $ Shell.page "Snapshots"
    [ (Tuple' <$> snapshots.poll <*> (_.viewShareBase <$> loaded store)) <#~> \(Tuple' all base) ->
        if null all then Shell.muted "Nothing is published yet. Publish from the Compose page."
        else
          D.div_
            ( all <#> \s ->
                Shell.card
                  [ D.h3_
                      [ text_ (documentKindName s.summaryKind <> ": " <> s.summaryProfileName <> " for " <> s.summaryTargetName) ]
                  , Shell.row
                      [ Shell.muted ("Published " <> s.summaryPublishedAt)
                      , D.a [ DA.href_ (Api.pdfPath s.summaryId), DA.target_ "_blank" ] [ text_ "Open the PDF" ]
                      , smallButton "New share link" (issue s)
                      ]
                  , downloads s.summaryId
                  , D.ul_
                      ( s.summaryTokens <#> \t ->
                          D.li_
                            ( case t.tokenRevokedAt of
                                Just at -> [ Shell.muted ("Link issued " <> t.tokenIssuedAt <> ", revoked " <> at) ]
                                Nothing ->
                                  [ D.a [ DA.href_ (base <> "/s/" <> t.tokenValue), DA.target_ "_blank" ]
                                      [ text_ (base <> "/s/" <> t.tokenValue) ]
                                  , text_ " "
                                  , if isRevoked t then text_ "" else smallButton "Revoke" (revoke t)
                                  ]
                            )
                      )
                  ]
            )
    ]

data Tuple' a b = Tuple' a b
