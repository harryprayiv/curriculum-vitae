module UI.Preview
  ( preview
  , MarkControls
  ) where

import Prelude

import CSS (maxWidth, px)
import Data.Array (catMaybes, find, null)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith)
import Deku.CSS (render)
import Deku.Control (text_)
import Deku.Core (Nut)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Effect (Effect)
import Types.Compose (Mark(..), ResolvedDocument, ResolvedEntry, SectionBody(..), Template)
import Types.Core (DocumentKind(..), ItemRef(..))
import UI.Field (smallButton)
import Utils.Format (formatDates, formatDay, rollLine)

-- What the composer lets the user do to an item shown in the preview.
type MarkControls = { set :: ItemRef -> Maybe Mark -> Effect Unit }

-- The HTML preview of a ResolvedDocument. It draws exactly what the
-- backend resolved: the sections in the order given, the entries and
-- bullets in the order given, each text as chosen. Nothing here filters,
-- ranks or picks a variant. The layout is the template's layout name as a
-- CSS class; the page width is the one measurement set here.
preview :: Array Template -> Maybe MarkControls -> ResolvedDocument -> Nut
preview templates controls document =
  D.article
    [ DA.klass_ ("preview layout-" <> layout)
    , DA.style_ (render (maxWidth (px 760.0)))
    ]
    ( [ D.header_
          [ D.h1_ [ text_ document.rdIdentity.identityName ]
          , D.p [ DA.klass_ "contact" ]
              [ text_ (joinWith " | " (_.contactValue <$> document.rdIdentity.identityContacts)) ]
          ]
      ]
        <> letterHead
        <> (document.rdSections <#> section)
    )
  where
  -- Only a cover letter shows who it is addressed to.
  letterHead = case document.rdKind, document.rdRecipient of
    CoverLetter, Just r ->
      [ D.div [ DA.klass_ "recipient" ]
          [ D.p_ [ text_ (formatDay r.recipientDate) ]
          , D.p_
              ( maybe [] (\c -> [ text_ c, D.br_ [] ]) r.recipientContact
                  <> [ text_ r.recipientCompany ]
              )
          , D.p_ [ text_ ("Re: " <> r.recipientRole) ]
          ]
      ]
    _, _ -> []

  layout = fromMaybe "plain" (_.templateLayout <$> find (\t -> t.templateId == document.rdTemplate) templates)

  section s =
    D.section_
      ( [ D.h2_ [ text_ s.rsHeading ] ]
          <> case s.rsBody of
            EntriesBody entries -> entries <#> entry
            ParagraphsBody paragraphs -> paragraphs <#> \p ->
              D.div [ DA.klass_ "paragraph" ]
                [ D.p_ [ text_ p.rpText.resolvedText ]
                , tools (ParagraphRef p.rpId) p.rpPinned p.rpScore
                ]
            SkillsBody lines -> lines <#> \l ->
              D.p [ DA.klass_ "skills" ]
                ( ( case l.slGroup of
                      Just g -> [ D.strong_ [ text_ (g <> ": ") ] ]
                      Nothing -> []
                  )
                    <> [ text_ (joinWith ", " (_.skName <$> l.slSkills)) ]
                )
            ReferencesBody refs -> refs <#> \r ->
              D.div [ DA.klass_ "entry" ]
                ( [ D.div [ DA.klass_ "entry-head" ]
                      [ D.h3_ [ text_ (r.refName <> joinWith "" ((", " <> _) <$> catMaybes [ r.refTitle, r.refOrganisation ])) ] ]
                  , D.p_ [ text_ r.refRelationship ]
                  ]
                    <> (if null r.refWorkedOn then [] else [ D.p [ DA.klass_ "roll" ] [ text_ ("Worked together on " <> joinWith ", " r.refWorkedOn) ] ])
                    <> (catMaybes [ r.refEmail, r.refPhone ] <#> \c -> D.div [ DA.klass_ "where" ] [ text_ c ])
                )
      )

  entry :: ResolvedEntry -> Nut
  entry e =
    D.div [ DA.klass_ "entry" ]
      ( [ D.div [ DA.klass_ "entry-head" ]
            [ D.h3_ [ text_ (e.reTitle <> maybe "" (", " <> _) e.reOrganisation) ]
            , D.span [ DA.klass_ "dates" ] [ text_ (formatDates e.reDates) ]
            ]
        , tools (EntryRef e.reId) e.rePinned e.reScore
        ]
          <> maybe [] (\l -> [ D.div [ DA.klass_ "where" ] [ text_ l ] ]) e.reLocation
          <> maybe [] (\u -> [ D.div [ DA.klass_ "where" ] [ text_ u ] ]) e.reUrl
          <> maybe [] (\d -> [ D.p_ [ text_ d.resolvedText ] ]) e.reDescription
          <>
            ( if null e.reBullets then []
              else
                [ D.ul_
                    ( e.reBullets <#> \b ->
                        D.li_ [ text_ b.rbText.resolvedText, tools (BulletRef b.rbId) b.rbPinned b.rbScore ]
                    )
                ]
            )
          <> (if null e.reRoll then [] else [ D.p [ DA.klass_ "roll" ] [ text_ (rollLine e.reRoll) ] ])
      )

  -- Score and pin or exclude buttons. They are part of the composer, not of
  -- the document, and are absent when the preview shows a snapshot.
  tools item pinned score = case controls of
    Nothing -> D.span_ []
    Just c ->
      D.span [ DA.klass_ "tools" ]
        [ D.span [ DA.klass_ "muted" ] [ text_ ("score " <> show score) ]
        , if pinned then smallButton "Unpin" (c.set item Nothing) else smallButton "Pin" (c.set item (Just Pinned))
        , smallButton "Exclude" (c.set item (Just Excluded))
        ]
