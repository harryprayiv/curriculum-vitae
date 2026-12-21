module UI.Preview
  ( preview
  , MarkControls
  ) where

import Prelude

import Data.Array (catMaybes, filter, find, null)
import Data.Foldable (intercalate)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith)
import Deku.Control (text_)
import Deku.Attribute (Attribute)
import Deku.Core (Nut)
import FRP.Poll (Poll)
import Deku.DOM as D
import Deku.DOM.Attributes as DA
import Effect (Effect)
import Types.Compose (Mark(..), ResolvedDocument, ResolvedEntry, ResolvedSection, SectionBody(..), Template)
import Types.Core (DocumentKind(..), ItemRef(..), entryKindName)
import Types.Style (StyleSheet)
import UI.Field (smallButton)
import Utils.Format (formatDates, formatDay, rollLine)

-- What the composer lets the user do to an item shown in the preview.
type MarkControls = { set :: ItemRef -> Maybe Mark -> Effect Unit }

-- The HTML preview of a ResolvedDocument. It draws exactly what the
-- backend resolved: the sections in the order given, the entries and
-- bullets in the order given, each text as chosen, each date and place as
-- the backend wrote it. Nothing here filters, ranks or picks a variant.
--
-- The look comes from two things the backend sent. The template's layout
-- name becomes a CSS class, layout-<name>. The document's style sheet
-- becomes custom properties on the element: the accent colour, the scale
-- and the fonts. The stylesheet in static/app.css reads both. The preview
-- is a likeness of the PDF, not the PDF: Typst sets the type there.
preview :: Array Template -> Maybe MarkControls -> ResolvedDocument -> Nut
preview templates controls document =
  D.article
    [ DA.klass_ ("preview layout-" <> layout)
    , DA.style_ (maybe "" sheetStyle document.rdStyle)
    ]
    case layout of
      "sidebar" ->
        [ D.div [ DA.klass_ "side" ]
            ( [ D.h1_ [ text_ document.rdIdentity.identityName ] ]
                <> (if null contactLines then [] else [ D.h2_ [ text_ "Contact" ] ])
                <>
                  ( document.rdIdentity.identityContacts <#> \c ->
                      D.div [ DA.klass_ "contact-line" ]
                        [ D.span [ DA.klass_ "contact-label" ] [ text_ c.contactLabel ], text_ c.contactValue ]
                  )
                <>
                  ( if null address then []
                    else
                      [ D.div [ DA.klass_ "contact-line" ]
                          [ D.span [ DA.klass_ "contact-label" ] [ text_ "Address" ], text_ (joinWith ", " address) ]
                      ]
                  )
                <> (filter inSide document.rdSections <#> section)
            )
        , D.div [ DA.klass_ "main" ] (letterHead <> (filter (not <<< inSide) document.rdSections <#> section))
        ]
      _ ->
        [ D.header_
            [ D.h1_ [ text_ document.rdIdentity.identityName ]
            , D.p [ DA.klass_ "contact" ] [ text_ (joinWith " | " contactLines) ]
            ]
        ]
          <> letterHead
          <> (document.rdSections <#> section)
  where
  layout = fromMaybe "plain" (_.templateLayout <$> find (\t -> t.templateId == document.rdTemplate) templates)

  address = fromMaybe [] document.rdAddress

  -- The contact values and the address, each one item.
  contactLines = (_.contactValue <$> document.rdIdentity.identityContacts) <> (if null address then [] else [ joinWith ", " address ])

  -- The sidebar template puts skills and references in its tinted column.
  inSide :: ResolvedSection -> Boolean
  inSide s = case s.rsBody of
    SkillsBody _ -> true
    ReferencesBody _ -> true
    _ -> false

  -- Only a cover letter shows who it is addressed to.
  letterHead = case document.rdKind, document.rdRecipient of
    CoverLetter, Just r ->
      [ D.div [ DA.klass_ "recipient" ]
          [ D.p_ [ text_ (formatDay r.recipientDate) ]
          , D.p_
              ( lines
                  ( catMaybes [ r.recipientContact ]
                      <> [ r.recipientCompany ]
                      <> fromMaybe [] document.rdRecipientAddress
                  )
              )
          , D.p_ [ text_ ("Re: " <> r.recipientRole) ]
          ]
      ]
    _, _ -> []

  -- Texts one under another.
  lines :: Array String -> Array Nut
  lines texts = intercalate [ D.br_ [] ] (texts <#> \t -> [ text_ t ])

  section s =
    D.section_
      ( [ D.h2_ [ text_ s.rsHeading ] ]
          <> body s
          -- What the section says about the items it left out.
          <> maybe [] (\m -> [ D.p [ DA.klass_ "roll more" ] [ text_ m ] ]) s.rsMore
      )

  body s = case s.rsBody of
    EntriesBody entries -> entries <#> entry
    ParagraphsBody paragraphs -> paragraphs <#> \p ->
      D.div ([ DA.klass_ "paragraph" ] <> reachable)
        [ D.p_ [ text_ p.rpText.resolvedText ]
        , tools (ParagraphRef p.rpId) p.rpPinned p.rpScore
        ]
    SkillsBody skillLines -> skillLines <#> \l ->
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

  entry :: ResolvedEntry -> Nut
  entry e =
    D.div ([ DA.klass_ ("entry kind-" <> entryKindName e.reKind) ] <> reachable)
      ( [ D.div [ DA.klass_ "entry-head" ]
            [ D.h3_ [ text_ e.reTitle, D.span [ DA.klass_ "org-inline" ] [ text_ (if layout == "credits" && isCredit then "" else maybe "" (", " <> _) e.reOrganisation) ] ]
            , if layout == "credits" && isCredit then D.span [ DA.klass_ "org" ] [ text_ (joinWith ", " (catMaybes [ e.reOrganisation, e.reLocation ])) ] else mempty
              -- The backend writes the dates in the profile's date style.
              -- A document from before date styles has only the dates.
            , D.span [ DA.klass_ "dates" ] [ text_ (fromMaybe (formatDates e.reDates) e.reDateText) ]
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
                        D.li reachable [ text_ b.rbText.resolvedText, tools (BulletRef b.rbId) b.rbPinned b.rbScore ]
                    )
                ]
            )
          <>
            ( if null e.reRoll && e.reRollMore == Nothing then []
              else [ D.p [ DA.klass_ "roll" ] [ text_ (rollLine e.reRoll e.reRollMore) ] ]
            )
      )
    where
    isCredit = entryKindName e.reKind == "Credit"

  -- In the composer each item can take the focus, by a tap or the Tab key,
  -- which is what shows its pin and exclude buttons where there is no
  -- pointer to hover with. A snapshot's preview has no buttons to show.
  reachable :: forall r. Array (Poll (Attribute (tabindex :: String | r)))
  reachable = case controls of
    Nothing -> []
    Just _ -> [ DA.tabindex_ "0" ]

  -- Score and pin or exclude buttons. They are part of the composer, not of
  -- the document, and are absent when the preview shows a snapshot.
  tools item pinned score = case controls of
    Nothing -> D.span_ []
    Just c ->
      D.span [ DA.klass_ "tools" ]
        [ D.span [ DA.klass_ "muted" ] [ text_ ("score " <> show score <> " ") ]
        , if pinned then smallButton "Unpin" (c.set item Nothing) else smallButton "Pin" (c.set item (Just Pinned))
        , smallButton "Exclude" (c.set item (Just Excluded))
        ]

-- The document's style sheet as custom properties. The values are the
-- backend's; nothing here chooses a colour or a font. A font named by the
-- sheet is tried first and the layout's own font is the fallback, the same
-- order the Typst templates use.
sheetStyle :: StyleSheet -> String
sheetStyle sheet =
  joinWith ";"
    ( [ "--doc-accent:" <> sheet.sheetAccent
      , "--doc-scale:" <> show sheet.sheetScale
      , "max-width:" <> show (sheet.sheetPageWidth * 3.78) <> "px"
      ]
        <> maybe [] (\f -> [ "--doc-body:'" <> f <> "'," <> generic f ]) sheet.sheetBodyFont
        <> maybe [] (\f -> [ "--doc-head:'" <> f <> "'," <> generic f ]) sheet.sheetHeadFont
    )
  where
  generic f = if f == "Inter" then "var(--sans)" else "var(--serif)"
