// Sidebar. Two columns: a tinted column on the left holds the name, the
// contact details, the skills and the references; the wider column on the
// right holds every other section. Two columns of text confuse text
// extraction, so this template is not marked ATS-safe.

#import "lib.typ": *

#let side-width = 2.35in
#let tint = accent.lighten(90%)

#set document(title: who.identityName, author: who.identityName)
#set page(
  paper: paper,
  margin: (left: 0in, right: 0.65in, y: 0.6in),
  background: place(left + top, rect(width: side-width, height: 100%, fill: tint)),
)
#set text(font: body-font("Inter"), size: 9.3pt * scale, lang: "en", fill: rgb("#1c1c1c"))
#set par(justify: false, leading: 0.64em)
#set list(marker: text(fill: accent, sym.bullet), indent: 0.1em, body-indent: 0.55em)

#let small = 8.3pt * scale
#let quiet = rgb("#555b63")

#let side-heading(title) = block(
  above: 1.6em,
  below: 0.7em,
  text(font: head-font("Inter"), size: 8.4pt * scale, weight: "bold", tracking: 0.11em, fill: accent, upper(title)),
)

#let main-heading(title) = block(above: 1.5em, below: 0.8em, {
  text(font: head-font("Inter"), size: 10.5pt * scale, weight: "bold", tracking: 0.04em, fill: accent, upper(title))
  v(-0.6em)
  line(length: 100%, stroke: 0.6pt + accent.lighten(50%))
})

#let side-kinds = ("SkillsBody", "ReferencesBody")

#grid(
  columns: (side-width, 1fr),
  column-gutter: 0.45in,
  // The left column.
  pad(left: 0.45in, right: 0.3in, {
    text(font: head-font("Inter"), size: 19pt * scale, weight: "bold", fill: accent, who.identityName)
    if contacts.len() > 0 {
      side-heading("Contact")
      for c in who.identityContacts {
        block(above: 0.55em, below: 0.55em, {
          text(size: 7.6pt * scale, fill: quiet, upper(c.contactLabel))
          linebreak()
          text(size: small, c.contactValue)
        })
      }
      if address.len() > 0 {
        block(above: 0.55em, below: 0.55em, {
          text(size: 7.6pt * scale, fill: quiet, "ADDRESS")
          linebreak()
          text(size: small, address.join(linebreak()))
        })
      }
    }
    for s in sections-of(side-kinds) {
      side-heading(s.rsHeading)
      if s.rsBody.tag == "SkillsBody" {
        for l in s.rsBody.contents {
          block(above: 0.6em, below: 0.6em, {
            if l.slGroup != none {
              text(size: small, weight: "semibold", l.slGroup)
              linebreak()
            }
            text(size: small, l.slSkills.map(k => k.skName).join(", "))
          })
        }
      } else {
        for r in s.rsBody.contents {
          block(above: 0.8em, below: 0.8em, text(size: small, reference(r, small)))
        }
      }
      more-line(s, small)
    }
  }),
  // The right column.
  {
    for s in sections-not(side-kinds) {
      main-heading(s.rsHeading)
      if s.rsBody.tag == "EntriesBody" {
        for e in s.rsBody.contents {
          block(above: 0.95em, below: 0.95em, {
            text(weight: "semibold", e.reTitle)
            if e.reOrganisation != none { text(fill: quiet, [#h(0.4em)] + e.reOrganisation) }
            linebreak()
            let line = (dates(e), e.reLocation, e.reUrl).filter(x => x != none and x != "")
            if line.len() > 0 {
              text(size: small, fill: quiet, line.join("  |  "))
              linebreak()
            }
            if e.reDescription != none {
              e.reDescription.resolvedText
            }
            if e.reBullets.len() > 0 {
              list(..e.reBullets.map(b => b.rbText.resolvedText))
            }
            if has-roll(e) {
              parbreak()
              text(size: small, fill: quiet, roll-line(e))
            }
          })
        }
      } else {
        plain-body(s, small)
      }
      more-line(s, small)
    }
  },
)
