// Academic. A curriculum vitae in the long form: dates in a column on the
// left, everything else beside them, and a footer with the name and the
// page number because a CV runs to several pages. The date column is a
// grid, so this template is not marked ATS-safe.

#import "lib.typ": *

#set document(title: who.identityName + ", curriculum vitae", author: who.identityName)
#set page(
  paper: paper,
  margin: (x: 0.95in, top: 0.85in, bottom: 0.95in),
  footer: context {
    set text(size: 8.5pt * scale, fill: rgb("#555555"))
    grid(
      columns: (1fr, auto),
      who.identityName,
      [Page #counter(page).display() of #counter(page).final().first()],
    )
  },
)
#set text(font: body-font("Source Serif 4"), size: 10.2pt * scale, lang: "en")
#set par(justify: true, leading: 0.64em)

#let small = 9.2pt * scale
#let date-column = 1.15in

#let section-heading(title) = block(above: 1.7em, below: 0.9em, {
  text(font: head-font("Source Serif 4"), size: 12pt * scale, weight: "bold", fill: accent, title)
  v(-0.6em)
  line(length: 100%, stroke: 0.4pt + accent)
})

#align(center, {
  text(font: head-font("Source Serif 4"), size: 20pt * scale, weight: "bold", fill: accent, who.identityName)
  if contacts.len() > 0 {
    v(-0.3em)
    text(size: small, contacts.join([#h(0.5em)|#h(0.5em)]))
  }
})

#for s in doc.rdSections {
  section-heading(s.rsHeading)
  if s.rsBody.tag == "EntriesBody" {
    for e in s.rsBody.contents {
      block(above: 0.85em, below: 0.85em, grid(
        columns: (date-column, 1fr),
        column-gutter: 0.8em,
        text(size: small, dates(e)),
        {
          text(weight: "bold", e.reTitle)
          if e.reOrganisation != none { [, ] + text(style: "italic", e.reOrganisation) }
          if e.reLocation != none { [, ] + e.reLocation }
          if e.reUrl != none {
            linebreak()
            text(size: small, e.reUrl)
          }
          if e.reDescription != none {
            linebreak()
            e.reDescription.resolvedText
          }
          if e.reBullets.len() > 0 {
            list(..e.reBullets.map(b => b.rbText.resolvedText))
          }
          if has-roll(e) {
            parbreak()
            text(size: small, roll-line(e))
          }
        },
      ))
    }
  } else {
    plain-body(s, small)
  }
  more-line(s, small)
}
