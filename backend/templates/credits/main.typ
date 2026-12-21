// Credits. A crew resume in the form the film and television trade reads:
// the name centred, and every Credit entry as one row of a list, title on
// the left, company in the middle, year on the right. Entries of other
// kinds print in full, as in the classic template. The rows are a table,
// so this template is not marked ATS-safe.

#import "lib.typ": *

#set document(title: who.identityName, author: who.identityName)
#set page(paper: paper, margin: (x: 0.8in, y: 0.7in))
#set text(font: body-font("Inter"), size: 9.6pt * scale, lang: "en")
#set par(justify: false, leading: 0.62em)

#let small = 8.6pt * scale
#let quiet = rgb("#555b63")

#let section-heading(title) = block(above: 1.6em, below: 0.8em, align(center, {
  text(font: head-font("Inter"), size: 9.5pt * scale, weight: "bold", tracking: 0.16em, fill: accent, upper(title))
  v(-0.55em)
  line(length: 100%, stroke: 0.5pt + accent)
}))

#align(center, {
  text(font: head-font("Inter"), size: 23pt * scale, weight: "bold", tracking: 0.04em, fill: accent, upper(who.identityName))
  if contacts.len() > 0 {
    v(-0.2em)
    text(size: small, fill: quiet, contacts.join([#h(0.6em)|#h(0.6em)]))
  }
})

// One row per credit. A credit's description and bullets are not printed
// in a row; the title, the company, the place and the dates are.
#let credit-rows(entries) = table(
  columns: (1fr, 1fr, auto),
  stroke: none,
  inset: (x: 0pt, y: 0.34em),
  column-gutter: 1.2em,
  align: (left, left, right),
  ..entries.map(e => (
    text(weight: "semibold", e.reTitle),
    text(fill: quiet, (e.reOrganisation, e.reLocation).filter(x => x != none).join(", ")),
    text(size: small, dates(e)),
  )).flatten(),
)

#let full-entry(e) = block(above: 0.95em, below: 0.95em, {
  grid(
    columns: (1fr, auto),
    column-gutter: 1em,
    {
      text(weight: "semibold", e.reTitle)
      if e.reOrganisation != none { [, ] + e.reOrganisation }
      if e.reLocation != none { text(fill: quiet, " (" + e.reLocation + ")") }
    },
    text(size: small, dates(e)),
  )
  if e.reUrl != none {
    text(size: small, fill: quiet, e.reUrl)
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

#for s in doc.rdSections {
  section-heading(s.rsHeading)
  if s.rsBody.tag == "EntriesBody" {
    let credits = s.rsBody.contents.filter(e => e.reKind == "Credit")
    let others = s.rsBody.contents.filter(e => e.reKind != "Credit")
    for e in others { full-entry(e) }
    if credits.len() > 0 { credit-rows(credits) }
  } else {
    plain-body(s, small)
  }
  more-line(s, small)
}
