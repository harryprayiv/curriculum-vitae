// Classic. A two-part header and right-aligned dates, laid out with grids.
// The grids make the reading order less certain for text extraction, so
// this template is not marked ATS-safe.

#import "lib.typ": *

#set document(title: who.identityName, author: who.identityName)
#set page(paper: paper, margin: (x: 0.85in, y: 0.75in))
#set text(font: body-font("Libertinus Serif"), size: 10.5pt * scale, lang: "en")
#set par(justify: true, leading: 0.62em)

#let small = 9.5pt * scale

#let section-heading(title) = block(above: 1.5em, below: 0.9em, {
  text(font: head-font("Libertinus Serif"), size: 10pt * scale, weight: "bold", tracking: 0.08em, fill: accent, upper(title))
  v(-0.55em)
  line(length: 100%, stroke: 0.5pt + accent)
})

#grid(
  columns: (1fr, auto),
  align: (left + bottom, right + bottom),
  text(font: head-font("Libertinus Serif"), size: 22pt * scale, weight: "bold", fill: accent, who.identityName),
  text(size: small, contacts.join(linebreak())),
)

#letter-head(1.8em)

#for s in doc.rdSections {
  section-heading(s.rsHeading)
  if s.rsBody.tag == "EntriesBody" {
    for e in s.rsBody.contents {
      block(above: 0.9em, below: 0.9em, {
        let title = text(weight: "bold", e.reTitle)
        if e.reOrganisation != none { title = title + ", " + e.reOrganisation }
        if e.reLocation != none { title = title + text(style: "italic", " (" + e.reLocation + ")") }
        grid(columns: (1fr, auto), column-gutter: 1em, title, text(size: small, dates(e)))
        if e.reUrl != none {
          text(size: 9pt * scale, e.reUrl)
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
          text(size: small, roll-line(e))
        }
      })
    }
  } else {
    plain-body(s, small)
  }
  more-line(s, small)
}
