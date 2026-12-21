// ATS plain. One column, no tables, no grids, no images. Every piece of
// text is real, selectable text in reading order, which is what an
// applicant tracking system extracts.

#import "lib.typ": *

#set document(title: who.identityName, author: who.identityName)
#set page(paper: paper, margin: (x: 0.9in, y: 0.8in))
#set text(font: body-font("Libertinus Serif"), size: 10.5pt * scale, lang: "en")
#set par(justify: false, leading: 0.62em)

#let small = 9.5pt * scale

#let section-heading(title) = block(
  above: 1.5em,
  below: 0.8em,
  text(font: head-font("Libertinus Serif"), size: 11pt * scale, weight: "bold", fill: accent, upper(title)),
)

#text(font: head-font("Libertinus Serif"), size: 18pt * scale, weight: "bold", fill: accent, who.identityName)

#if contacts.len() > 0 {
  block(above: 0.7em, contacts.join(" | "))
}

#letter-head(1.6em)

#for s in doc.rdSections {
  section-heading(s.rsHeading)
  if s.rsBody.tag == "EntriesBody" {
    for e in s.rsBody.contents {
      block(above: 0.9em, below: 0.9em, {
        let title = e.reTitle
        if e.reOrganisation != none { title = title + ", " + e.reOrganisation }
        text(weight: "bold", title)
        linebreak()
        let line = (dates(e), e.reLocation, e.reUrl).filter(x => x != none and x != "")
        if line.len() > 0 {
          line.join(" | ")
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
          roll-line(e)
        }
      })
    }
  } else {
    plain-body(s, small)
  }
  more-line(s, small)
}
