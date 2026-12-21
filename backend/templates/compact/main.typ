// Compact. One dense column made to fit a long history on one page. There
// are no grids and no tables: each entry's dates follow its title on the
// same line of text, so the reading order is the printed order and this
// template is marked ATS-safe.

#import "lib.typ": *

#set document(title: who.identityName, author: who.identityName)
#set page(paper: paper, margin: (x: 0.6in, y: 0.55in))
#set text(font: body-font("Source Serif 4"), size: 9pt * scale, lang: "en")
#set par(justify: false, leading: 0.52em)
#set list(indent: 0.3em, body-indent: 0.45em, spacing: 0.45em)

#let small = 8.2pt * scale

#let section-heading(title) = block(
  above: 1.05em,
  below: 0.5em,
  text(font: head-font("Source Serif 4"), size: 9.2pt * scale, weight: "bold", tracking: 0.06em, fill: accent, upper(title)),
)

#text(font: head-font("Source Serif 4"), size: 15pt * scale, weight: "bold", fill: accent, who.identityName)
#if contacts.len() > 0 {
  h(0.8em)
  text(size: small, contacts.join(" | "))
}

#letter-head(1.2em)

#for s in doc.rdSections {
  section-heading(s.rsHeading)
  if s.rsBody.tag == "EntriesBody" {
    for e in s.rsBody.contents {
      block(above: 0.55em, below: 0.55em, {
        text(weight: "bold", e.reTitle)
        if e.reOrganisation != none { [, ] + e.reOrganisation }
        let line = (dates(e), e.reLocation).filter(x => x != none and x != "")
        if line.len() > 0 { text(size: small, " (" + line.join(", ") + ")") }
        if e.reUrl != none { text(size: small, " " + e.reUrl) }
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
      })
    }
  } else {
    plain-body(s, small)
  }
  more-line(s, small)
}
