// Modern. Sans-serif, the name and the section headings in the accent
// colour, dates set to the right in a quieter grey. Dates sit in a grid,
// so this template is not marked ATS-safe.

#import "lib.typ": *

#set document(title: who.identityName, author: who.identityName)
#set page(paper: paper, margin: (x: 0.8in, y: 0.7in))
#set text(font: body-font("Inter"), size: 9.6pt * scale, lang: "en", fill: rgb("#1c1c1c"))
#set par(justify: false, leading: 0.66em)
#set list(marker: text(fill: accent, sym.bullet), indent: 0.2em, body-indent: 0.6em)

#let small = 8.6pt * scale
#let quiet = rgb("#5a5f66")

#let section-heading(title) = block(above: 1.7em, below: 0.85em, {
  grid(
    columns: (auto, 1fr),
    column-gutter: 0.7em,
    align: horizon,
    text(font: head-font("Inter"), size: 9pt * scale, weight: "bold", tracking: 0.1em, fill: accent, upper(title)),
    line(length: 100%, stroke: 0.6pt + accent.lighten(55%)),
  )
})

#text(font: head-font("Inter"), size: 24pt * scale, weight: "bold", fill: accent, tracking: -0.01em, who.identityName)

#if contacts.len() > 0 {
  block(above: 0.8em, text(size: small, fill: quiet, contacts.join([#h(0.6em)#text(fill: accent.lighten(40%), sym.bullet)#h(0.6em)])))
}

#letter-head(2em)

#for s in doc.rdSections {
  section-heading(s.rsHeading)
  if s.rsBody.tag == "EntriesBody" {
    for e in s.rsBody.contents {
      block(above: 1em, below: 1em, {
        grid(
          columns: (1fr, auto),
          column-gutter: 1em,
          {
            text(weight: "semibold", e.reTitle)
            if e.reOrganisation != none { text(fill: quiet, [#h(0.45em)] + e.reOrganisation) }
          },
          text(size: small, fill: quiet, dates(e)),
        )
        let line = (e.reLocation, e.reUrl).filter(x => x != none)
        if line.len() > 0 {
          v(-0.35em)
          text(size: small, fill: quiet, line.join("  |  "))
        }
        if e.reDescription != none {
          v(-0.1em)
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
