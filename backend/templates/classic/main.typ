// Classic. A two-part header and right-aligned dates, laid out with grids.
// The grids make the reading order less certain for text extraction, so
// this template is not marked ATS-safe.

#let doc = json("document.json")
#let who = doc.rdIdentity

#set document(title: who.identityName, author: who.identityName)
#set page(paper: "us-letter", margin: (x: 0.85in, y: 0.75in))
#set text(font: "Libertinus Serif", size: 10.5pt, lang: "en")
#set par(justify: true, leading: 0.62em)

#let months = ("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
#let month(ym) = months.at(ym.ymMonth - 1) + " " + str(ym.ymYear)
#let dates(d) = {
  if d.tag == "Undated" { "" }
  else if d.rangeEnd.tag == "Present" { month(d.rangeStart) + " to Present" }
  else if d.rangeEnd.contents == d.rangeStart { month(d.rangeStart) }
  else { month(d.rangeStart) + " to " + month(d.rangeEnd.contents) }
}

#let section-heading(title) = block(above: 1.5em, below: 0.9em, {
  text(size: 10pt, weight: "bold", tracking: 0.08em, upper(title))
  v(-0.55em)
  line(length: 100%, stroke: 0.5pt)
})

#grid(
  columns: (1fr, auto),
  align: (left + bottom, right + bottom),
  text(size: 22pt, weight: "bold", who.identityName),
  text(size: 9.5pt, who.identityContacts.map(c => c.contactValue).join(linebreak())),
)

#for s in doc.rdSections {
  section-heading(s.rsHeading)
  if s.rsBody.tag == "EntriesBody" {
    for e in s.rsBody.contents {
      block(above: 0.9em, below: 0.9em, {
        let title = text(weight: "bold", e.reTitle)
        if e.reOrganisation != none { title = title + ", " + e.reOrganisation }
        if e.reLocation != none { title = title + text(style: "italic", " (" + e.reLocation + ")") }
        grid(columns: (1fr, auto), column-gutter: 1em, title, text(size: 9.5pt, dates(e.reDates)))
        if e.reUrl != none {
          text(size: 9pt, e.reUrl)
          linebreak()
        }
        if e.reDescription != none {
          e.reDescription.resolvedText
        }
        if e.reBullets.len() > 0 {
          list(..e.reBullets.map(b => b.rbText.resolvedText))
        }
      })
    }
  } else {
    for p in s.rsBody.contents {
      par(p.rpText.resolvedText)
      v(0.5em)
    }
  }
}
