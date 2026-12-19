// ATS plain. One column, no tables, no grids, no images. Every piece of
// text is real, selectable text in reading order, which is what an
// applicant tracking system extracts.
//
// The backend writes the ResolvedDocument next to this file as
// document.json. Text from it is only ever passed as strings, never
// evaluated as markup.

#let doc = json("document.json")
#let who = doc.rdIdentity

#set document(title: who.identityName, author: who.identityName)
#set page(paper: "us-letter", margin: (x: 0.9in, y: 0.8in))
#set text(font: "Libertinus Serif", size: 10.5pt, lang: "en")
#set par(justify: false, leading: 0.62em)

#let months = ("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
#let month(ym) = months.at(ym.ymMonth - 1) + " " + str(ym.ymYear)
#let dates(d) = {
  if d.tag == "Undated" { "" }
  else if d.rangeEnd.tag == "Present" { month(d.rangeStart) + " to Present" }
  else if d.rangeEnd.contents == d.rangeStart { month(d.rangeStart) }
  else { month(d.rangeStart) + " to " + month(d.rangeEnd.contents) }
}

#let section-heading(title) = block(
  above: 1.5em,
  below: 0.8em,
  text(size: 11pt, weight: "bold", upper(title)),
)

#text(size: 18pt, weight: "bold", who.identityName)

#if who.identityContacts.len() > 0 {
  block(above: 0.7em, who.identityContacts.map(c => c.contactValue).join(" | "))
}

#for s in doc.rdSections {
  section-heading(s.rsHeading)
  if s.rsBody.tag == "EntriesBody" {
    for e in s.rsBody.contents {
      block(above: 0.9em, below: 0.9em, {
        let title = e.reTitle
        if e.reOrganisation != none { title = title + ", " + e.reOrganisation }
        text(weight: "bold", title)
        let facts = (dates(e.reDates), e.reLocation).filter(x => x != none and x != "")
        if facts.len() > 0 {
          linebreak()
          facts.join(" | ")
        }
        if e.reUrl != none {
          linebreak()
          e.reUrl
        }
        if e.reDescription != none {
          parbreak()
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
