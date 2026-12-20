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
// A date with no month is a year-only date and prints as the year.
#let month(ym) = if ym.ymMonth == none { str(ym.ymYear) } else { months.at(ym.ymMonth - 1) + " " + str(ym.ymYear) }
// The entries a roll lists under an entry, as one line.
#let roll-line(items) = items.map(i => if i.riYears == "" { i.riTitle } else { i.riTitle + " (" + i.riYears + ")" }).join(", ")
#let dates(d) = {
  if d.tag == "Undated" { "" }
  else if d.rangeEnd.tag == "Present" { month(d.rangeStart) + " to Present" }
  else if d.rangeEnd.contents == d.rangeStart { month(d.rangeStart) }
  else { month(d.rangeStart) + " to " + month(d.rangeEnd.contents) }
}

// A cover letter addressed to someone gets the date and the recipient
// above its paragraphs. A resume never shows the recipient.
#let letter-head(doc, above) = {
  let r = doc.rdRecipient
  if doc.rdKind == "CoverLetter" and r != none {
    let parts = r.recipientDate.split("-").map(int)
    let day = datetime(year: parts.at(0), month: parts.at(1), day: parts.at(2))
    block(above: above, {
      day.display("[month repr:long] [day padding:none], [year]")
      parbreak()
      if r.recipientContact != none {
        r.recipientContact
        linebreak()
      }
      r.recipientCompany
      parbreak()
      "Re: " + r.recipientRole
    })
  }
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

#letter-head(doc, 1.8em)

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
        if e.reRoll.len() > 0 {
          parbreak()
          text(size: 9.5pt, roll-line(e.reRoll))
        }
      })
    }
  } else if s.rsBody.tag == "SkillsBody" {
    for l in s.rsBody.contents {
      block(above: 0.5em, below: 0.5em, {
        if l.slGroup != none { text(weight: "bold", l.slGroup + ": ") }
        l.slSkills.map(k => k.skName).join(", ")
      })
    }
  } else if s.rsBody.tag == "ReferencesBody" {
    for r in s.rsBody.contents {
      block(above: 0.9em, below: 0.9em, {
        text(weight: "bold", r.refName)
        let role = (r.refTitle, r.refOrganisation).filter(x => x != none)
        if role.len() > 0 { [, ] + role.join(", ") }
        linebreak()
        r.refRelationship
        if r.refWorkedOn.len() > 0 {
          linebreak()
          text(size: 9.5pt, "Worked together on " + r.refWorkedOn.join(", "))
        }
        let contact = (r.refEmail, r.refPhone).filter(x => x != none)
        if contact.len() > 0 {
          linebreak()
          contact.join(" | ")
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
