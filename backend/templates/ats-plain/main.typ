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

#let section-heading(title) = block(
  above: 1.5em,
  below: 0.8em,
  text(size: 11pt, weight: "bold", upper(title)),
)

#text(size: 18pt, weight: "bold", who.identityName)

#if who.identityContacts.len() > 0 {
  block(above: 0.7em, who.identityContacts.map(c => c.contactValue).join(" | "))
}

#letter-head(doc, 1.6em)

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
