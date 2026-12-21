// Helpers every template imports. The backend copies this file beside the
// template's main.typ before it compiles.
//
// The backend writes the ResolvedDocument as document.json. Text from it
// is only ever passed as strings, never evaluated as markup, so nothing
// typed into the library can be read as Typst code.

#let doc = json("document.json")
#let who = doc.rdIdentity
#let is-letter = doc.rdKind == "CoverLetter"

// The profile's style, worked out by the backend (Domain.Sheet). A
// document resolved before styles existed has none and gets the defaults,
// which are how documents looked then.
#let sheet = {
  let given = doc.at("rdStyle", default: none)
  if given == none {
    (sheetPaper: "us-letter", sheetScale: 1.0, sheetAccent: "#111111", sheetBodyFont: none, sheetHeadFont: none)
  } else { given }
}
#let accent = rgb(sheet.sheetAccent)
#let scale = sheet.sheetScale
#let paper = sheet.sheetPaper

// The font to use: the style's choice when it makes one, otherwise the
// template's own. Libertinus Serif is built into Typst and comes last, so
// a font that is not installed changes the look and never stops the PDF.
#let body-font(own) = {
  let chosen = sheet.sheetBodyFont
  if chosen == none { (own, "Libertinus Serif") } else { (chosen, own, "Libertinus Serif") }
}
#let head-font(own) = {
  let chosen = sheet.sheetHeadFont
  if chosen == none { (own, "Libertinus Serif") } else { (chosen, own, "Libertinus Serif") }
}

// The user's own address as the lines to print. Empty when it is hidden.
#let address = {
  let given = doc.at("rdAddress", default: none)
  if given == none { () } else { given }
}
// Contact values and the address, each one item.
#let contacts = who.identityContacts.map(c => c.contactValue) + if address.len() > 0 { (address.join(", "),) } else { () }

#let months = ("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
// A date with no month is a year-only date and prints as the year.
#let month(ym) = if ym.ymMonth == none { str(ym.ymYear) } else { months.at(ym.ymMonth - 1) + " " + str(ym.ymYear) }
#let legacy-dates(d) = {
  if d.tag == "Undated" { "" }
  else if d.rangeEnd.tag == "Present" { month(d.rangeStart) + " to Present" }
  else if d.rangeEnd.contents == d.rangeStart { month(d.rangeStart) }
  else { month(d.rangeStart) + " to " + month(d.rangeEnd.contents) }
}
// An entry's dates as text. The backend writes them in the profile's date
// style; a document from before date styles has only the dates.
#let dates(e) = {
  let written = e.at("reDateText", default: none)
  if written == none { legacy-dates(e.reDates) } else { written }
}

// The entries a roll lists under an entry, as one line.
// What the roll says about the entries it had no room for, "and 109
// more", comes last. A document from before overflow has none.
#let roll-more(e) = e.at("reRollMore", default: none)
#let has-roll(e) = e.reRoll.len() > 0 or roll-more(e) != none
#let roll-line(e) = {
  let listed = e.reRoll.map(i => if i.riYears == "" { i.riTitle } else { i.riTitle + " (" + i.riYears + ")" })
  let more = roll-more(e)
  (listed + if more == none { () } else { (more,) }).join(", ")
}

// What a section says about the items it had no room for: "and 12 more".
#let more-line(s, small) = {
  let more = s.at("rsMore", default: none)
  if more != none {
    block(above: 0.6em, below: 0.6em, text(size: small, style: "italic", more))
  }
}

// "Title, Organisation" as two strings.
#let role-of(r) = (r.refTitle, r.refOrganisation).filter(x => x != none)
#let reference-contact(r) = (r.refEmail, r.refPhone).filter(x => x != none)

// A cover letter addressed to someone gets the date and the recipient
// above its paragraphs. A resume never shows the recipient.
#let letter-head(above) = {
  let r = doc.rdRecipient
  if is-letter and r != none {
    let parts = r.recipientDate.split("-").map(int)
    let day = datetime(year: parts.at(0), month: parts.at(1), day: parts.at(2))
    let lines = doc.at("rdRecipientAddress", default: none)
    block(above: above, {
      day.display("[month repr:long] [day padding:none], [year]")
      parbreak()
      if r.recipientContact != none {
        r.recipientContact
        linebreak()
      }
      r.recipientCompany
      if lines != none {
        for l in lines {
          linebreak()
          l
        }
      }
      parbreak()
      "Re: " + r.recipientRole
    })
  }
}

// The sections whose body is of one of the given kinds, and the rest.
#let sections-of(kinds) = doc.rdSections.filter(s => kinds.contains(s.rsBody.tag))
#let sections-not(kinds) = doc.rdSections.filter(s => not kinds.contains(s.rsBody.tag))

// A skills line: the group in bold, then the skills.
#let skill-line(l) = {
  if l.slGroup != none { text(weight: "bold", l.slGroup + ": ") }
  l.slSkills.map(k => k.skName).join(", ")
}

// A reference as a block of lines.
#let reference(r, small) = {
  text(weight: "bold", r.refName)
  let role = role-of(r)
  if role.len() > 0 { [, ] + role.join(", ") }
  linebreak()
  r.refRelationship
  if r.refWorkedOn.len() > 0 {
    linebreak()
    text(size: small, "Worked together on " + r.refWorkedOn.join(", "))
  }
  let contact = reference-contact(r)
  if contact.len() > 0 {
    linebreak()
    contact.join(" | ")
  }
}

// The body of a section that is not a list of entries. Templates draw
// entries themselves, because entries are where they differ.
#let plain-body(s, small) = {
  if s.rsBody.tag == "SkillsBody" {
    for l in s.rsBody.contents {
      block(above: 0.5em, below: 0.5em, skill-line(l))
    }
  } else if s.rsBody.tag == "ReferencesBody" {
    for r in s.rsBody.contents {
      block(above: 0.9em, below: 0.9em, reference(r, small))
    }
  } else if s.rsBody.tag == "ParagraphsBody" {
    for p in s.rsBody.contents {
      par(p.rpText.resolvedText)
      v(0.5em)
    }
  }
}
