# curriculum-vitae

A single-user, self-hosted resume and CV builder. You keep one library of jobs, degrees, projects, credits and cover letter paragraphs, each tagged and each with a text per audience register. A document is resolved from the library by a Profile (which sections, in which order, each with a tag query) and a Target (weighted tags, a preferred register and a fallback chain). Change the Target and the items, their order and their wording change with it.

The specification is `.inference/curriculum-vitae.allium`. It is the source of truth; the Decisions section at its end lists every choice made where the brief was silent.

## What version 2 added

- **Places.** An entry, your own address and a cover letter's recipient can each hold a structured place: city, region, country, street, postcode and coordinates. A place box searches as you type and every part can be corrected by hand.
- **Date pickers.** Every date box has a calendar beside it. Entry dates pick a month or a year alone; letter, application, reference and work log dates pick a day. Typing the date still works.
- **Styles.** A profile carries a style: paper (US Letter or A4), density, one of eight accent colours, fonts, how places are written ("Boston, MA" or with the country) and how dates are written ("Mar 2020", "March 2020", "03/2020" or the year alone).
- **Templates.** Seven instead of two: ATS plain, Compact, Classic, Modern, Sidebar, Academic CV and Credits (film and TV crew, one row per credit). ATS plain and Compact are ATS-safe.
- **Formats.** A published snapshot downloads as PDF, Word (.docx), OpenDocument (.odt), RTF, plain text, Markdown, HTML, LaTeX and JSON Resume.
- **The editor's look.** A navigation column, a light and a dark theme, and a preview that shows the template's layout, the accent colour and the fonts.

Version 2.1 made the place search local, added the count of left-out items, the conversion of old location texts, the Day and Night buttons, and Word and plain text downloads on the share page. Each has a section below.

Version 2.2 added the Why page, which says why an item is or is not printed. It has a section below. It stores nothing new, so a database from 2.0 or 2.1 opens unchanged.

Version 2.3 explains skills and references on the Why page, shows the page count in the composer with a warning when a resume passes one page, adds a switch on the list under a job that leaves the years out, and keeps the composer's profile, target and section switches across a reload. The page count typesets the draft with Typst each time the preview changes; here that took under a tenth of a second. The composer's choice is kept in the browser's storage, per browser. A database from 2.0, 2.1 or 2.2 opens unchanged.

A database made by version 1 opens unchanged. Nothing is migrated: every field version 2 added is optional, an entry with no place prints its location text as before, and a profile with no style prints as it did.

Licence: AGPL-3.0-only.

## Layout

- `curriculum-vitae.allium`: the specification.
- `backend/`: Haskell. Servant with servant-openapi3, hasql on PostgreSQL, effectful, katip, crem for the Application state machine, an append-only `domain_events` table. Pure rules are under `src/Domain`.
- `backend/templates/`: `templates.json`, one directory per Typst template, and `_shared/lib.typ`, which every template imports.
- `frontend/`: PureScript with Deku and Hyrule. Compiled by purs and bundled by esbuild. No npm and no Vite.
- `nix/`: the flake's build, the dev commands and the NixOS module.

## Run it for development

On winsmuth, from the repository root:

```fish
nix develop
cv-db-start
cv-frontend
cv-run
```

Then open http://127.0.0.1:8080. The share listener is on http://127.0.0.1:8081.

- `cv-db-start` creates a private PostgreSQL under `.dev/pg` the first time, listening on a Unix socket only, and creates the `curriculum_vitae` database.
- `cv-frontend` compiles the frontend with `purs-nix compile` and bundles it into `frontend/dist`. Run it again after changing PureScript.
- `cv-run` runs the backend with `cabal run`, serving `frontend/dist`. It creates `.dev/share-secret` the first time.
- `cv-test` runs the backend tests.
- `cv-db-stop` stops the database.
- `cv-backup` and `cv-restore` are described under Backups.

The first `nix develop` generates `flake.lock` and builds the Haskell dependencies. There is no `flake.lock` in this delivery because it could not be generated where this was written.

## Build the packages

```fish
nix build .#backend
nix build .#frontend
nix flake check
```

## Configuration

All through environment variables. Secrets are named by file.

| Variable | Default | Meaning |
| --- | --- | --- |
| `CV_DATABASE_URL` | `host=/run/postgresql dbname=curriculum_vitae` | libpq connection string |
| `CV_EDITOR_HOST` | `127.0.0.1` | address of the editor listener |
| `CV_EDITOR_PORT` | `8080` | |
| `CV_SHARE_HOST` | `127.0.0.1` | address of the share listener |
| `CV_SHARE_PORT` | `8081` | |
| `CV_SHARE_BASE_URL` | `http://localhost:8081` | how share links are reached from outside |
| `CV_SECRET_FILE` | `share-secret` | at least 32 bytes; signs share tokens |
| `CV_TYPST_BIN` | `typst` | the Typst binary |
| `CV_TEMPLATE_DIR` | `templates` | holds `templates.json` |
| `CV_STATIC_DIR` | `static` | the built frontend |
| `CV_GITHUB_TOKEN_FILE` | unset | optional; raises the GitHub rate limit |
| `CV_TMDB_KEY_FILE` | unset | needed only for the TMDb adapter |
| `CV_WORK_CALENDAR_URL_FILE` | unset | optional; a file holding the work calendar's published link |
| `CV_FONT_DIR` | unset | a directory of font files for Typst; the flake supplies Inter and Source Serif 4 |
| `CV_PANDOC_BIN` | `pandoc` | makes the docx, odt and rtf downloads |
| `CV_GAZETTEER_DIR` | unset | a directory holding `cities.tsv`, `countries.tsv` and `regions.tsv`; the place search answers from it with no request to anywhere |
| `CV_GEOCODER_URL` | unset | when set, the place search asks this Photon server over HTTP in place of the gazetteer |

## Security

The editor has no authentication. Bind it to a LAN address and open its port only on the LAN interface. The share listener is a separate server on its own port. Its route type holds two GET routes, the snapshot page and its PDF, both keyed by a signed token, so no editor operation is reachable through it.

## Place search

A place box lists cities, towns and villages as you type. It answers from a gazetteer on this machine and sends nothing anywhere.

- The gazetteer is about 235,000 places with more than 500 people, from [GeoNames](https://www.geonames.org) (CC BY 4.0). The Nix build fetches the data once by hash and turns it into three tab-separated files in the Nix store; `CV_GAZETTEER_DIR` names their directory, and `cv-run` and the NixOS module set it. The backend reads them into memory at start, which adds about 170 MB to its memory.
- Type a name, then narrow it with a state, a region or a country: `boston ma`, `boston uk`, `montreal`, `milton, massachusetts`. Accents are optional.
- It knows places, not streets. A street, a postcode or a venue's name is typed into the boxes under "Street, postcode and the rest" once the city is chosen. "Enter by hand" skips the search.
- Region names are known for the United States, Canada and the United Kingdom. A city elsewhere is found with its country and no region; type the region in.
- A Photon server can be used instead, and only if you name one: write its address into `.dev/geocoder-url`, or set `services.curriculum-vitae.geocoderUrl`. What you type in a place box is then sent to that server. With neither set, no place search request leaves the machine.

### Converting old location texts

When entries have a location as text and no place, the Entries page shows how many and a button, "Convert location texts to places". It groups those entries by their text, looks each text up in the gazetteer, and shows the matches. A text with exactly one match is chosen already; a text with several is left for you to choose; a text with none is left alone. "Convert the chosen texts" gives every entry of each chosen group its place in one step. The location text stays on the entry.

## What reaches the network

The editor page loads nothing from outside, and the backend makes no request on its own. Dates and times come from the clock of the machine and of the browser. Fonts and the gazetteer are files in the Nix store. The backend makes an outside request only when you ask for one of these:

- an import from GitHub or TMDb on the Import page;
- "Sync" on the Work log page, when a calendar link is configured;
- the place search, only when a Photon server is configured.

## Day and night

The navigation column has three buttons: Auto, Day and Night. Auto follows the system's light or dark setting. The choice is kept in the browser's local storage, so each browser has its own. The preview is a light sheet in both, because that is what is printed.

## Fitting a section: counting what is left out

A list that has more items than room can end with a count of the rest.

- **Under an entry.** The list of other entries printed under an entry (the credits under a job) has "At most" and, beside it, "Count the entries left out". Ticked, the line ends "..., and 109 more". The words after the number can be changed, for example to "more credits". Under it, "Leave the years out, and list titles only" prints "Patriots Day, Ted 2, and 109 more" in place of "Patriots Day (2016), Ted 2 (2015), and 109 more".
- **A section.** Each section of entries or skills has the same tick box next to its maximum. Ticked, the section ends with a line of its own: "and 12 more credits".

The count is what the list would have shown with no limit, less what it shows. It does not count entries you excluded or entries printed in full elsewhere in the document.

## Why something is or is not printed

Open **Why** under Tools, or follow "Something missing? Ask why." in the composer. The page speaks about the document chosen in the composer: the same profile and target, with the same sections switched off or reordered.

A document has lists. Each section of the profile is a list, and so is the list of entries printed under a job. An item gets into a list by passing that list's checks, in order: the section is switched on, the item is a kind the list takes, it is not excluded, its tags meet the list's rule, it has enough work days, it is not already printed somewhere else in the document, and it ranks within the limit.

There are two ways to ask.

- **About one item.** Type part of its title under "Find an item" and click it. The page says whether the document prints it and shows one row for every list that could hold it. A row reads left to right: a filled dot is a check it passed, the large marked dot is the check that stopped it, a hollow dot was not reached. Under the picture each list has the same checks in words. For the tag rule it writes the rule out one line per part and marks the parts the item does not meet. For the limit it gives the item's rank, the order used, and the last item that did get in.
- **About one list.** Click a list under "Lists in this document", or a row of the item picture. The page shows the list's settings in words and a flow picture: everything that could be in the list enters on the left, each check that stops something sends a ribbon off to a box naming the check, and what reaches the right is printed. Below the picture, each check lists the items it stopped. Click any of them to ask about that item.

For a credit that should be under a job and is not, find the credit, read the row for "List under: (the job)", and open that list to see what took its place.

The page changes nothing. The backend works out every answer and reads what is printed from the same resolver that makes the document, so an explanation cannot say something different from the preview. If the two ever disagreed the explanation would say so on the page; the backend tests run every item of their sample libraries through every list to check that they do not.

Skills and references work the same way. Find a tag or a person by name, or open the skills or references section. A skill has its own checks: its namespace is one the section lists, the rule admits it, the target does not weigh it below zero, something printed shows it (when the section asks for that), and it ranks within the limit. The page also names the printed entries that show the skill. A person must have agreed to be a reference, and the page names the printed entries you worked on together.

The pictures are drawn with [Hylograph](https://github.com/afcondon/purescript-hylograph-selection) (MIT and ISC), pinned in `flake.nix`. It is PureScript and brings no npm package.

## Styles, templates and fonts

A template decides the layout. A profile's style decides paper, density, accent colour, fonts, and how places and dates are written. The backend works the style out to a style sheet (colour, scale, font names) and puts it in the resolved document, so the Typst templates, the preview and the exports all read the same values.

Typst is run with system fonts ignored and `CV_FONT_DIR` as its font path, so a PDF is set in the same fonts on every machine with the same `flake.lock`. The flake copies Inter and Source Serif 4 from nixpkgs into that directory. Each template names its font and then Libertinus Serif, which is built into Typst: with the font directory missing a PDF is still made, in Libertinus Serif, and the backend logs that at start.

## Export formats

Each snapshot on the Snapshots page, and the snapshot just published on the Compose page, has a row of download links. Every format is made from the snapshot's stored document, so every file says what the PDF says.

| Format | Made by | Notes |
| --- | --- | --- |
| PDF | Typst, at publishing | the stored file; never rendered again |
| Word, OpenDocument, RTF | pandoc, from the HTML export | one column of headings, paragraphs and lists |
| Plain text | the backend | for the paste boxes of applicant tracking systems |
| Markdown | the backend | CommonMark; markup characters in your text are escaped |
| HTML | the backend | one page, no script, nothing loaded from anywhere |
| LaTeX | the backend | one `.tex` file for pdflatex, xelatex or lualatex |
| JSON Resume | the backend | the jsonresume.org schema; cover letter paragraphs and the lists under an entry have no place in it and are left out |

The editor serves all nine formats. The share page, which is what a person with a share link sees, offers three: PDF, Word and plain text.

## Deploy on NixOS

```nix
{
  inputs.curriculum-vitae.url = "path:/home/bismuth/git/curriculum-vitae";

  # in the host's modules:
  imports = [ inputs.curriculum-vitae.nixosModules.default ];

  services.curriculum-vitae = {
    enable = true;
    secretFile = config.sops.secrets."curriculum-vitae/share-secret".path;
    editor.host = "0.0.0.0";
    editor.openFirewallInterfaces = [ "enp3s0" ];
    share.baseUrl = "https://cv.example.org";
  };
}
```

The module creates the `curriculum-vitae` system user and a PostgreSQL database of the same name, reached over the Unix socket with peer authentication. The secret file must be readable by that user.

## How the data is stored

The library (entries, bullets, paragraphs, variants, tags, registers, profiles, targets, pins and exclusions, lint settings) is event-sourced. Every accepted command is one row of `domain_events`, which has rules that turn UPDATE and DELETE into no-ops. The current state is the fold of the log, held in memory and rebuilt at startup. Back up the database and you have everything, including the full history of every item.

Snapshots, share tokens, applications and import staging are ordinary tables. A snapshot row is never updated or deleted.

## Backups

A backup is a `pg_dump` custom-format archive of the whole database: the event log, snapshots with their PDFs, share tokens, applications and import staging. Before a dump is kept it is restored into a scratch database, that copy is dumped again, and the two must have the same content. A dump that fails this check is deleted and the command exits with an error. Dumps are written with mode 600 because they hold the contact details of the people you store.

A restore never overwrites anything. The dump is restored into a new database; only when that succeeds are the names swapped, in one transaction, and the database it replaced is kept as `<name>_before_<time>` until you drop it. A restore refuses to run while the backend is connected.

The share secret is not in the database and is not in a backup. Without the same secret, share links already handed out stop working; publish new ones.

### In development

`cv-backup DIRECTORY` backs up the dev database into DIRECTORY, which must already exist. It is never created by the command, so an unmounted NAS or disk is never written under. Write a directory into `.dev/backup-dir` to make it the default; `cv-run` then backs up at every start, and starts anyway with a warning if the backup fails. Each backup keeps the newest 30 dumps in the directory, or the number in `.dev/backup-keep`.

`cv-restore FILE` restores a dump into the dev database. Stop `cv-run` first.

`.dev` is ignored by git, so `git clean -xdf` deletes the database along with everything else in it. Keep the backup directory outside the repository.

A PostgreSQL data directory opens only with the major version that made it. When a flake update moves the dev shell to a new PostgreSQL major, `cv-db-start` stops without touching `.dev/pg` and prints the steps that carry the data across with `cv-backup` and `cv-restore`.

### On NixOS

The module backs up every day into `/var/backup/curriculum-vitae` and keeps the newest 30 dumps. The options are `services.curriculum-vitae.backup.enable`, `.directory`, `.startAt` and `.keep`. The timer is persistent, so a backup missed while the machine was off runs at the next boot.

On a machine whose root is wiped at boot, persist both the PostgreSQL data directory (`config.services.postgresql.dataDir`) and the backup directory. When `environment.persistence` from the impermanence module is in use and either one is not covered by it, the module adds a build warning.

To restore:

```fish
sudo systemctl stop curriculum-vitae
sudo -u postgres curriculum-vitae-restore /var/backup/curriculum-vitae/curriculum-vitae-20261220T170000Z.dump
sudo systemctl start curriculum-vitae
```

## Adding a template

Add a directory under `backend/templates` with a `main.typ` that starts with `#import "lib.typ": *`, add a row to `templates.json`, and give the row a `templateLayout` name. `lib.typ` is `backend/templates/_shared/lib.typ`; the backend copies it beside `main.typ` before compiling, so a template directory must not hold a file named `lib.typ` itself. It gives a template the document (`doc`), the style (`accent`, `scale`, `paper`, `body-font`, `head-font`), the contact lines, dates, rolls, the letter head, and the bodies of skills, references and paragraph sections. The frontend puts `layout-<name>` on the preview; style it in `frontend/static/app.css`. No Haskell or PureScript type changes.

`nix flake check` compiles every template against `backend/test/fixtures/sample-document.json`, so a template that does not compile fails the check.

## The wire format

The types that cross between backend and frontend are written by hand on both sides, under `backend/src/Types` and `frontend/src/Types`, with the same field names. `backend/test/Test/WireSpec.hs` pins the JSON of every sum type. If one of those expectations changes, the matching instance in `frontend/src/Types` has to change with it.
