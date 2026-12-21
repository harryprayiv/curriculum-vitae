# curriculum-vitae

A single-user, self-hosted resume and CV builder. You keep one library of jobs, degrees, projects, credits and cover letter paragraphs, each tagged and each with a text per audience register. A document is resolved from the library by a Profile (which sections, in which order, each with a tag query) and a Target (weighted tags, a preferred register and a fallback chain). Change the Target and the items, their order and their wording change with it.

The specification is `.inference/curriculum-vitae.allium`. It is the source of truth; the Decisions section at its end lists every choice made where the brief was silent.

## What version 2 added

- **Places.** An entry, your own address and a cover letter's recipient can each hold a structured place: city, region, country, street, postcode and coordinates. A place box searches as you type and every part can be corrected by hand. See Place search below for what leaves the machine.
- **Date pickers.** Every date box has a calendar beside it. Entry dates pick a month or a year alone; letter, application, reference and work log dates pick a day. Typing the date still works.
- **Styles.** A profile carries a style: paper (US Letter or A4), density, one of eight accent colours, fonts, how places are written ("Boston, MA" or with the country) and how dates are written ("Mar 2020", "March 2020", "03/2020" or the year alone).
- **Templates.** Seven instead of two: ATS plain, Compact, Classic, Modern, Sidebar, Academic CV and Credits (film and TV crew, one row per credit). ATS plain and Compact are ATS-safe.
- **Formats.** A published snapshot downloads as PDF, Word (.docx), OpenDocument (.odt), RTF, plain text, Markdown, HTML, LaTeX and JSON Resume.
- **The editor's look.** A navigation column, a light and a dark theme that follow the system setting, and a preview that shows the template's layout, the accent colour and the fonts.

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
| `CV_GEOCODER_URL` | `https://photon.komoot.io` | the Photon server the place search asks; `off` switches the search off |

## Security

The editor has no authentication. Bind it to a LAN address and open its port only on the LAN interface. The share listener is a separate server on its own port. Its route type holds two GET routes, the snapshot page and its PDF, both keyed by a signed token, so no editor operation is reachable through it.

## Place search

A place box sends what you type to a geocoder and lists the places it finds. The geocoder is [Photon](https://github.com/komoot/photon) (Apache-2.0), which answers from OpenStreetMap data.

- The backend makes the request. The browser never contacts the geocoder, and the editor page loads nothing from outside.
- What you type into a place box is sent to the configured server, from this machine's address. By default that is the public server at photon.komoot.io, which is run by komoot and asks for fair use. A request goes out a third of a second after you stop typing, for texts of three characters or more, and each distinct text is asked once and remembered until the backend restarts.
- To switch the search off in development, write the word `off` into `.dev/geocoder-url`. To use another Photon server, write its address there instead, with no trailing slash. On NixOS the option is `services.curriculum-vitae.geocoderUrl`; `null` switches the search off.
- With the search off, or the server out of reach, "Enter by hand" in the place box takes every part of a place as typed.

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

The downloads are routes of the editor listener. The share listener still serves the page and the PDF and nothing else.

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
