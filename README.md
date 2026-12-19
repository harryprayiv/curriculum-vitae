# curriculum-vitae

A single-user, self-hosted resume and CV builder. You keep one library of jobs, degrees, projects, credits and cover letter paragraphs, each tagged and each with a text per audience register. A document is resolved from the library by a Profile (which sections, in which order, each with a tag query) and a Target (weighted tags, a preferred register and a fallback chain). Change the Target and the items, their order and their wording change with it.

The specification is `curriculum-vitae.allium`. It is the source of truth; the Decisions section at its end lists every choice made where the brief was silent.

Licence: AGPL-3.0-only.

## Layout

- `curriculum-vitae.allium`: the specification.
- `backend/`: Haskell. Servant with servant-openapi3, hasql on PostgreSQL, effectful, katip, crem for the Application state machine, an append-only `domain_events` table. Pure rules are under `src/Domain`.
- `backend/templates/`: `templates.json` and one directory per Typst template.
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

## Security

The editor has no authentication. Bind it to a LAN address and open its port only on the LAN interface. The share listener is a separate server on its own port. Its route type holds two GET routes, the snapshot page and its PDF, both keyed by a signed token, so no editor operation is reachable through it.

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

## Adding a template

Add a directory under `backend/templates` with a `main.typ` that reads `document.json`, add a row to `templates.json`, and give the row a `templateLayout` name. The frontend puts `layout-<name>` on the preview; style it in `frontend/static/app.css`. No Haskell or PureScript type changes.

## The wire format

The types that cross between backend and frontend are written by hand on both sides, under `backend/src/Types` and `frontend/src/Types`, with the same field names. `backend/test/Test/WireSpec.hs` pins the JSON of every sum type. If one of those expectations changes, the matching instance in `frontend/src/Types` has to change with it.
