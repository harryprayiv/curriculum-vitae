# Prompt: Allium specification for curriculum-vitae

You are writing an Allium specification (`curriculum-vitae.allium`) for a single-user, self-hosted resume and CV builder. The spec is the source of truth for a later one-shot implementation. Write it so that an implementer can derive the database schema, the pure domain functions, the state machines and the user workflows from it without asking questions. Where this prompt states a rule, encode it as an invariant, a rule, or a state transition. Where this prompt is silent, pick the more restrictive option and record it under an explicit "Decisions" section in the spec so it can be reviewed.

Scope of the spec: entities, invariants, the composition rules (query evaluation, scoring, trimming, variant selection, determinism), and the user-facing workflows. Do not specify HTTP endpoints, JSON field names or module layout. Those are listed in the architecture section below only so the spec does not contradict them.

## Purpose

The user keeps one database of everything that could appear on a resume, cover letter or CV: jobs, degrees, projects, film and TV credits, skills, and so on. Each item carries tags. A resume is not written by hand. It is resolved from the database by a Profile (structure: which sections, in which order, each with a query) and a Target (audience: weighted tags plus a preferred register). Changing the Target changes which items appear, how they rank, and which phrasing variant of each item is used. Tailoring output to its audience is the central capability of the app and must exist from the first version.

## Domain entities

Entry. A dated or undated container such as a job, degree, project, credit, award or publication. Has a kind from a closed set (spec the initial set and note it is closed), a title, an optional organisation, an optional location, a date range, an optional priority (integer), tags, variants of its descriptive text, and an ordered list of Bullets. Kinds determine which sections can bind them.

Bullet. Belongs to exactly one Entry. Has tags, variants of its text, an optional priority, and an optional pinned flag relative to its Entry.

Paragraph. A cover-letter item. Has tags, variants and optional priority. Paragraphs are assembled by the same engine as Entries, into a cover-letter template. Paragraphs never appear in resumes and Entries never appear in cover letters.

Date range. Start is a typed year-month. End is either a year-month or the explicit constructor Present. End must not precede start. An undated Entry is a distinct constructor, not a range with missing fields.

Tag. Namespaced: a namespace drawn from a closed set (for example `role`, `lang`, `tool`, `domain`, `skill`, `industry`, `level`; spec a sensible initial set) and an open value string. Tags are first-class records the UI lists and searches, so the user never has to remember or retype a tag exactly. Creating an item tag must reference an existing Tag record; tag creation is a separate explicit action. Renaming a tag value renames it everywhere. Deleting a tag that is in use is refused, or requires an explicit merge into another tag; spec the merge.

Register. A named audience register for phrasing (for example `general`, `software`, `film`, `academic`, `terse`). Registers are user-defined records. Exactly one register is marked as the default, and that cannot be deleted.

Variant. A text for an item in one register. Every Entry description, Bullet and Paragraph has exactly one variant in the default register, and at most one variant per other register.

Section. Part of a Profile. Has a heading, an item kind binding (one or more Entry kinds, or Paragraph for letters), a query, per-section limits (maximum entries, maximum bullets per entry), and a "hide when empty" behaviour, which is always on.

Query. A typed boolean AST over tags: tag match, namespace match, AND, OR, NOT, true. It is a hard filter. It is shared data between frontend and backend and edited in the UI as a tree. Spec its evaluation semantics precisely.

Profile. An ordered list of Sections plus a template choice. Describes structure only.

Target. An audience: a set of tags with integer weights (positive or negative), a preferred register, and a register fallback chain ending in the default register. Reusable across Profiles.

Pin and exclusion. Per Profile and Target pair, the user can pin an item (always included if the section query admits it, ranked first) or exclude an item (never included). Spec whether a pin can override the section query; the recommended answer is no, a pin cannot admit an item the query rejects, and the UI must report such a pin as ineffective.

Render override. Per rendered resume draft, the user can reorder sections and toggle sections off on top of the Profile, without editing the Profile.

ResolvedResume. The pure output of resolution: ordered sections, each with ordered entries, each with selected bullets, every text already chosen from a register. It is the single contract between the backend resolver, the frontend Deku HTML preview and the Typst PDF renderer.

Snapshot. An immutable, published ResolvedResume (or resolved cover letter) with the inputs that produced it (references to the Profile, Target and override versions and the event-log position). Snapshots are never edited. Publishing yields a revocable signed share token. Revoking makes the share link stop working but does not delete the snapshot.

Application. A job application: company, role title, date, optional notes, the Snapshot(s) sent (resume and optionally cover letter), and a status governed by a state machine: Drafted, Sent, Interviewing, Offer, Rejected, Withdrawn. Spec the legal transitions (for example Drafted to Sent; Sent to Interviewing, Rejected or Withdrawn; Interviewing to Offer, Rejected or Withdrawn; Offer, Rejected and Withdrawn are terminal). An Application cannot move to Sent without an attached resume Snapshot.

Template. Identifies a Typst template and a matching Deku HTML layout. At least one template is marked ATS-safe (single column, no tables, real selectable text, no text in images). User-editable templates are a later feature; spec templates as data so they can be added without changing the domain.

Lint rule. A closed set of rule constructors configured as data: maximum length in characters, must start with a verb from a configured list, no first-person pronouns, banned words list. Lint results are warnings attached to item variants and to a ResolvedResume. Lint never blocks resolution, rendering or publishing.

Import. A generic pipeline: Source, Import run, Staged candidate, Review decision. A run fetches records from a source adapter into staged candidates. The user accepts, edits, merges into an existing item, or rejects each candidate. Accepted candidates become Entries (with Bullets) and keep a link to their source: adapter name, source id, last-synced raw snapshot. A re-import produces a diff per linked item for review. Re-import never overwrites a field the user has edited since the last sync without an explicit decision. First adapter: GitHub (repositories, languages, stars, descriptions). Second adapter: film and TV credits via the TMDb API or the IMDb non-commercial TSV datasets supplied as files (no scraping). Spec the pipeline generically and the GitHub adapter's field mapping concretely.

## Resolution (the core algorithm)

Resolution is a total, pure function of (database state at an event-log position, Profile, Target, pins and exclusions, render override) to ResolvedResume. Spec it step by step:

1. Apply the render override to the Profile's section list (order and enabled flags).
2. For each enabled section, take all items of the bound kinds, remove excluded items, and keep those whose tags satisfy the section query. For Entries, the query is evaluated against the Entry's tags only; specify that Bullets are then filtered by a bullet-level rule (recommended: a Bullet is eligible if it has no tags, or if its tags combined with its Entry's tags satisfy the section query).
3. Score each surviving item: the sum of Target weights over the item's tags (for Entries, include a defined contribution from their eligible Bullets; specify it, for example the maximum bullet score added to the entry score).
4. Rank by: pinned first, then score descending, then priority descending, then recency (end date, with Present greatest, then start date) descending, then item id ascending. This is a total order.
5. Trim to the section's maximum entries, then each entry's bullets to the maximum bullets per entry using the same ordering at bullet level. Pinned items count toward limits; if pins exceed a limit, keep pins in their ranked order and report a warning.
6. Select text for each item: the variant in the Target's preferred register, otherwise the first register in the fallback chain that has a variant, otherwise the default register variant, which always exists.
7. Drop sections that end up empty.
8. Attach lint warnings.

Determinism is an invariant: the same inputs at the same event-log position always produce an identical ResolvedResume. Sections are never reordered by score. Cover letters resolve through the same steps with Paragraphs.

## Persistence and history

Items (Entries, Bullets, Paragraphs and their variants), Tags, Registers, Profiles, Targets, pins and exclusions are event-sourced in an append-only domain event log, with current-state projections. Every edit is a new event; history of any item is reconstructible. Snapshots and Applications are immutable rows except for Application status transitions and share-token revocation, which are recorded with timestamps. Deleting an item is a tombstone event; Snapshots that included it remain intact.

## Workflows to specify

Maintain the library: create and edit Entries, Bullets, Paragraphs, variants, Tags (including merge), Registers. Tag pickers always list existing tags with search; free typing of a nonexistent tag offers explicit creation.

Compose: choose a Profile and a Target, adjust pins, exclusions and render overrides, see the live preview update. The frontend sends a debounced draft to the backend and receives a ResolvedResume. The frontend never duplicates the resolver.

Coverage report: tags with no items, items with no tags, items with no variant in a given register, items never included in any current Profile and Target pair, pins that are ineffective.

Publish: freeze the current resolution into a Snapshot, render PDF via Typst, issue a share token. Revoke a share token.

Track applications: create an Application, attach Snapshots, move through the state machine.

Import: run an adapter, review staged candidates, accept, edit, merge or reject, review diffs on re-import.

Export: live HTML in the app and PDF are the first targets. Plain text or Markdown (for ATS paste boxes), LaTeX, JSON Resume and .docx are later targets; spec them as additional renderers of ResolvedResume so nothing in the domain changes when they are added.

## Deployment and security constraints

Single user. The editor has no authentication and is reachable only on the LAN. Published snapshots are served on a separate read-only route that accepts only valid, unrevoked share tokens and exposes nothing but the snapshot. Spec that no editor operation is reachable through the share route. Licence AGPL-3.0; multi-user is out of scope but must not be made impossible by the data model (note where a user id would later attach).

## Architecture the spec must not contradict

Backend: Haskell, Servant with servant-openapi3, hasql and hasql-pool on PostgreSQL, effectful for the effect layer (effect interfaces with database implementations behind them), katip logging, crem for state machines (Application status), pure rules in a Domain layer, an append-only domain events table, SSE where live updates are useful. PDF via a Nix-pinned Typst invoked by the backend. Postgres is used in development and production; the database runs first on the user's workstation and later on a home server, deployed as a NixOS module from a Nix flake built with haskell.nix.

Frontend: PureScript with Deku (deku-core, deku-dom, deku-css) and Hyrule, whose modules are imported as `FRP.*` (for example `FRP.Poll`). The composer state is a Poll derived from item, Target, Profile and override events. Routing with routing-duplex, JSON with yoga-json. No npm and no Vite: build with purs and esbuild from Nix. Shared types are written by hand on both sides, so the spec must name every type that crosses the boundary (at minimum Query, Target, Profile, render override, ResolvedResume, lint warning, import candidate, Application status) so both sides can be checked against it.

## Output requirements

Produce one file, `curriculum-vitae.allium`. Include: entities with fields and types, invariants, the resolution rules as above, the Application state machine, the import pipeline, the share-route rules, and a "Decisions" section listing every choice you made where this prompt was silent. Use plain declarative prose in comments. No em-dashes.
