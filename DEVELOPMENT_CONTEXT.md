# Development context: Indiana Coming Soon Tracker

This file explains **how the Tracker came to be and why it is built the way it is**. It is for the next maintainer, and
for an AI assistant (GitHub Copilot) working in this repository: read it before a larger change.

It was written in December 2026 at handover. Its sources are:
- the working notes the AI coding assistant (Claude Code) kept while the Tracker was developed (June to July 2026)
- the git history of this repository
- the handover guide `IN_NEVI_Technical_Handover.pdf` (handover folder
  `K:\Other IIJA States\Indiana NEVI\Handover_IN_NEVI_Tool`)

It is a summary, not a transcript. Section numbers refer to the guide.

## Where it started

On 5 June 2026 a manager asked whether three VW/GOEVIN-funded sites had opened yet. Answering meant checking every
Coming Soon station on PlugShare by hand. The first answers were an Excel sheet and an interactive HTML page built by R
scripts. Within days this became a Shiny app (bslib, INDOT navy and gold). It checks PlugShare itself, lets a person
confirm an opening, and since July 2026 writes straight to the ArcGIS Online layers that the Scenario tool reads.

## Timeline

| When | What changed | Why |
|---|---|---|
| 5–6 Jun 2026 | Excel and HTML trackers, then a Shiny app with a SQLite file, a map, a tracker table and a PlugShare tab | A repeatable way to verify Coming Soon stations |
| 7 Jun 2026 | PlugShare check changed to **flag, never flip**: three outcomes (coming soon, candidate, inconclusive) and a **Review** tab where a person confirms | PlugShare's public page sometimes shows a generic title, which once made a closed site look open |
| 7 Jun 2026 | Deployed on Posit Connect Cloud (HNTB Tech) with an in-app shared login read from `TRACKER_USER` / `TRACKER_PASS` | The Connect Cloud plan allows a public app from a private repository but has no viewer restriction |
| 18–19 Jun 2026 | Confirmations posted to a small status service on Render, with an automatic live check and a Reset | Connect Cloud wipes the SQLite file at every restart |
| 6–7 Jul 2026 | Add Station with five types and a confidence level; colours, legends, About page | Staff needed to add stations the source list lacked |
| 17 Jul 2026 | **Moved to ArcGIS Online** ("Option B"). The app reads and writes *Indiana NEVI Stations* and *Indiana R1 Awards*. New R1 Awards tab, delete for any station, and a confirm dialog that records network and ports | One source of truth shared with the Scenario tool; the Render service was retired |
| 20 Jul 2026 | *Indiana Tracker Audit Log* table and the Activity log panel; new credential "ArcGIS sync v2"; fields `added_by_tracker` and `added_at`; one list of states (`TRACKER_STATES`); latitude and longitude written as attributes; a write failure shows a red notice; confidence values that come back unchanged | Every change is recorded, and the first days on ArcGIS taught the points below |
| 30 Aug 2026 | PlugShare location ID saved with added stations; confirmations kept across restarts; added non-Coming-Soon stations shown | Added stations stay checkable and visible |
| 10 Sep 2026 | Battery Innovation Center promoted to NEVI creditable; its verification entry removed | It no longer belongs in the Coming Soon checks |
| 24 Sep 2026 | The ArcGIS token is renewed 5 minutes before it expires (commit 022d7ae) | A token lasts 2 hours; the app now signs in again in time |
| 15 Dec 2026 | Station tools (`tools/indiana_stations.R`), `changes/`, six Copilot skills, a current README; `ins_confirm_open` only acts on Coming Soon stations | Handover: safe, repeatable station changes from VS Code |

## Design decisions, and why

- **ArcGIS Online is the truth; SQLite is a working cache.** `data/tracker_store.sqlite` is rebuilt from the layers at
  start-up, so it is safe to delete. Anything that must last is written to ArcGIS.
- **One ArcGIS module.** `arc_update`, `arc_add` and `arc_delete` find stations by address. `arc_update_oid` and
  `arc_delete_oid` find awards by ObjectId. Each sends only the fields that changed, and every write calls `arc_log()`.
- **Confirmation needs a person.** The PlugShare check only flags; **Confirm operational** in the Review tab is the only
  way a station becomes operational. PlugShare's own status fields are in its paid API, so the app reads the page title
  as a proxy.
- **The contract with the Scenario tool is the field `PlugShare_Operational`.** Yes there makes the Scenario tool
  classify the station as operational, whatever its status. The classification rules exist in both apps and must stay
  in step (guide 4.6).
- **Awarded sites go to the Awards layer.** Add Station sends a *NEVI Awarded Site* to *Indiana R1 Awards*, because
  the Scenario tool reads awards from there. Round 2 proposals have no layer and are added as Coming Soon.
- **Confidence lives in `Coming_Soon_Status`**: Constructed = High, Announced = Medium, Planned = Low. Each level has its
  own value so that an edit comes back unchanged.
- **The Coming Soon scope** is the stations whose `data_source` is `Coming_Soon` (the Scenario tool's toggle). It is not
  a text search for "Coming Soon", which matches more rows.
- **For awarded sites the GOEVIN award list is the authority, not PlugShare.** A site missing from PlugShare can still
  be a valid award.

## Points that took time to get right

- A CSV published as a hosted table is **read-only until you enable editing** (Settings > Editing).
- A credential's **item access is fixed when it is created**. Adding the Audit Log needed the v2 credential.
- The credential can edit data but **cannot change a layer's fields** (it gets 403). The owner adds fields.
- `arcgisutils::auth_client(client =, secret =, host =)`; `set_arc_token()` is in **arcgisutils**.
- When adding a feature, copy the template row without blanking its geometry column, and always write the
  `latitude` and `longitude` attributes: both apps read those, not the geometry.
- Register the Review buttons' observers once per station ID, or they stack.
- DT row colours: use `rowCallback` plus a CSS class. An inline style is overridden on hover.
- `page_navbar(window_title = …)` sets the browser tab title. Without it the title shows SVG code from the icon.
- Connect Cloud only sees a private repository after the Posit GitHub App is granted access to it. Regenerate
  `manifest.json` (`rsconnect::writeManifest()`) after adding a package.

## Working with an AI assistant here

- `.github/copilot-instructions.md` holds the standing rules. The six skills in `.github/skills/` change stations through
  `tools/indiana_stations.R`. Each skill shows a dry run first, writes a dated script in `changes/`, takes a backup and
  logs to the Audit Log (guide 9.17).
- Ask the assistant to read this file and the README first, to show the dry run, and to change nothing until you agree.
- The original AI conversations from 2026 are not kept: Claude Code deletes sessions after 30 days. This file and the
  handover guide hold what they established.
