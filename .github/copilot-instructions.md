# Indiana Coming Soon Tracker: instructions for GitHub Copilot

## What this repository is
- An R Shiny app (bslib) for INDOT and HNTB staff: https://hntboh-indiana-coming-soon.share.connect.posit.cloud
- It runs on **Posit Connect Cloud**, which republishes the app **every time `main` is pushed** to the GitHub
  repository it watches. **A push to `main` is a deploy**, and every deploy restarts the app.
- **The data is not in this repository.** Stations, Round 1 awards and the audit log are three items in
  ArcGIS Online (organization `hntbcorp.maps.arcgis.com`). This app reads and writes them. The Indiana
  NEVI Scenario tool (repository `indiana-nevi-tool`) reads the same Stations and Awards layers.
- Full documentation: `IN_NEVI_Technical_Handover.pdf` in the project's handover folder.
- How and why it was built: `DEVELOPMENT_CONTEXT.md`. Read it before a larger change.

## Files
- `app.R`: the whole app (about 2,400 lines). Key landmarks, found by name:
  - `ARC_STATIONS_URL`, `ARC_AWARDS_URL`, `ARC_AUDIT_URL`
  - `.arc_auth()`, which renews the 2-hour token
  - `arc_update()`, `arc_add()`, `arc_delete()` and `arc_log()`
  - `TRACKER_STATES`, `build_base()`, `main_ui`, `server`, and `run_checks()` (the PlugShare check)
- `data/verifications.R`: PlugShare research notes per station, read at start-up.
- `www/`: CSS, JavaScript and logos. `Indiana_State_Boundary_2020/`: the state outline shapefile.
- `manifest.json`: the R packages Connect Cloud installs. Regenerate it after adding or removing a package:
  `Rscript -e "rsconnect::writeManifest(appDir = '.', appPrimaryDoc = 'app.R')"`.
- `tools/indiana_stations.R`: safe functions to find, add, change and remove stations and awards in
  ArcGIS Online (dry run by default, backup, verify, audit log).
- `changes/`: one small dated script per data change made with the tools. Keep these as the record.

## Rules
1. **Never commit secrets.** `credentials.R`, `.Renviron` and `backups/` must never be added. Add files to
   git by name; never `git add .` or `git add -A`. Never print or echo `ARC_CLIENT_SECRET` or any password.
2. **Station and award data changes go through `tools/indiana_stations.R`**, never through ad-hoc
   `arcgislayers` calls and never by editing a CSV. Always:
   - do a dry run first;
   - show the user the output;
   - wait for the user to say yes before running with `apply = TRUE` and a `reason`.

   Pick rows by ObjectId, after `ins_find()`. Never guess coordinates: ask the user for latitude and
   longitude (from PlugShare or Google Maps).
3. **Never change the ArcGIS schema** (fields, layers, sharing) from code: the app's credential is refused
   (403). Field changes are made by the item owner in ArcGIS Online (Data > Fields).
4. **Category rules exist in two places.** `build_base()` here and `get_master_data()` in the Scenario tool's
   `app.R` (repository `indiana-nevi-tool`) must classify a station the same way. Change both or neither.
5. After editing `app.R`, check that it parses: `Rscript -e "invisible(parse('app.R'))"`. Then run it
   locally: `Rscript -e "shiny::runApp(launch.browser = TRUE)"`.
   With the ArcGIS settings in `.Renviron`, **the local app edits the live layers**.
6. Do not push to `main` unless the user asks. A push redeploys and restarts the live app.
7. The terminal is PowerShell on Windows. Use `Rscript` or `R.exe`. Plain `R` is a PowerShell command
   that re-runs history.

## How a data change script looks
```r
# changes/2027-01-15_confirm-pilot-south-bend.R
source("tools/indiana_stations.R")
APPLY  <- FALSE     # set TRUE only after the user has checked the dry run
REASON <- "Open on PlugShare (location <id>), checked <date>"
ins_confirm_open(26, ports = 4, apply = APPLY, reason = REASON)   # 26 = Pilot #35, South Bend (Coming Soon)
```
Run it with `Rscript changes/2027-01-15_confirm-pilot-south-bend.R`. After it is applied, users reload the
Tracker and the Scenario tool to see the change: each reads ArcGIS when a session starts.

## Which fields put a station in which Scenario category
The rules below are checked in order, and the first match wins (`ins_category()` applies them).

| Category | Set these fields |
|---|---|
| Opened since it was Coming Soon (`Other_Operational_ComingSoon`) | `PlugShare_Operational = Yes`, `status = Operational` |
| NEVI creditable (`NEVI_Creditable_Stations`) | `NEVI_creditable = Y`, `PlugShare_Operational` blank |
| EV Connect exception | `NEVI_creditable = Exception` |
| Coming Soon | `NEVI_creditable = TBD`, `status = Coming Soon`, `Coming_Soon_Status` (see below) |
| Tesla Supercharger | `NEVI_creditable = N`, `network` contains `Tesla` |
| Other operational | `NEVI_creditable = N`, `status = Operational` |

For a Coming Soon station, write `Coming_Soon_Status` as exactly `Constructed` (High confidence),
`Announced` (Medium) or `Planned` (Low). The Scenario tool scores any other text, even "Announced - NEVI",
as Low.

Only stations in IN, IL, KY, MI or OH appear in the Tracker (`TRACKER_STATES`).
