# Indiana Coming Soon Tracker

An R Shiny app (bslib) for INDOT and HNTB staff. It does five things:
- tracks the Coming Soon EV charging stations around Indiana
- checks their public PlugShare pages
- lets a person confirm when one opens
- lets staff add, edit and delete stations and Round 1 awards
- logs every change

- **Live:** https://hntboh-indiana-coming-soon.share.connect.posit.cloud (Posit Connect Cloud, organization
  HNTB Tech). A push to `main` on the repository Connect Cloud watches redeploys the app.
- **Database:** ArcGIS Online, HNTB organization. Three items: *Indiana NEVI Stations* and *Indiana R1 Awards*
  (both *Feature layer (hosted)*; the app reads, edits, adds and deletes) and *Indiana Tracker Audit Log*
  (*Table (hosted)*; one row per change). It signs in with the *Application* item *Indiana Tracker/Scenario -
  ArcGIS sync v2*. The Indiana NEVI Scenario tool (repository `indiana-nevi-tool`) reads
  the same Stations and Awards layers. A confirmation made here changes its gap analysis.
- **Handover folder:** `K:\Other IIJA States\Indiana NEVI\Handover_IN_NEVI_Tool`. It holds the guide
  (`IN_NEVI_Technical_Handover.pdf`, section 8 and procedures 9.3 to 9.18), the slides, and `Coming Soon Tracker App`:
  a working copy of this repository with `.Renviron` in place.

## What is in this repository

| Path | What it is |
|---|---|
| `app.R` | The whole app: ArcGIS read/write module, PlugShare check, user interface and server |
| `data/verifications.R` | PlugShare research notes per station, read at start-up |
| `www/` | Styles, scripts and logos |
| `Indiana_State_Boundary_2020/` | State outline shapefile |
| `manifest.json` | R packages for Connect Cloud (regenerate after adding a package) |
| `tools/indiana_stations.R` | Find, add, change and remove stations and awards in ArcGIS from R: dry run first, backup, audit log |
| `changes/` | One dated script per data change made with the tools: the record |
| `.github/copilot-instructions.md` | Rules GitHub Copilot follows in this repository |
| `.github/skills/` | Copilot skills: `/find-indiana-station`, `/add-indiana-station`, `/update-indiana-station`, `/remove-indiana-station`, `/bulk-update-indiana-stations` and `/deploy-indiana-tracker` |
| `DEVELOPMENT_CONTEXT.md` | How and why the app was built: timeline, design decisions, points that took time |

## Settings (never committed)

The ArcGIS sign-in comes from environment variables:
- on Connect Cloud: Content Settings > Environment > Secrets
- on your PC: `.Renviron` in this folder

The variables are `ARC_SOURCE_ENABLED=true`, `ARC_CLIENT_ID` and `ARC_CLIENT_SECRET`, plus `TRACKER_USER` and
`TRACKER_PASS` for the shared login. Copies are in the handover folder's working copy and the HNTB password
manager.

## Run it on your PC

Work in the handover folder's working copy (open the handover folder in VS Code), or in your own clone:

```powershell
cd "<handover folder>\Coming Soon Tracker App"     # or your own clone
git pull
Rscript -e "shiny::runApp(launch.browser = TRUE)"
```

The handover folder is shared, so one person edits at a time. If Git reports "dubious ownership" on the network
drive, run the `git config --global --add safe.directory` line it prints.

With the ArcGIS settings in `.Renviron`, the local app **edits the live layers**. Browse freely, but only
click Confirm, Add or Delete when you mean it.

## Change station data with GitHub Copilot

1. Open this folder in VS Code, then open Copilot Chat in Agent mode.
2. Type `/update-indiana-station`, or just describe the change. For example: *"Pilot Travel Center #35 at 6424 Brick Rd,
   South Bend is open on PlugShare with 4 ports. Confirm it."*
3. Copilot finds the station, writes a dated script in `changes/` and shows you a dry run.
4. Nothing changes until you say yes.
