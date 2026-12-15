---
name: update-indiana-station
description: Use when asked to change, correct, reclassify, move or confirm-as-open an existing Indiana NEVI station or Round 1 award in ArcGIS Online, for example "Pilot #35 South Bend is now open with 4 ports" or "mark <station> as NEVI creditable".
---

# Update an Indiana station or award

## 1. Find the row
Run `ins_find("<words>")` (the find-indiana-station skill). If more than one row matches, show them and
ask which ObjectId. Never pick by name alone.

## 2. Write the change script
Create `changes/YYYY-MM-DD_<short-name>.R`. Use one call per station.

- **The station has opened** (it was Coming Soon). This is what the Tracker's Confirm button does. It refuses a
  station that is not Coming Soon: for those, change the fields with `ins_update()` instead.
  ```r
  ins_confirm_open(<ObjectId>, network = "<network>", ports = 4, apply = APPLY, reason = REASON)
  ```
- **Any other field**. Name the fields as they appear in `ins_fields()`:
  ```r
  ins_update(<ObjectId>, charger_count = 6, network = "EVgo", apply = APPLY, reason = REASON)
  ```
- **Move the point**: change `latitude` and `longitude` together. The map point moves with them.
- **Change category**: set the fields in the table in `.github/copilot-instructions.md`. The dry run
  prints the category before and after; check it is the one the user wants.
- **Award**: `ins_update(<ObjectId>, award_status = "Declined", layer = "awards", ...)`.

Start the script with:
```r
source("tools/indiana_stations.R")
APPLY  <- FALSE
REASON <- "<what and why, with the source: PlugShare link, INDOT email, date>"
```

## 3. Dry run, then ask
Run `Rscript changes/<file>.R`. Show the user the now/after table and the category line. If it says
"Nothing to change", the layer already has those values: tell the user. Ask "Apply this change to the
live layer?" and wait for a clear yes.

## 4. Apply
Set `APPLY <- TRUE` and run again. The tool:
1. backs up
2. updates only the changed fields
3. checks that ArcGIS kept them
4. logs one audit row per field

Tell the user to reload the Tracker and the Scenario tool. Offer to commit the script by name. Do not push.

## Watch out
- A station with `PlugShare_Operational = Yes` is always "opened since Coming Soon", whatever else is set.
  To make it plain NEVI creditable, clear it with `PlugShare_Operational = ""`.
- Do not edit `added_by_tracker` or `added_at`. The Tracker uses them to list the stations it added.
