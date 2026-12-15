---
name: remove-indiana-station
description: Use when asked to delete or remove an Indiana NEVI station or Round 1 award from the ArcGIS layers, for example a duplicate, a cancelled site, or one INDOT says is not NEVI compliant.
---

# Remove an Indiana station or award

Removing is permanent in ArcGIS. The tool keeps a backup and logs the removal, but the row only comes
back if someone adds it again.

1. **Find the row**: `ins_find("<words>")`. If more than one row matches, ask which ObjectId.
2. **Consider a change instead.** If the station still exists but should not count, reclassify it with
   update-indiana-station: for example `NEVI_creditable = "N"`. Ask the user which they want.
3. **Write the script** `changes/YYYY-MM-DD_remove-<short-name>.R`:
   ```r
   source("tools/indiana_stations.R")
   APPLY  <- FALSE
   REASON <- "<why, and who decided: e.g. 'not NEVI compliant per INDOT email 12 Jan 2027'>"
   ins_remove(<ObjectId>, apply = APPLY, reason = REASON)          # layer = "awards" for an award
   ```
4. **Dry run**: run it and show the user the full row. Ask "Remove this row from the live layer?" and
   wait for a clear yes.
5. **Apply**: set `APPLY <- TRUE` and run again. Report the backup folder it names: the removed row is in
   its `stations.csv` (or `awards.csv`).
6. Tell the user to reload the Tracker and the Scenario tool. Offer to commit the script by name. Do not push.

**To undo**, open the backup CSV, take the row's values, and add it back with add-indiana-station. It gets a
new ObjectId.
