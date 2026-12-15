---
name: find-indiana-station
description: Use when asked to look up, list, count or check an Indiana NEVI charging station, Round 1 award, or the change history (audit log) in ArcGIS Online. Read-only.
---

# Find an Indiana station, award or its history

This skill only reads. It never changes data.

1. Write a short script in `changes/` (or run in `R.exe`) that starts with `source("tools/indiana_stations.R")`.
2. Use the function that fits the question:
   - `ins_find("words")`: stations whose name, address or network contain all the words. It shows
     the ObjectId, status, `NEVI_creditable`, `PlugShare_Operational` and the Scenario category.
   - `ins_find("words", "awards")`: Round 1 award sites.
   - `ins_show(<ObjectId>)` or `ins_show(<ObjectId>, "awards")`: every field of one row.
   - `ins_history("words")`: the latest audit-log entries for a station (who changed what, and when).
   - `table(ins_category(ins_read()))`: how many stations are in each Scenario category.
   - `ins_fields()`: the field names and types.
3. Run it: `Rscript changes/<file>.R`. Report the result in plain words. Give the ObjectId of any station
   the user may want to change next.
4. If nothing matches, try fewer or different words: the first word of the name, the street number,
   or the town.

ArcGIS sign-in needs `ARC_CLIENT_ID` and `ARC_CLIENT_SECRET` in `.Renviron` in the repository folder.
If they are missing, say so. Do not ask the user to paste the secret into chat.
