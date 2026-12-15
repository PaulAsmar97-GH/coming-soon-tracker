---
name: bulk-update-indiana-stations
description: Use when asked to apply many Indiana station or award changes at once, for example from a spreadsheet or list sent by INDOT, a research assistant, or the GOEVIN award list.
---

# Bulk-update Indiana stations from a list

## 1. Get the list into a CSV
Ask the user to save the list as CSV (Excel: File > Save As > "CSV UTF-8") in `changes/`. It needs:
- one column that identifies each station: `ObjectId` is best; otherwise `plugshare_id` or the full `address`
- one column per field to change, named as in `ins_fields()`

## 2. Match every row to exactly one ObjectId
Write `changes/YYYY-MM-DD_<name>.R` so that it:
- reads the CSV with `read.csv(..., colClasses = "character")`
- loads the layer with `st <- sf::st_drop_geometry(ins_read())`
- matches each row by ObjectId, or else by `plugshare_id`, or else by normalised address
- prints a match table: input row, ObjectId, station_name, address

**Stop and show the user any row that matches none, or more than one, station.** Do not apply anything
until every row has exactly one match.

## 3. Dry run everything
Loop over the rows, calling `ins_update(<ObjectId>, <fields>, apply = APPLY, reason = REASON)` (or
`ins_confirm_open()` for openings). Build the fields with `do.call(ins_update, c(list(id), fields,
list(apply = APPLY, reason = REASON)))`. Skip blank cells: a blank cell means "no change", not "clear
it". Run with `APPLY <- FALSE` and show the user the whole output. Count how many rows will change.

## 4. Apply
After a clear yes, set `APPLY <- TRUE` and run once. Each call backs up first, so the first backup folder
is the state before the batch. If one row fails, the tool stops: report which, fix it, and re-run. Rows
already changed print "Nothing to change", so a re-run is safe.

## 5. Report
- Give the number of rows changed and the first backup folder.
- Remind the user to reload the Tracker and the Scenario tool.
- Offer to commit the script and the input CSV by name. Do not push.
