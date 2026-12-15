---
name: add-indiana-station
description: Use when asked to add a new EV charging station (or a Round 1 award site) to the Indiana NEVI ArcGIS layers that the Coming Soon Tracker and the Scenario tool read.
---

# Add an Indiana station

A single station can also be added in the Tracker (Add Station tab). Use this skill when the user asks
Copilot to do it, or for a station the form cannot describe.

## 1. Collect the facts. Never invent them.
Ask the user for anything missing:
- `station_name`, `address` (full, with ZIP), and `state`, which must be IN, IL, KY, MI or OH
- `latitude` and `longitude` in decimal degrees. Indiana longitudes are negative (about -84.8 to -88.1).
  Take them from PlugShare or Google Maps. **Never guess or geocode them yourself.**
- which **category** the station belongs to (table below)
- optional fields: `network`, `charger_count` (whole number), `ccs1_ports`, `site_type`, `plugshare_id`
  (the number at the end of the PlugShare link), `open_date` (YYYY-MM-DD) and `user_feedback` (a note)
- the reason and source, for the audit log (for example "GOEVIN award list, Aug 2025")

| Category | Fields to set |
|---|---|
| Coming Soon | `status = "Coming Soon"`, `NEVI_creditable = "TBD"`, `Coming_Soon_Status = "Constructed"`, `"Announced"` or `"Planned"` (High, Medium or Low confidence) |
| NEVI creditable | `status = "Operational"`, `NEVI_creditable = "Y"` |
| EV Connect exception | `status = "Operational"`, `NEVI_creditable = "Exception"` |
| Tesla Supercharger | `status = "Operational"`, `NEVI_creditable = "N"`, `network = "Tesla"` |
| Other operational | `status = "Operational"`, `NEVI_creditable = "N"` |

## 2. Write the change script
Create `changes/YYYY-MM-DD_add-<short-name>.R`:
```r
source("tools/indiana_stations.R")
APPLY  <- FALSE
REASON <- "<reason and source>"
ins_add(station_name = "...", address = "...", state = "IN",
        latitude = 39.0000, longitude = -86.0000,
        status = "Coming Soon", NEVI_creditable = "TBD", Coming_Soon_Status = "Announced",
        network = "...", charger_count = 4, plugshare_id = "1234567",
        apply = APPLY, reason = REASON)
```
For an award site use `layer = "awards"`. The required fields are `Site_Host`, `Site_Address`,
`Latitude`, `Longitude` and `award_status` (`Active`, `Pending` or `Declined`). See `ins_fields("awards")`.

## 3. Dry run, then ask
Run `Rscript changes/<file>.R`. Show the user the new row and the Scenario category it lands in.
- If it stops with **possible duplicates**, show the list. It may already exist. Only add
  `allow_duplicate = TRUE` if the user confirms it is a different station.
- Ask: "Add this station to the live ArcGIS layer?" Wait for a clear yes.

## 4. Apply
Set `APPLY <- TRUE` and run again. The tool:
1. backs up all three items to `backups/`
2. adds the row
3. reads it back
4. writes the audit log

Report the new ObjectId. Tell the user to reload the Tracker and the Scenario tool to see it.

Offer to commit the change script, by name, as a record: `git add changes/<file>.R`. Do not push unless asked:
pushing deploys the app.
