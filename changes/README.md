# changes/

One small, dated R script per change made to the Indiana stations or awards with
`tools/indiana_stations.R`. For example: `2027-01-15_confirm-pilot-south-bend.R`.

Each script starts with `APPLY <- FALSE`, so running it is a dry run. Set `APPLY <- TRUE` only after the
dry run has been checked. Commit the script (and any input CSV) as the record of what was changed and why.
The audit log in ArcGIS Online records the same change.

Scripts here are not part of the app. Connect Cloud deploys them with the repository, but nothing runs them.
