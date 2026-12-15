# tools/indiana_stations.R - find, add, change and remove Indiana stations and awards in ArcGIS Online
#
# The Indiana stations and awards live in ArcGIS Online, not in this repository. Use the Tracker for
# single edits. Use this file (yourself, or through GitHub Copilot) when the Tracker is not enough:
# bulk changes from a spreadsheet, a field the Tracker cannot edit, or a station it cannot reach.
#
# From the repository folder, start R (type R.exe in the VS Code terminal), then:
#   source("tools/indiana_stations.R")
#   ins_find("Pilot South Bend")                    # search; shows ObjectId and Scenario category
#   ins_show(57)                                    # every field of one row
#   ins_update(57, status = "Operational")          # DRY RUN: shows now -> after, changes nothing
#   ins_update(57, status = "Operational", apply = TRUE, reason = "Open on PlugShare, 15 Jan 2027")
#
# Built-in safety:
#   * Every change is a dry run unless apply = TRUE, and an applied change needs a reason.
#   * Rows are chosen by ObjectId, never by name, so one call changes exactly one row.
#   * Before a change, the three items are saved to backups/<date-time>/ (backups/ is not committed).
#   * After a change, the layer is read again to check it, and one row per change goes into the
#     Indiana Tracker Audit Log, exactly like a change made in the Tracker.
#
# Needs ARC_CLIENT_ID and ARC_CLIENT_SECRET (in .Renviron in this folder, or already set) and the
# packages arcgisutils, arcgislayers and sf (install_packages.R in the handover folder).

if (file.exists(".Renviron")) readRenviron(".Renviron")
for (.p in c("arcgisutils", "arcgislayers", "sf"))
  if (!requireNamespace(.p, quietly = TRUE)) stop("Package ", .p, " is missing: run install_packages.R")

INS <- new.env()
INS$portal <- Sys.getenv("ARC_PORTAL", "https://hntbcorp.maps.arcgis.com")
INS$urls <- c(
  stations = Sys.getenv("ARC_STATIONS_URL",
    "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/Indiana_NEVI_Stations/FeatureServer/0"),
  awards   = Sys.getenv("ARC_AWARDS_URL",
    "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/Indiana_R1_Awards/FeatureServer/0"),
  audit    = Sys.getenv("ARC_AUDIT_URL",
    "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/Indiana_Tracker_Audit_Log/FeatureServer/0"))
INS$log_name  <- c(stations = "Stations", awards = "Awards")
INS$states    <- c("IN", "IL", "KY", "MI", "OH")   # the Tracker shows only these (TRACKER_STATES)
INS$token_exp <- 0
INS$layers    <- list()

# ---- Sign-in and reading ---------------------------------------------------------------------------
ins_connect <- function(force = FALSE) {
  if (!force && as.numeric(Sys.time()) < INS$token_exp - 300) return(invisible(TRUE))
  id <- Sys.getenv("ARC_CLIENT_ID"); sec <- Sys.getenv("ARC_CLIENT_SECRET")
  if (!nzchar(id) || !nzchar(sec))
    stop("ARC_CLIENT_ID / ARC_CLIENT_SECRET are not set. Put them in .Renviron in this folder and restart R.")
  tok <- arcgisutils::auth_client(client = id, secret = sec, host = INS$portal)
  arcgisutils::set_arc_token(tok)
  exp <- suppressWarnings(as.numeric(tok$expires_at))
  INS$token_exp <- if (length(exp) && !is.na(exp)) exp else as.numeric(Sys.time()) + 3600
  invisible(TRUE)
}
.ins_layer <- function(layer) match.arg(tolower(layer), c("stations", "awards", "audit"))
.ins_open <- function(layer) {
  ins_connect()
  if (is.null(INS$layers[[layer]])) INS$layers[[layer]] <- arcgislayers::arc_open(INS$urls[[layer]])
  INS$layers[[layer]]
}
# The layer as ArcGIS stores it: an sf object for stations and awards, a data frame for the audit log.
ins_read <- function(layer = "stations") {
  layer <- .ins_layer(layer); ins_connect()
  arcgislayers::arc_read(INS$urls[[layer]])
}
.ins_norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))
.ins_col  <- function(x, name) { nm <- names(x); h <- nm[.ins_norm(nm) == .ins_norm(name)]; if (length(h)) h[1] else NA_character_ }
.ins_oid  <- function(x) .ins_col(x, "ObjectId")
.ins_attr <- function(x) if (inherits(x, "sf")) sf::st_drop_geometry(x) else x
.ins_fmt  <- function(v) { v <- as.character(v); v[is.na(v)] <- ""; v }
.ins_cut  <- function(v, n = 45) ifelse(nchar(v) > n, paste0(substr(v, 1, n - 1), "~"), v)
.ins_get  <- function(df, name) { c <- .ins_col(df, name); if (is.na(c)) rep("", nrow(df)) else .ins_fmt(df[[c]]) }

# ---- The Scenario tool's category rules (IN Dec 116 app.R, get_master_data; first match wins) -----
ins_category <- function(df) {
  df <- .ins_attr(df)
  ps <- toupper(trimws(.ins_get(df, "PlugShare_Operational")))
  nc <- toupper(trimws(.ins_get(df, "NEVI_creditable")))
  cs <- grepl("Coming Soon", .ins_get(df, "status"), ignore.case = TRUE)
  ts <- grepl("Tesla", .ins_get(df, "network"), ignore.case = TRUE)
  ifelse(ps == "YES", "Other_Operational_ComingSoon",
  ifelse(nc == "Y", "NEVI_Creditable_Stations",
  ifelse(nc == "EXCEPTION", "EV Connect Exceptions",
  ifelse(nc == "TBD" & cs, "Coming_Soon",
  ifelse(ts, "Tesla_Supercharger",
  ifelse(nc == "TBD" | cs, "Coming_Soon", "Other_Operational"))))))
}

# ---- Looking things up -----------------------------------------------------------------------------
ins_find <- function(text = "", layer = "stations") {
  layer <- .ins_layer(layer); df <- .ins_attr(ins_read(layer)); oid <- .ins_oid(df)
  keys <- switch(layer, stations = c("station_name", "address", "network"),
                 awards = c("Site_Host", "Site_Address", "Applicant", "Location"),
                 audit = c("station_name", "address", "details"))
  hay <- do.call(paste, lapply(keys, function(k) .ins_get(df, k)))
  words <- strsplit(tolower(trimws(text)), "\\s+")[[1]]
  hit <- Reduce(`&`, lapply(words, function(w) grepl(w, tolower(hay), fixed = TRUE)), rep(TRUE, nrow(df)))
  out <- df[hit, , drop = FALSE]
  show <- switch(layer,
    stations = data.frame(ObjectId = out[[oid]], station_name = .ins_cut(.ins_get(out, "station_name"), 34),
      address = .ins_cut(.ins_get(out, "address"), 40), status = .ins_get(out, "status"),
      NEVI = .ins_get(out, "NEVI_creditable"), PS_Op = .ins_get(out, "PlugShare_Operational"),
      category = ins_category(out)),
    awards = data.frame(ObjectId = out[[oid]], Site = .ins_get(out, "Site_"),
      Site_Host = .ins_cut(.ins_get(out, "Site_Host"), 28), Site_Address = .ins_cut(.ins_get(out, "Site_Address"), 40),
      award_status = .ins_get(out, "award_status")),
    audit = {
      o <- order(.ins_get(out, "timestamp"), decreasing = TRUE)
      data.frame(when = substr(.ins_get(out, "timestamp"), 1, 16), action = .ins_get(out, "action"),
        station = .ins_cut(.ins_get(out, "station_name"), 28), field = .ins_cut(.ins_get(out, "field"), 22),
        old = .ins_cut(.ins_get(out, "old_value"), 14), new = .ins_cut(.ins_get(out, "new_value"), 14),
        by = .ins_get(out, "app_user"))[head(o, 25), , drop = FALSE]
    })
  cat(nrow(out), "match(es) in", layer, if (nzchar(text)) paste0("for \"", text, "\"") else "", "\n")
  if (nrow(show)) print(show, row.names = FALSE, right = FALSE)
  invisible(out)
}
ins_history <- function(text = "") ins_find(text, "audit")
ins_show <- function(objectid, layer = "stations") {
  layer <- .ins_layer(layer); df <- .ins_attr(ins_read(layer)); oid <- .ins_oid(df)
  r <- df[as.integer(df[[oid]]) == as.integer(objectid), , drop = FALSE]
  if (!nrow(r)) stop("No ", layer, " row with ObjectId ", objectid, ". Use ins_find() to look it up.")
  v <- vapply(names(r), function(n) .ins_fmt(r[[n]][1]), "")
  if (layer == "stations") v <- c(v, `(Scenario category)` = ins_category(r))
  print(data.frame(field = names(v), value = .ins_cut(unname(v), 90)), row.names = FALSE, right = FALSE)
  invisible(r)
}
ins_fields <- function(layer = "stations") {
  df <- .ins_attr(ins_read(layer))
  data.frame(field = names(df), type = vapply(df, function(x) class(x)[1], ""), row.names = NULL)
}
ins_backup <- function(dir = "backups") {
  out <- file.path(dir, format(Sys.time(), "%Y-%m-%d_%H%M%S")); dir.create(out, recursive = TRUE)
  for (l in c("stations", "awards", "audit"))
    utils::write.csv(.ins_attr(ins_read(l)), file.path(out, paste0(l, ".csv")), row.names = FALSE, na = "")
  message("Backup saved: ", normalizePath(out)); invisible(out)
}

# ---- Changing things -------------------------------------------------------------------------------
# Field types and lengths as ArcGIS defines them (R reads Integer fields as plain numbers).
.ins_meta <- function(layer) {
  f <- tryCatch(as.data.frame(.ins_open(layer)[["fields"]]), error = function(e) NULL)
  if (is.null(f) || !"name" %in% names(f)) return(NULL)
  f[, intersect(c("name", "type", "length"), names(f)), drop = FALSE]
}
.ins_coerce <- function(v, col, name, meta = NULL) {
  m <- if (!is.null(meta)) meta[meta$name == name, , drop = FALSE] else NULL
  type <- if (!is.null(m) && nrow(m)) m$type[1] else ""
  is_int <- type %in% c("esriFieldTypeInteger", "esriFieldTypeSmallInteger", "esriFieldTypeBigInteger") || is.integer(col)
  if (is.null(v) || (length(v) == 1 && is.na(v))) return(if (is.numeric(col)) NA else NA_character_)
  if (is.numeric(col)) {
    if (!nzchar(trimws(as.character(v)))) return(NA)
    out <- suppressWarnings(as.numeric(v))
    if (is.na(out) || (is_int && out != round(out)))
      stop("Field ", name, " takes ", if (is_int) "whole numbers" else "numbers", "; got \"", v, "\".")
    return(if (is.integer(col)) as.integer(out) else out)
  }
  v <- as.character(v)
  if (!is.null(m) && nrow(m) && "length" %in% names(m) && !is.na(m$length[1]) && m$length[1] > 0 &&
      nchar(v) > m$length[1]) stop("Field ", name, " holds at most ", m$length[1], " characters.")
  v
}
.ins_log <- function(action, layer, name, address, field = "", old = "", new = "", details = "") {
  row <- data.frame(timestamp = as.character(Sys.time()), action = action, layer = INS$log_name[[layer]],
    station_name = name, address = address, field = field, old_value = old, new_value = new,
    details = details, app_user = paste0(Sys.getenv("USERNAME", "unknown"), " (script)"),
    stringsAsFactors = FALSE)
  tryCatch({ ins_connect(); arcgislayers::add_features(.ins_open("audit"), row); TRUE },
    error = function(e) { warning("The change was made, but the Audit Log write failed: ", conditionMessage(e)); FALSE })
}
.ins_label <- function(df, layer) {
  if (layer == "stations") c(.ins_get(df, "station_name")[1], .ins_get(df, "address")[1])
  else c(.ins_get(df, "Site_Host")[1], .ins_get(df, "Site_Address")[1])
}
.ins_check_result <- function(res, what) {
  r <- if (is.list(res) && !is.data.frame(res) && length(res)) res[[1]] else res
  if (is.data.frame(r) && "success" %in% names(r) && !all(as.logical(r$success)))
    stop(what, " was refused by ArcGIS: ", paste(utils::capture.output(print(r)), collapse = " "))
}
.ins_point <- function(lon, lat, crs)
  sf::st_transform(sf::st_sfc(sf::st_point(c(as.numeric(lon), as.numeric(lat))), crs = 4326), crs)

ins_update <- function(objectid, ..., layer = "stations", apply = FALSE, reason = "", .action = "edit") {
  layer <- .ins_layer(layer); fields <- list(...)
  if (layer == "audit") stop("The Audit Log is the history: do not change it.")
  if (length(objectid) != 1) stop("One ObjectId per call. For many rows, loop over them.")
  if (!length(fields) || is.null(names(fields)) || any(!nzchar(names(fields))))
    stop("Name each field to change, e.g. ins_update(57, status = \"Operational\")")
  sfx <- ins_read(layer); oid <- .ins_oid(sfx); gcol <- attr(sfx, "sf_column")
  idx <- which(as.integer(sfx[[oid]]) == as.integer(objectid))
  if (!length(idx)) stop("No ", layer, " row with ObjectId ", objectid, ". Use ins_find() to look it up.")
  real <- vapply(names(fields), function(n) .ins_col(sfx, n), "")
  if (anyNA(real)) stop("Unknown field(s): ", paste(names(fields)[is.na(real)], collapse = ", "),
                        ". Fields on this layer: ", paste(setdiff(names(sfx), c(oid, gcol)), collapse = ", "))
  if (oid %in% real) stop("ObjectId cannot be changed.")
  row <- sfx[idx, , drop = FALSE]; before <- row; meta <- .ins_meta(layer)
  for (k in seq_along(real)) row[[real[k]]] <- .ins_coerce(fields[[k]], sfx[[real[k]]], real[k], meta)
  old <- vapply(real, function(rc) .ins_fmt(.ins_attr(before)[[rc]]), "")
  new <- vapply(real, function(rc) .ins_fmt(.ins_attr(row)[[rc]]), "")
  changed <- unique(real[old != new])
  lab <- .ins_label(.ins_attr(before), layer)
  cat(sprintf("%s ObjectId %s: %s | %s\n", layer, objectid, lab[1], lab[2]))
  print(data.frame(field = real, now = .ins_cut(old, 50), after = .ins_cut(new, 50)), row.names = FALSE, right = FALSE)
  if (layer == "stations") cat("Scenario category:", ins_category(before), "->", ins_category(row), "\n")
  if (!length(changed)) { message("Nothing to change: the row already has these values."); return(invisible(FALSE)) }
  latc <- .ins_col(sfx, "latitude"); lonc <- .ins_col(sfx, "longitude")
  if (any(c(latc, lonc) %in% changed)) {          # moved: move the point too, not just the attributes
    la <- as.numeric(.ins_attr(row)[[latc]]); lo <- as.numeric(.ins_attr(row)[[lonc]])
    if (is.na(la) || is.na(lo)) stop("latitude and longitude cannot be blank.")
    sf::st_geometry(row) <- .ins_point(lo, la, sf::st_crs(sfx))
    cat("The map point moves to", la, ",", lo, "\n")
  }
  if (!isTRUE(apply)) { message("DRY RUN: nothing was changed. Add apply = TRUE (and a reason) to make this change."); return(invisible(FALSE)) }
  if (!nzchar(trimws(reason))) stop("Give a reason = \"...\"; it is written to the Audit Log.")
  ins_backup()
  res <- arcgislayers::update_features(.ins_open(layer), row[, unique(c(oid, changed)), drop = FALSE])
  .ins_check_result(res, "The update")
  after <- .ins_attr(ins_read(layer)); after <- after[as.integer(after[[oid]]) == as.integer(objectid), , drop = FALSE]
  bad <- changed[vapply(changed, function(rc) !identical(.ins_fmt(after[[rc]]), new[match(rc, real)]), TRUE)]
  if (length(bad)) stop("ArcGIS did not keep: ", paste(bad, collapse = ", "), ". Check the row with ins_show(", objectid, ").")
  for (rc in changed) .ins_log(.action, layer, lab[1], lab[2], rc, old[match(rc, real)], new[match(rc, real)], reason)
  message("Done: ", length(changed), " field(s) changed and logged.")
  invisible(TRUE)
}

ins_confirm_open <- function(objectid, network = NULL, ports = NULL, apply = FALSE,
                             reason = "confirmed operational on PlugShare", force = FALSE) {
  # Confirming only makes sense for a Coming Soon station: on any other station the flag below would move it
  # into "opened since Coming Soon" (rule 1). Stop unless the caller says force = TRUE.
  st <- .ins_attr(ins_read("stations")); oid <- .ins_oid(st)
  r <- st[as.integer(st[[oid]]) == as.integer(objectid), , drop = FALSE]
  if (!nrow(r)) stop("No stations row with ObjectId ", objectid, ". Use ins_find() to look it up.")
  cat_now <- ins_category(r)
  if (!cat_now %in% c("Coming_Soon", "Other_Operational_ComingSoon") && !isTRUE(force))
    stop("ObjectId ", objectid, " is not a Coming Soon station (category ", cat_now, "). Confirming it would ",
         "move it to Other_Operational_ComingSoon. Use ins_update() for other changes, or force = TRUE if intended.")
  f <- list(PlugShare_Operational = "Yes", status = "Operational")   # what the Tracker's Confirm writes
  if (!is.null(network)) f$network <- network
  if (!is.null(ports))   f$charger_count <- ports
  do.call(ins_update, c(list(objectid), f, list(layer = "stations", apply = apply, reason = reason, .action = "confirm")))
}

ins_add <- function(..., layer = "stations", apply = FALSE, reason = "", allow_duplicate = FALSE) {
  layer <- .ins_layer(layer); fields <- list(...)
  if (layer == "audit") stop("The Audit Log is the history: do not add to it by hand.")
  need <- if (layer == "stations")
    c("station_name", "address", "state", "latitude", "longitude", "status", "NEVI_creditable") else
    c("Site_Host", "Site_Address", "Latitude", "Longitude", "award_status")
  miss <- need[!.ins_norm(need) %in% .ins_norm(names(fields))]
  if (length(miss)) stop("Missing: ", paste(miss, collapse = ", "))
  val <- function(n) as.character(fields[[which(.ins_norm(names(fields)) == .ins_norm(n))[1]]])
  lat <- suppressWarnings(as.numeric(val("latitude"))); lon <- suppressWarnings(as.numeric(val("longitude")))
  if (is.na(lat) || is.na(lon) || lat < 36 || lat > 43 || lon < -92 || lon > -80)
    stop("latitude/longitude are missing or outside Indiana and its neighbours (swapped, or no minus sign?).")
  if (layer == "stations") {
    if (!val("state") %in% INS$states) stop("state must be one of ", paste(INS$states, collapse = ", "),
                                            " (the Tracker shows no others).")
    if (!toupper(val("NEVI_creditable")) %in% c("Y", "N", "TBD", "EXCEPTION"))
      stop("NEVI_creditable must be Y, N, TBD or Exception.")
  }
  sfx <- ins_read(layer); oid <- .ins_oid(sfx); gcol <- attr(sfx, "sf_column")
  real <- vapply(names(fields), function(n) .ins_col(sfx, n), "")
  if (anyNA(real)) stop("Unknown field(s): ", paste(names(fields)[is.na(real)], collapse = ", "),
                        ". Fields on this layer: ", paste(setdiff(names(sfx), c(oid, gcol)), collapse = ", "))
  # Duplicates: same address, or an existing point within 150 m.
  df <- .ins_attr(sfx); addr_col <- if (layer == "stations") "address" else "Site_Address"
  same <- which(.ins_norm(.ins_get(df, addr_col)) == .ins_norm(val(addr_col)))
  la0 <- suppressWarnings(as.numeric(.ins_get(df, "latitude"))); lo0 <- suppressWarnings(as.numeric(.ins_get(df, "longitude")))
  dist_m <- 6371000 * 2 * asin(sqrt(sin((la0 - lat) * pi / 360)^2 +
            cos(lat * pi / 180) * cos(la0 * pi / 180) * sin((lo0 - lon) * pi / 360)^2))
  near <- which(!is.na(dist_m) & dist_m < 150)
  dup <- unique(c(same, near))
  if (length(dup)) {
    cat("Possible duplicates already in the layer:\n")
    print(data.frame(ObjectId = df[[oid]][dup], name = .ins_cut(.ins_get(df, if (layer == "stations") "station_name" else "Site_Host")[dup], 34),
                     address = .ins_cut(.ins_get(df, addr_col)[dup], 40), metres = round(dist_m[dup])), row.names = FALSE, right = FALSE)
    if (!isTRUE(allow_duplicate)) stop("Not added. If it really is a different station, add allow_duplicate = TRUE.")
  }
  tmpl <- sfx[1, , drop = FALSE]                                  # copy the schema and types from a real row
  for (cc in setdiff(names(tmpl), c(oid, gcol))) tmpl[[cc]][1] <- NA
  meta <- .ins_meta(layer)
  for (k in seq_along(real)) tmpl[[real[k]]][1] <- .ins_coerce(fields[[k]], sfx[[real[k]]], real[k], meta)
  sf::st_geometry(tmpl) <- .ins_point(lon, lat, sf::st_crs(sfx))
  tmpl <- tmpl[, setdiff(names(tmpl), oid), drop = FALSE]        # ArcGIS assigns the ObjectId
  v <- .ins_fmt(unlist(.ins_attr(tmpl)[1, real])); names(v) <- real
  cat("New", layer, "row:\n"); print(data.frame(field = real, value = .ins_cut(v, 70)), row.names = FALSE, right = FALSE)
  if (layer == "stations") cat("Scenario category:", ins_category(tmpl), "\n")
  if (!isTRUE(apply)) { message("DRY RUN: nothing was added. Add apply = TRUE (and a reason) to add it."); return(invisible(FALSE)) }
  if (!nzchar(trimws(reason))) stop("Give a reason = \"...\"; it is written to the Audit Log.")
  ins_backup()
  res <- arcgislayers::add_features(.ins_open(layer), tmpl); .ins_check_result(res, "The add")
  after <- .ins_attr(ins_read(layer))
  hit <- which(.ins_norm(.ins_get(after, addr_col)) == .ins_norm(val(addr_col)))
  if (!length(hit)) stop("ArcGIS accepted the add but the row was not found afterwards. Check with ins_find().")
  new_id <- max(as.integer(after[[oid]][hit]))
  lab <- .ins_label(.ins_attr(tmpl), layer)
  .ins_log("add", layer, lab[1], lab[2], details = paste0(reason, " (ObjectId ", new_id, ", added by script)"))
  message("Done: added as ObjectId ", new_id, " and logged.")
  invisible(new_id)
}

ins_remove <- function(objectid, layer = "stations", apply = FALSE, reason = "") {
  layer <- .ins_layer(layer)
  if (layer == "audit") stop("The Audit Log is the history: do not delete from it.")
  if (length(objectid) != 1) stop("One ObjectId per call.")
  r <- ins_show(objectid, layer)
  lab <- .ins_label(r, layer)
  if (!isTRUE(apply)) { message("DRY RUN: nothing was removed. Add apply = TRUE (and a reason) to remove this row."); return(invisible(FALSE)) }
  if (!nzchar(trimws(reason))) stop("Give a reason = \"...\"; it is written to the Audit Log.")
  bk <- ins_backup()
  res <- arcgislayers::delete_features(.ins_open(layer), object_ids = as.integer(objectid))
  .ins_check_result(res, "The delete")
  after <- .ins_attr(ins_read(layer)); oid <- .ins_oid(after)
  if (any(as.integer(after[[oid]]) == as.integer(objectid))) stop("ArcGIS still has ObjectId ", objectid, ".")
  .ins_log("delete", layer, lab[1], lab[2], details = paste0(reason, " (ObjectId ", objectid,
           "; the full row is in ", file.path(bk, paste0(layer, ".csv")), ")"))
  message("Done: removed and logged. To undo, add it again from the backup with ins_add().")
  invisible(TRUE)
}

message("Indiana station tools loaded: ins_find(), ins_show(), ins_history(), ins_fields(), ins_backup(),\n",
        "  ins_update(), ins_confirm_open(), ins_add(), ins_remove(). Changes are dry runs unless apply = TRUE.")
