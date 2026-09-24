# =============================================================================
# Coming Soon Tracker — Shiny (bslib) app
# INDOT-themed companion to the Indiana NEVI Dashboard. Design language adopted
# from NEVI_National_Dashboard. SQLite-backed shared tracking + live PlugShare
# auto-update (scrapes each location ID's og:title to detect status changes).
# =============================================================================
library(shiny)
library(bslib)
library(bsicons)
library(leaflet)
library(DT)
library(dplyr)
library(DBI)
library(RSQLite)
library(maps)
suppressWarnings(suppressMessages(if (requireNamespace("sf", quietly = TRUE)) library(sf)))
library(httr2)
library(htmltools)
suppressWarnings(library(shinycssloaders))

# ---- file resolution + DB ---------------------------------------------------
find_file <- function(name) {
  for (p in c(file.path("..", name), name, file.path("data", name)))
    if (file.exists(p)) return(p)
  stop(paste("Required file not found:", name))
}
if (!dir.exists("data")) dir.create("data")
DB_PATH <- Sys.getenv("TRACKER_DB", file.path("data", "tracker_store.sqlite"))

# Shared status API (Render) — defined up here (before build_base) because we also
# re-hydrate user-added stations FROM the API at startup. Never hard-code; env vars:
#   STATUS_API_URL    e.g. https://nevi-status-api.onrender.com
#   STATUS_API_TOKEN  the shared write secret (same value set on the Render API)
STATUS_API_URL   <- Sys.getenv("STATUS_API_URL",   "")
STATUS_API_TOKEN <- Sys.getenv("STATUS_API_TOKEN", "")

INDOT <- list(navy = "#002F6C", navy_dark = "#001A40", gold = "#FFC72C",
              green = "#2E7D32", teal = "#17A2B8", red = "#DC3545", gray = "#787878",
              amber = "#E8910C", newcs = "#7E57C2",   # violet = user-added "New Coming-Soon"
              brown = "#8D6E63")                       # Not-on-PlugShare (frees gray for Low confidence)

# ---- Access credentials (shared login gate) --------------------------------
# A single shared username/password gates the whole app. Defaults are provided so it
# works out of the box, but on Posit Connect Cloud set TRACKER_USER / TRACKER_PASS in
# Settings -> Vars to override them WITHOUT putting the password in the public repo.
AUTH_USER <- Sys.getenv("TRACKER_USER", "INDOTtracker")
AUTH_PASS <- Sys.getenv("TRACKER_PASS", "INDOTcomingsoon?!2026")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# States this tracker covers. SINGLE SOURCE OF TRUTH: used by build_base()'s filter,
# the sidebar State checkboxes, and the Add/Edit station dropdowns. Previously the
# sidebar built its choices from whatever states happened to exist at startup, so a
# station added in a new state (e.g. OH) became invisible - present in the layer and
# the log, but filtered off the map and out of the KPI counts.
TRACKER_STATES <- c("IN", "IL", "KY", "MI", "OH")

slugify <- function(x) tolower(gsub("(^-|-$)", "", gsub("[^A-Za-z0-9]+", "-", trimws(x))))

# ---- Custom (user-added) stations -------------------------------------------
# Stations entered through the "Add Station" form are stored in their OWN table so they
# survive restarts, then folded into the station universe by build_base(). From that
# point a custom station behaves exactly like a master_Data.csv Coming Soon site: shown
# on the map, scanned by the live check, and flagged for review when it goes operational.
CUSTOM_COLS <- c("station_id","station_name","address","state","lat","lon",
                 "location_id","network","plugs","chargers","open_date","notes","added_at",
                 "data_source","confidence_level")
ensure_custom_table <- function(con) {
  if (!dbExistsTable(con, "custom_stations")) {
    empty <- as.data.frame(setNames(rep(list(character(0)), length(CUSTOM_COLS)), CUSTOM_COLS),
                           stringsAsFactors = FALSE)
    dbWriteTable(con, "custom_stations", empty)
  } else {                                   # migrate older local tables to new columns
    flds <- dbListFields(con, "custom_stations")
    for (cc in setdiff(CUSTOM_COLS, flds))
      dbExecute(con, sprintf("ALTER TABLE custom_stations ADD COLUMN %s TEXT DEFAULT ''", cc))
  }
}
read_custom_stations <- function() {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  ensure_custom_table(con); dbReadTable(con, "custom_stations")
}
add_custom_station <- function(rec) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  ensure_custom_table(con); dbAppendTable(con, "custom_stations", rec[, CUSTOM_COLS])
}
custom_exists <- function(id) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con)); ensure_custom_table(con)
  nrow(dbGetQuery(con, "SELECT 1 FROM custom_stations WHERE station_id = ? LIMIT 1",
                  params = list(id))) > 0
}
# Remove a custom station entirely: from its own table AND the tracking overlay.
delete_custom_station <- function(id) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  dbExecute(con, "DELETE FROM custom_stations WHERE station_id = ?", params = list(id))
  dbExecute(con, "DELETE FROM tracking WHERE station_id = ?",        params = list(id))
}
# Update an existing custom station's editable fields (used by the Edit dialog).
update_custom_station <- function(id, f) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  dbExecute(con, "UPDATE custom_stations SET station_name=?, state=?, lat=?, lon=?,
                  location_id=?, network=?, plugs=?, chargers=?, open_date=?, notes=?,
                  data_source=?, confidence_level=? WHERE station_id=?",
            params = list(f$station_name, f$state, f$lat, f$lon, f$location_id, f$network,
                          f$plugs, f$chargers, f$open_date, f$notes,
                          f$data_source %||% "", f$confidence_level %||% "", id))
  # keep the tracking overlay's mutable fields in sync with the edit
  dbExecute(con, "UPDATE tracking SET network=?, plugs=?, chargers=?, notes=?, updated_at=? WHERE station_id=?",
            params = list(f$network, f$plugs, f$chargers, f$notes, as.character(Sys.time()), id))
}
# Insert a fresh tracking row for a runtime-added station (Coming Soon, no review flag),
# so the merged() left-join has its mutable fields immediately — without a restart.
seed_tracking <- function(rec) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  row <- data.frame(station_id = rec$station_id, ps_status = "Coming Soon", operational = "",
    network = rec$network, plugs = rec$plugs, chargers = rec$chargers, notes = rec$notes,
    verified = "", verified_date = "", updated_at = as.character(Sys.time()),
    last_checked = "", review_flag = "", review_at = "", stringsAsFactors = FALSE)
  dbAppendTable(con, "tracking", row)
}
# Map a custom_stations data.frame onto the BASE column layout used everywhere else.
custom_to_base <- function(cu) {
  if (is.null(cu) || nrow(cu) == 0) return(NULL)
  # Stations added through this app appear in the Tracker REGARDLESS of type.
  # Previously only Coming_Soon customs survived this function, so a station added
  # as NEVI Creditable saved correctly to ArcGIS and showed up in the Scenario tool
  # but was invisible in the Tracker that created it - indistinguishable from data
  # loss to the person who entered it (INDOT review, Aug 2026).
  ds0 <- ifelse(is.na(cu$data_source) | cu$data_source == "", "Coming_Soon",
                as.character(cu$data_source))
  is_cs <- ds0 == "Coming_Soon"
  nz  <- function(x) ifelse(is.na(x), "", as.character(x))
  loc <- trimws(nz(cu$location_id))
  data.frame(
    station_id = cu$station_id, station_name = nz(cu$station_name), address = nz(cu$address),
    state = nz(cu$state),
    lat = suppressWarnings(as.numeric(cu$lat)), lon = suppressWarnings(as.numeric(cu$lon)),
    location_id = loc,
    plugshare_url = ifelse(nzchar(loc), paste0("https://www.plugshare.com/location/", loc), ""),
    # Non-Coming-Soon types are operational by definition: seed them Operational so
    # they render correctly AND never enter the PlugShare review queue (run_checks
    # only flags rows whose current status is Coming Soon).
    ps_status = ifelse(is_cs, "Coming Soon", "Operational"),
    operational = ifelse(is_cs, "", "Yes"),
    master_operational = !is_cs,
    network = nz(cu$network), plugs = nz(cu$plugs), chargers = nz(cu$chargers),
    notes = nz(cu$notes), open_date = nz(cu$open_date), verified = "",
    data_source = ds0, confidence_level = nz(cu$confidence_level), is_custom = TRUE,
    stringsAsFactors = FALSE)
}

# ---- Custom-station API client (the DURABLE store on the Render disk) ---------
# The local SQLite is wiped whenever Connect Cloud restarts the container, so the
# authoritative copy of user-added stations lives on the Render API's persistent
# disk. The Tracker WRITES through to the API on save/edit/delete, and on startup
# RE-HYDRATES its local table from the API — so added stations survive restarts and
# are shared across everyone. Every call is a safe no-op if the API is unreachable.
api_list_stations <- function() {
  if (!nzchar(STATUS_API_URL)) return(NULL)
  tryCatch({
    resp <- request(paste0(STATUS_API_URL, "/stations")) |> req_timeout(15) |> req_perform()
    st <- resp_body_json(resp, simplifyVector = FALSE)$stations
    if (is.null(st) || length(st) == 0) return(data.frame())
    do.call(rbind, lapply(st, function(s)
      as.data.frame(lapply(s, function(v) if (is.null(v)) "" else as.character(v)),
                    stringsAsFactors = FALSE)))
  }, error = function(e) { message("Station API list failed: ", conditionMessage(e)); NULL })
}
api_save_station <- function(rec) {                       # add or update (upsert)
  if (!nzchar(STATUS_API_URL)) return(invisible(FALSE))
  tryCatch({
    request(paste0(STATUS_API_URL, "/stations")) |>
      req_method("POST") |> req_headers(`X-API-Token` = STATUS_API_TOKEN) |>
      req_body_json(as.list(rec[1, ])) |> req_timeout(15) |> req_perform()
    TRUE
  }, error = function(e) { message("Station API save failed: ", conditionMessage(e)); FALSE })
}
api_delete_station <- function(id) {
  if (!nzchar(STATUS_API_URL)) return(invisible(FALSE))
  tryCatch({
    request(paste0(STATUS_API_URL, "/stations")) |>
      req_method("DELETE") |> req_headers(`X-API-Token` = STATUS_API_TOKEN) |>
      req_body_json(list(station_id = id)) |> req_timeout(15) |> req_perform()
    TRUE
  }, error = function(e) { message("Station API delete failed: ", conditionMessage(e)); FALSE })
}
# Mirror the durable API list into the local table at startup (API is the source of
# truth). If the API is unreachable, keep whatever is local — never wipe blindly.
sync_custom_from_api <- function() {
  remote <- api_list_stations()
  if (is.null(remote)) return(invisible(FALSE))           # unreachable -> leave local as-is
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con)); ensure_custom_table(con)
  dbExecute(con, "DELETE FROM custom_stations")
  if (nrow(remote) > 0) {
    keep <- intersect(CUSTOM_COLS, names(remote))
    dbAppendTable(con, "custom_stations", remote[, keep, drop = FALSE])
  }
  invisible(TRUE)
}
# Re-hydrate OPERATIONAL confirmations from the durable API (GET /status) on startup.
# Without this, a Connect Cloud restart wipes the Tracker's local confirmation state
# while the API (and the Scenario tool) still show the station operational — a split
# brain where the Reset button isn't even available to fix it. Re-hydrating keeps the
# Tracker's view in sync with the durable source of truth. Runs after init_db().
sync_operational_from_api <- function() {
  if (!nzchar(STATUS_API_URL)) return(invisible(FALSE))
  ops <- tryCatch({
    resp <- request(paste0(STATUS_API_URL, "/status")) |> req_timeout(15) |> req_perform()
    resp_body_json(resp, simplifyVector = FALSE)$stations
  }, error = function(e) { message("Operational re-hydrate failed: ", conditionMessage(e)); NULL })
  if (is.null(ops) || length(ops) == 0) return(invisible(FALSE))
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  for (s in ops) {
    key <- s$station_id %||% ""
    if (!nzchar(key)) next
    dbExecute(con, "UPDATE tracking SET ps_status='Operational (confirmed)', operational='Yes',
                    review_flag='', review_at='' WHERE station_id = ?", params = list(key))
  }
  invisible(TRUE)
}

# =============================================================================
# ArcGIS Online editable layers (Option B durable store) ----------------------
# The Indiana NEVI Stations + R1 Awards hosted feature layers are the durable,
# shared source of truth (replacing the Render status API). Every function below
# is a SAFE NO-OP unless env ARC_SOURCE_ENABLED=true AND ARC_CLIENT_ID /
# ARC_CLIENT_SECRET are set, so the app behaves exactly as before until enabled.
# Design: the layers are tiny (145 / 28 rows) so we read the whole layer, match a
# row by its natural key (address for stations), and do surgical OBJECTID-based
# update/add/delete. Real ArcGIS field names + types come straight from the read,
# so we never guess at ArcGIS's name sanitization on the write side.
# =============================================================================
ARC_ENABLED      <- identical(tolower(Sys.getenv("ARC_SOURCE_ENABLED", "")), "true")
ARC_PORTAL       <- Sys.getenv("ARC_PORTAL", "https://hntbcorp.maps.arcgis.com")
ARC_STATIONS_URL <- Sys.getenv("ARC_STATIONS_URL",
  "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/Indiana_NEVI_Stations/FeatureServer/0")
ARC_AWARDS_URL   <- Sys.getenv("ARC_AWARDS_URL",
  "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/Indiana_R1_Awards/FeatureServer/0")

# Canonical column names (as the original CSV headers read.csv-style). Used to rename
# ArcGIS's sanitized field names back to what the app's code expects.
STATION_COLS <- c("station_name","site_type","status","address","state","longitude",
  "latitude","network","ccs1_ports","ccs1_power_per_port","nacs_ports","nacs_power_per_port",
  "charger_count","total_power","amenities","open_24_7","last_updated","user_feedback",
  "NEVI_creditable","Coming_Soon_Status","SDL_notes","X1.Mile","X3.Miles","X5.Miles",
  "PlugShare_Operational","open_date")
AWARD_COLS <- c("Site.","DES.","Contract.Prefix","Contract.","Applicant","Location",
  "Site.Address","Site.Host","EVSE.Supplier","EVSE.Installer.Contractor",
  "Number.of.Funded.Ports","Total.Number.of.Ports","Total.Power..kW.",
  "Existing.Charging.Infra","Utility.Company","Existing.Charging.Infrastructure",
  "Longitude","Latitude")

arc_ready <- function() {
  ARC_ENABLED &&
    requireNamespace("arcgislayers", quietly = TRUE) &&
    requireNamespace("arcgisutils", quietly = TRUE) &&
    requireNamespace("sf", quietly = TRUE) &&
    nzchar(Sys.getenv("ARC_CLIENT_ID"))
}
.arc_authed <- FALSE
.arc_token_exp <- 0
# The OAuth app token lives only 2 HOURS and has no refresh token. Authenticating once per
# process (the old behaviour) meant that after 2 h every ArcGIS write - edits, adds and the
# audit log - silently failed until the container restarted (Scott, Sep 2026: port edit
# lost; "ArcGIS write FAILED" on Add Station). Re-authenticate whenever the token is within
# 5 minutes of expiry. Cheap when valid: a single time comparison.
.arc_auth <- function(force = FALSE) {
  if (!force && .arc_authed && as.numeric(Sys.time()) < .arc_token_exp - 300)
    return(invisible(TRUE))
  tok <- arcgisutils::auth_client(
    client = Sys.getenv("ARC_CLIENT_ID"),
    secret = Sys.getenv("ARC_CLIENT_SECRET"),
    host   = ARC_PORTAL)
  arcgisutils::set_arc_token(tok)
  exp <- suppressWarnings(as.numeric(tok$expires_at))
  .arc_token_exp <<- if (length(exp) && !is.na(exp)) exp else as.numeric(Sys.time()) + 3600
  .arc_authed <<- TRUE
  invisible(TRUE)
}
.arc_norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))

# Cache each layer's opened handle + its sf snapshot (with geometry, real field
# names, and the OID column). Invalidate the snapshot after any write.
.arc_lyr_cache  <- new.env(parent = emptyenv())
.arc_snap_cache <- new.env(parent = emptyenv())
arc_layer <- function(url) {
  .arc_auth()   # renews an expiring token before every write (see .arc_auth)
  if (is.null(.arc_lyr_cache[[url]])) .arc_lyr_cache[[url]] <- arcgislayers::arc_open(url)
  .arc_lyr_cache[[url]]
}
arc_snapshot <- function(url, refresh = FALSE) {
  if (refresh || is.null(.arc_snap_cache[[url]])) {
    .arc_auth()
    sfx <- arcgislayers::arc_read(url)
    .arc_snap_cache[[url]] <- sfx
  }
  .arc_snap_cache[[url]]
}
# Read a layer as a plain data.frame with canonical (CSV-style) column names — a
# drop-in for the old read.csv() calls so downstream code is unchanged.
arc_canonical_df <- function(url, canonical_cols) {
  sfx <- arc_snapshot(url)
  df  <- as.data.frame(sf::st_drop_geometry(sfx), stringsAsFactors = FALSE)
  lut <- stats::setNames(canonical_cols, .arc_norm(canonical_cols))
  nm  <- names(df); for (i in seq_along(nm)) { k <- .arc_norm(nm[i]); if (!is.na(lut[k])) nm[i] <- lut[k] }
  names(df) <- nm
  # Safety net: if a row's lat/lon attributes are blank (e.g. a point digitized in
  # ArcGIS Pro without filling the fields), recover them from the geometry — otherwise
  # the row silently disappears from every map and from the corridor analysis.
  latc <- names(df)[.arc_norm(names(df)) == "latitude"]
  lonc <- names(df)[.arc_norm(names(df)) == "longitude"]
  if (length(latc) && length(lonc)) {
    gap <- is.na(suppressWarnings(as.numeric(df[[latc[1]]]))) |
           is.na(suppressWarnings(as.numeric(df[[lonc[1]]])))
    if (any(gap)) {
      xy <- try(sf::st_coordinates(sf::st_transform(sfx, 4326)), silent = TRUE)
      if (!inherits(xy, "try-error") && nrow(xy) == nrow(df)) {
        df[[latc[1]]][gap] <- xy[gap, 2]
        df[[lonc[1]]][gap] <- xy[gap, 1]
        message(sprintf("Recovered lat/lon from geometry for %d row(s).", sum(gap)))
      }
    }
  }
  df
}
# Real ArcGIS column name for a canonical name (matched normalized); NA if absent.
.arc_col <- function(sfx, canonical) {
  nm <- names(sfx); hit <- nm[.arc_norm(nm) == .arc_norm(canonical)]
  if (length(hit)) hit[1] else NA_character_
}
.arc_oid_col <- function(sfx) { nm <- names(sfx); hit <- nm[.arc_norm(nm) == "objectid"]; if (length(hit)) hit[1] else NA_character_ }
# Row index in the snapshot whose key_field equals key_value (case/space-insensitive).
.arc_match_row <- function(sfx, key_field, key_value) {
  kc <- .arc_col(sfx, key_field); if (is.na(kc)) return(integer(0))
  which(trimws(tolower(as.character(sfx[[kc]]))) == trimws(tolower(key_value)))
}
# Coerce a value to the target column's type so we never send a string to an
# Integer/Double field (which ArcGIS would reject).
.arc_coerce <- function(v, col) {
  if (is.integer(col)) return(suppressWarnings(as.integer(v)))
  if (is.numeric(col)) return(suppressWarnings(as.numeric(v)))
  as.character(v)
}
# ---- Audit log ---------------------------------------------------------------
# Every add / edit / delete / confirm / reset appends one row to a hosted ArcGIS TABLE,
# so there is a durable history that survives restarts — and, unlike ArcGIS editor
# tracking, records DELETIONS (an editor-tracked row simply disappears when deleted).
# Safe no-op until ARC_AUDIT_URL is set. Logging never blocks the user's action: a
# failure here is reported to the console but the edit itself still succeeds.
ARC_AUDIT_URL <- Sys.getenv("ARC_AUDIT_URL",
  "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/Indiana_Tracker_Audit_Log/FeatureServer/0")

arc_log <- function(action, layer = "Stations", station_name = "", address = "",
                    field = "", old_value = "", new_value = "", details = "") {
  if (!arc_ready() || !nzchar(ARC_AUDIT_URL)) return(invisible(FALSE))
  tryCatch({
    .arc_auth()
    nz <- function(x) { x <- as.character(x %||% ""); if (is.na(x)) "" else x }
    row <- data.frame(
      timestamp    = as.character(Sys.time()),
      action       = nz(action),      layer     = nz(layer),
      station_name = nz(station_name), address  = nz(address),
      field        = nz(field),        old_value = nz(old_value),
      new_value    = nz(new_value),    details  = nz(details),
      app_user     = nz(AUTH_USER),
      stringsAsFactors = FALSE)
    arcgislayers::add_features(arc_layer(ARC_AUDIT_URL), row)
    invisible(TRUE)
  }, error = function(e) {
    message("Audit log write failed: ", conditionMessage(e)); invisible(FALSE)
  })
}

# Map Tracker station fields (a data.frame row or named list carrying station_name,
# address, state, network, chargers, open_date, notes, data_source, confidence_level)
# onto the ArcGIS Stations canonical fields. Used by Add Station and Edit (a new or
# fully-specified row). charger_count is only included when it parses as an integer.
arc_station_fields <- function(x) {
  g  <- function(k) { v <- x[[k]]; if (is.null(v) || length(v) == 0 || is.na(v)) "" else trimws(as.character(v)) }
  ds <- g("data_source"); if (!nzchar(ds)) ds <- "Coming_Soon"
  # Map the Add-Station type to the exact fields Scenario's classifier reads, so each
  # type lands in the right Scenario layer:
  #   Coming_Soon / R2 Proposal -> TBD + status "Coming Soon"  (future stations)
  #   NEVI_Creditable_Stations  -> NEVI_creditable = Y
  #   Tesla_Supercharger        -> network text contains "Tesla" (Scenario keys on that)
  #   anything else             -> operational / other
  # (NEVI Awarded Sites are routed to the Awards layer instead — see the Add handler.)
  nevi <- switch(ds,
    "Coming_Soon" = "TBD", "Indiana R2 NEVI Proposals" = "TBD",
    "NEVI_Creditable_Stations" = "Y", "Tesla_Supercharger" = "N", "N")
  status <- if (ds %in% c("Coming_Soon", "Indiana R2 NEVI Proposals")) "Coming Soon" else "Operational"
  # Confidence rides in Coming_Soon_Status, which is what BOTH apps already use to derive
  # it. Each level gets a DISTINCT value so the edit round-trips (previously Medium and
  # Low both wrote "Announced", so choosing Low silently reverted to Medium).
  cs_status <- if (ds == "Coming_Soon")
    switch(g("confidence_level"),
           "High" = "Constructed",   # matches the layer's existing vocabulary
           "Medium" = "Announced",
           "Low" = "Planned",
           "") else ""
  network <- g("network")
  if (ds == "Tesla_Supercharger" && !grepl("tesla", tolower(network)))
    network <- if (nzchar(network)) paste0(network, " / Tesla") else "Tesla"
  # plugshare_id makes the PlugShare link DURABLE. Without it the id lived only in the
  # container-local SQLite, so after a restart a tracker-added station came back with no
  # PlugShare link: it showed as "Not on PlugShare" and was skipped by the live check
  # (run_checks only processes rows with a location_id). arc_add/arc_update silently drop
  # fields the layer does not have, so this is a safe no-op until the field is created.
  out <- list(station_name = g("station_name"), address = g("address"), state = g("state"),
              network = network, status = status, NEVI_creditable = nevi,
              Coming_Soon_Status = cs_status, open_date = g("open_date"), SDL_notes = g("notes"),
              plugshare_id = g("location_id"))
  ch <- suppressWarnings(as.integer(g("chargers")))
  if (!is.na(ch)) out$charger_count <- ch
  out
}
# Map an Add-Station record onto the ArcGIS R1 Awards layer fields, used when the
# chosen type is "NEVI Awarded Sites" (Scenario reads awarded sites from that layer,
# not the stations layer). Only the fields the station form can supply are set.
arc_award_fields <- function(x) {
  g <- function(k) { v <- x[[k]]; if (is.null(v) || length(v) == 0 || is.na(v)) "" else trimws(as.character(v)) }
  out <- list("Site.Host" = g("station_name"), "Site.Address" = g("address"),
              "Applicant" = g("station_name"), "Location" = g("state"))
  ch <- suppressWarnings(as.integer(g("chargers")))
  if (!is.na(ch)) out[["Number.of.Funded.Ports"]] <- ch
  out
}

# Update fields on the row identified by key_field=key_value. `fields` is a named
# list of canonical_name -> new value. Returns TRUE if a row was updated.
arc_update <- function(url, key_field, key_value, fields) {
  if (!arc_ready()) return(FALSE)
  tryCatch({
    sfx <- arc_snapshot(url)
    idx <- .arc_match_row(sfx, key_field, key_value)
    if (!length(idx)) return(FALSE)
    oid <- .arc_oid_col(sfx)
    row <- sfx[idx[1], , drop = FALSE]
    real_changed <- character(0)
    for (n in names(fields)) {
      rc <- .arc_col(sfx, n)
      if (!is.na(rc)) { row[[rc]] <- .arc_coerce(fields[[n]], sfx[[rc]]); real_changed <- c(real_changed, rc) }
    }
    if (!length(real_changed)) return(FALSE)
    upd <- row[, unique(c(oid, real_changed)), drop = FALSE]   # OID + changed cols (keeps geometry)
    arcgislayers::update_features(arc_layer(url), upd)
    arc_snapshot(url, refresh = TRUE)
    TRUE
  }, error = function(e) { message("ArcGIS update failed: ", conditionMessage(e)); FALSE })
}

# Update fields on the row with the given ObjectId (used by the Awards editor, which
# has no natural text key). `fields` = named list canonical_name -> value.
arc_update_oid <- function(url, oid, fields) {
  if (!arc_ready()) return(FALSE)
  tryCatch({
    sfx  <- arc_snapshot(url)
    oidc <- .arc_oid_col(sfx)
    idx  <- which(as.integer(sfx[[oidc]]) == as.integer(oid))
    if (!length(idx)) return(FALSE)
    row  <- sfx[idx[1], , drop = FALSE]; real_changed <- character(0)
    for (n in names(fields)) {
      rc <- .arc_col(sfx, n)
      if (!is.na(rc)) { row[[rc]] <- .arc_coerce(fields[[n]], sfx[[rc]]); real_changed <- c(real_changed, rc) }
    }
    if (!length(real_changed)) return(FALSE)
    upd <- row[, unique(c(oidc, real_changed)), drop = FALSE]
    arcgislayers::update_features(arc_layer(url), upd)
    arc_snapshot(url, refresh = TRUE)
    TRUE
  }, error = function(e) { message("ArcGIS update(oid) failed: ", conditionMessage(e)); FALSE })
}
# Delete the row with the given ObjectId. Returns TRUE if deleted.
arc_delete_oid <- function(url, oid) {
  if (!arc_ready()) return(FALSE)
  tryCatch({
    arcgislayers::delete_features(arc_layer(url), object_ids = as.integer(oid))
    arc_snapshot(url, refresh = TRUE)
    TRUE
  }, error = function(e) { message("ArcGIS delete(oid) failed: ", conditionMessage(e)); FALSE })
}

# Delete the row identified by key_field=key_value. Returns TRUE if deleted.
arc_delete <- function(url, key_field, key_value) {
  if (!arc_ready()) return(FALSE)
  tryCatch({
    sfx <- arc_snapshot(url)
    idx <- .arc_match_row(sfx, key_field, key_value)
    if (!length(idx)) return(FALSE)
    oid <- .arc_oid_col(sfx)
    ids <- as.integer(sfx[[oid]][idx])
    arcgislayers::delete_features(arc_layer(url), object_ids = ids)
    arc_snapshot(url, refresh = TRUE)
    TRUE
  }, error = function(e) { message("ArcGIS delete failed: ", conditionMessage(e)); FALSE })
}

# Add a new feature. `fields` = named list canonical_name -> value; lon/lat build
# the point geometry in the layer's own CRS. Returns TRUE on success.
arc_add <- function(url, fields, lon, lat) {
  if (!arc_ready()) return(FALSE)
  tryCatch({
    sfx <- arc_snapshot(url)
    tmpl <- sfx[1, , drop = FALSE]                       # copy schema/types from an existing row
    oid  <- .arc_oid_col(sfx)
    gcol <- attr(sfx, "sf_column")                       # the geometry column (must NOT be blanked)
    for (cc in setdiff(names(tmpl), c(oid, gcol))) tmpl[[cc]][1] <- NA   # blank the attributes
    for (n in names(fields)) { rc <- .arc_col(sfx, n); if (!is.na(rc)) tmpl[[rc]][1] <- .arc_coerce(fields[[n]], sfx[[rc]]) }
    # ALWAYS populate the layer's latitude/longitude ATTRIBUTE columns from the same
    # point used for geometry. Both apps read these attributes (they drop geometry), so
    # a row without them is invisible on every map and excluded from corridor analysis.
    for (cc in c("latitude", "longitude")) {
      rc <- .arc_col(sfx, cc)
      if (!is.na(rc)) tmpl[[rc]][1] <- .arc_coerce(if (cc == "latitude") lat else lon, sfx[[rc]])
    }
    pt <- sf::st_transform(
      sf::st_sfc(sf::st_point(c(as.numeric(lon), as.numeric(lat))), crs = 4326),
      sf::st_crs(sfx))
    sf::st_geometry(tmpl) <- pt
    if (!is.na(oid)) tmpl <- tmpl[, setdiff(names(tmpl), oid), drop = FALSE]  # let service assign OBJECTID
    arcgislayers::add_features(arc_layer(url), tmpl)
    arc_snapshot(url, refresh = TRUE)
    TRUE
  }, error = function(e) { message("ArcGIS add failed: ", conditionMessage(e)); FALSE })
}

# Rebuild the local custom-station registry FROM ARCGIS. This replaces the old Render
# re-hydration: the layer is now the durable home, and rows tagged added_by_tracker="Yes"
# are the stations someone added through this app. Without this, a Connect Cloud restart
# (which wipes the container's SQLite) empties "Recently Added" and zeroes the
# "New Coming-Soon" count even though the stations themselves are safe in ArcGIS.
# Safe no-op if ArcGIS is off or the added_by_tracker field doesn't exist yet.
sync_custom_from_arcgis <- function() {
  if (!arc_ready()) return(invisible(FALSE))
  df <- tryCatch(arc_canonical_df(ARC_STATIONS_URL, STATION_COLS),
                 error = function(e) {
                   message("ArcGIS custom re-hydrate failed: ", conditionMessage(e)); NULL })
  if (is.null(df) || nrow(df) == 0) return(invisible(FALSE))
  fc <- names(df)[.arc_norm(names(df)) == "addedbytracker"]
  if (!length(fc)) return(invisible(FALSE))          # field not added to the layer yet
  keep <- !is.na(df[[fc[1]]]) & toupper(trimws(as.character(df[[fc[1]]]))) == "YES"
  sub  <- df[keep, , drop = FALSE]
  g <- function(col) {
    hit <- names(sub)[.arc_norm(names(sub)) == .arc_norm(col)]
    if (length(hit)) ifelse(is.na(sub[[hit[1]]]), "", as.character(sub[[hit[1]]]))
    else rep("", nrow(sub))
  }
  cs_status <- g("Coming_Soon_Status")
  # Mirror build_base()'s classification so the registry agrees with the map.
  .cr <- function(x) toupper(trimws(x))
  nevi_cr <- .cr(g("NEVI_creditable")); st_txt <- g("status")
  net_txt <- g("network");              ps_op   <- .cr(g("PlugShare_Operational"))
  arc_ds <- ifelse(ps_op == "YES", "Other_Operational_ComingSoon",
            ifelse(nevi_cr == "Y", "NEVI_Creditable_Stations",
            ifelse(grepl("Tesla", net_txt, ignore.case = TRUE), "Tesla_Supercharger",
            ifelse(nevi_cr == "TBD" | grepl("Coming Soon", st_txt, ignore.case = TRUE),
                   "Coming_Soon", "Other_Operational"))))
  rec <- data.frame(
    station_id = vapply(g("address"), slugify, character(1), USE.NAMES = FALSE),
    station_name = g("station_name"), address = g("address"), state = g("state"),
    # Read the PlugShare id back from the layer (blank if the field is absent), so the
    # link and the automatic PlugShare check survive a Connect Cloud restart.
    lat = g("latitude"), lon = g("longitude"), location_id = g("plugshare_id"),
    network = g("network"), plugs = "", chargers = g("charger_count"),
    open_date = g("open_date"), notes = g("SDL_notes"), added_at = g("added_at"),
    # Preserve the station's REAL type. This used to hardcode Coming_Soon, so after a
    # restart every tracker-added station came back mislabelled as Coming Soon.
    data_source = arc_ds,
    confidence_level = ifelse(cs_status %in% c("Constructed", "Construction"), "High",
                       ifelse(cs_status == "Announced", "Medium",
                       ifelse(cs_status == "Planned", "Low", ""))),
    stringsAsFactors = FALSE)
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con)); ensure_custom_table(con)
  dbExecute(con, "DELETE FROM custom_stations")
  if (nrow(rec) > 0) dbAppendTable(con, "custom_stations", rec[, CUSTOM_COLS])
  message(sprintf("Re-hydrated %d tracker-added station(s) from ArcGIS.", nrow(rec)))
  invisible(TRUE)
}

# Re-hydrate OPERATIONAL confirmations FROM ARCGIS. Confirming a station writes
# PlugShare_Operational="Yes" to the layer (durable) AND flips the row in the local
# SQLite (ephemeral - Connect Cloud wipes it on every restart). The old re-hydration
# read the Render status API, which is retired, so after the ArcGIS migration nothing
# restored the confirmations: every restart the Tracker forgot them and the PlugShare
# check re-flagged the same stations for review, even though the layer and the
# Scenario tool both had them right. This closes that gap.
sync_operational_from_arcgis <- function() {
  if (!arc_ready()) return(invisible(FALSE))
  df <- tryCatch(arc_canonical_df(ARC_STATIONS_URL, STATION_COLS),
                 error = function(e) {
                   message("ArcGIS operational re-hydrate failed: ", conditionMessage(e)); NULL })
  if (is.null(df) || nrow(df) == 0) return(invisible(FALSE))
  oc <- names(df)[.arc_norm(names(df)) == "plugshareoperational"]
  ac <- names(df)[.arc_norm(names(df)) == "address"]
  if (!length(oc) || !length(ac)) return(invisible(FALSE))
  keep <- !is.na(df[[oc[1]]]) & toupper(trimws(as.character(df[[oc[1]]]))) == "YES"
  addrs <- as.character(df[[ac[1]]][keep])
  addrs <- addrs[!is.na(addrs) & nzchar(trimws(addrs))]
  if (!length(addrs)) return(invisible(FALSE))
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  n <- 0L
  for (a in addrs) {
    n <- n + dbExecute(con,
      "UPDATE tracking SET ps_status='Operational (confirmed)', operational='Yes',
              review_flag='', review_at='' WHERE station_id = ?",
      params = list(slugify(a)))
  }
  message(sprintf("Re-hydrated %d operational confirmation(s) from ArcGIS.", n))
  invisible(TRUE)
}

# ---- base data from master + verifications ----------------------------------
build_base <- function() {
  e <- new.env(); sys.source(find_file("verifications.R"), envir = e)
  VERIF <- e$VERIF; verif_idx <- e$verif_idx
  # ArcGIS is the source of truth. Fall back to a local CSV only if one is present
  # (dev without credentials); otherwise a clear error rather than silent emptiness.
  raw <- if (arc_ready()) {
    arc_canonical_df(ARC_STATIONS_URL, STATION_COLS)
  } else if (file.exists(find_file("master_Data.csv"))) {
    read.csv(find_file("master_Data.csv"), stringsAsFactors = FALSE, fileEncoding = "latin1")
  } else {
    stop("No station data source: set ARC_SOURCE_ENABLED=true with ArcGIS credentials ",
         "(master_Data.csv has been removed).")
  }
  md <- raw
  names(md)[names(md) == "NEVI_creditable"]       <- "nevi_creditable"
  names(md)[names(md) == "Coming_Soon_Status"]    <- "coming_soon_status"
  names(md)[names(md) == "PlugShare_Operational"] <- "plugshare_operational"
  names(md) <- tolower(names(md))
  if (!"plugshare_operational" %in% names(md)) md$plugshare_operational <- NA
  cr <- function(x) toupper(trimws(as.character(x)))
  md$data_source <- dplyr::case_when(
    !is.na(md$plugshare_operational) & cr(md$plugshare_operational) == "YES" ~ "Other_Operational_ComingSoon",
    !is.na(md$nevi_creditable) & cr(md$nevi_creditable) == "Y" ~ "NEVI_Creditable_Stations",
    (!is.na(md$nevi_creditable) & cr(md$nevi_creditable) == "TBD") &
      (!is.na(md$status) & grepl("Coming Soon", md$status, ignore.case = TRUE)) ~ "Coming_Soon",
    !is.na(md$network) & grepl("Tesla", md$network, ignore.case = TRUE) ~ "Tesla_Supercharger",
    (!is.na(md$nevi_creditable) & cr(md$nevi_creditable) == "TBD") |
      (!is.na(md$status) & grepl("Coming Soon", md$status, ignore.case = TRUE)) ~ "Coming_Soon",
    !is.na(md$nevi_creditable) & cr(md$nevi_creditable) == "N" ~ "Other_Operational",
    TRUE ~ "Other_Operational")
  cs <- md %>% filter(state %in% TRACKER_STATES,
                      data_source %in% c("Coming_Soon","Other_Operational_ComingSoon"))
  # Stations added through this app are tagged in the LAYER (added_by_tracker = "Yes"),
  # which is what makes "New Coming-Soon" and the violet markers survive a restart.
  # Previously this identity lived only in the local SQLite registry, which Connect
  # Cloud wipes. Falls back to FALSE if the field hasn't been added to the layer yet.
  cs_added <- if ("added_by_tracker" %in% names(cs))
    !is.na(cs$added_by_tracker) & toupper(trimws(as.character(cs$added_by_tracker))) == "YES"
  else rep(FALSE, nrow(cs))
  gv <- function(vi, col) if (!is.na(vi)) VERIF[[col]][vi] else ""
  master_df <- do.call(rbind, lapply(seq_len(nrow(cs)), function(i) {
    a <- cs$address[i]; vi <- verif_idx(a); vid <- gv(vi, "id")
    data.frame(
      station_id = slugify(a), station_name = cs$station_name[i], address = a, state = cs$state[i],
      lat = suppressWarnings(as.numeric(cs$latitude[i])), lon = suppressWarnings(as.numeric(cs$longitude[i])),
      location_id = vid,
      plugshare_url = if (vid != "") paste0("https://www.plugshare.com/location/", vid) else "",
      ps_status = gv(vi, "status"), operational = gv(vi, "operational"),
      # master_operational: TRUE for stations flagged PlugShare_Operational=Yes in master_Data.csv.
      # This is the "counts as operational" signal (Schmidt, Pilot Greenfield, BIC) used for the
      # KPI count and the green Tracker rows. The MAP color still comes from verifications
      # (so BIC stays red = Under Repair even though it counts as operational).
      master_operational = cs$data_source[i] == "Other_Operational_ComingSoon",
      network = ifelse(is.na(cs$network[i]) || cs$network[i] == "", gv(vi, "network"), cs$network[i]),
      plugs = gv(vi, "plugs"), chargers = gv(vi, "chargers"), notes = gv(vi, "notes"),
      open_date = if ("open_date" %in% names(cs)) as.character(cs$open_date[i]) else "",
      verified = if (!is.na(vi)) "Yes" else "",
      data_source = cs$data_source[i],
      confidence_level = if (isTRUE(cs_added[i]))
        switch(as.character(cs$coming_soon_status[i] %||% ""),
               "Constructed" = "High", "Construction" = "High",
               "Announced" = "Medium", "Planned" = "Low", "") else "",
      is_custom = isTRUE(cs_added[i]),
      stringsAsFactors = FALSE)
  }))
  # Fold in any user-added (custom) stations so they are first-class members.
  cu <- custom_to_base(read_custom_stations())
  if (!is.null(cu)) {
    cu <- cu[!cu$station_id %in% master_df$station_id, , drop = FALSE]   # de-dupe by id
    if (nrow(cu) > 0) master_df <- rbind(master_df, cu[, names(master_df)])
  }
  master_df
}
sync_custom_from_api()      # legacy Render re-hydrate (no-op once STATUS_API_URL is unset)
sync_custom_from_arcgis()   # durable re-hydrate from the ArcGIS layer (the real source now)
BASE <- build_base()

# ---- SQLite store -----------------------------------------------------------
EDIT_FIELDS <- c("ps_status","operational","network","plugs","chargers","notes","verified")
init_db <- function(base) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  if (!dbExistsTable(con, "tracking")) {
    seed <- base[, c("station_id", EDIT_FIELDS)]
    seed$verified_date <- ifelse(seed$verified == "Yes", "2026-06-05", "")
    seed$updated_at <- ""; seed$last_checked <- ""
    seed$review_flag <- ""; seed$review_at <- ""   # "" = none, "candidate" = needs human review
    dbWriteTable(con, "tracking", seed)
  } else {
    flds <- dbListFields(con, "tracking")
    if (!"last_checked" %in% flds)
      dbExecute(con, "ALTER TABLE tracking ADD COLUMN last_checked TEXT DEFAULT ''")
    if (!"review_flag" %in% flds)
      dbExecute(con, "ALTER TABLE tracking ADD COLUMN review_flag TEXT DEFAULT ''")
    if (!"review_at" %in% flds)
      dbExecute(con, "ALTER TABLE tracking ADD COLUMN review_at TEXT DEFAULT ''")
    have <- dbGetQuery(con, "SELECT station_id FROM tracking")$station_id
    new <- base[!base$station_id %in% have, ]
    if (nrow(new) > 0) {
      add <- new[, c("station_id", EDIT_FIELDS)]
      add$verified_date <- ifelse(add$verified == "Yes", "2026-06-05", "")
      add$updated_at <- ""; add$last_checked <- ""
      add$review_flag <- ""; add$review_at <- ""
      dbAppendTable(con, "tracking", add)
    }
  }
}
init_db(BASE)
sync_operational_from_api()      # legacy Render path (no-op once STATUS_API_URL is unset)
sync_operational_from_arcgis()   # durable re-hydrate of confirmations from the ArcGIS layer
read_tracking <- function() {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con)); dbReadTable(con, "tracking")
}
update_cell <- function(id, field, value) {
  if (!field %in% EDIT_FIELDS) return(invisible())
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  dbExecute(con, sprintf("UPDATE tracking SET %s = ?, updated_at = ? WHERE station_id = ?", field),
            params = list(value, as.character(Sys.time()), id))
}
update_status <- function(id, ps_status, operational) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  dbExecute(con, "UPDATE tracking SET ps_status=?, operational=?, last_checked=?, updated_at=? WHERE station_id=?",
            params = list(ps_status, operational, as.character(Sys.time()),
                          as.character(Sys.time()), id))
}
touch_checked <- function(id) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  dbExecute(con, "UPDATE tracking SET last_checked=? WHERE station_id=?",
            params = list(as.character(Sys.time()), id))
}
# Raise a review flag (a candidate found by the checker) — does NOT change status.
flag_review <- function(id) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  dbExecute(con, "UPDATE tracking SET review_flag='candidate', review_at=?, last_checked=? WHERE station_id=?",
            params = list(as.character(Sys.time()), as.character(Sys.time()), id))
}
# Clear a review flag without changing status (a "Dismiss" / "still coming soon").
clear_review <- function(id) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  dbExecute(con, "UPDATE tracking SET review_flag='', review_at='', updated_at=? WHERE station_id=?",
            params = list(as.character(Sys.time()), id))
}
# A human confirms the station is live: set Operational AND clear the flag.
confirm_operational <- function(id) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  dbExecute(con, "UPDATE tracking SET ps_status='Operational (confirmed)', operational='Yes',
                  review_flag='', review_at='', last_checked=?, updated_at=? WHERE station_id=?",
            params = list(as.character(Sys.time()), as.character(Sys.time()), id))
}
# Undo a confirmation: put the station back to Coming Soon AND re-raise the review
# flag, so it returns to the "needs review" queue exactly as before it was confirmed.
# Used by the "Reset to Coming Soon" button for repeatable testing / demos.
reset_review <- function(id) {
  con <- dbConnect(SQLite(), DB_PATH); on.exit(dbDisconnect(con))
  dbExecute(con, "UPDATE tracking SET ps_status='Coming Soon', operational='',
                  review_flag='candidate', review_at=?, last_checked=?, updated_at=? WHERE station_id=?",
            params = list(as.character(Sys.time()), as.character(Sys.time()),
                          as.character(Sys.time()), id))
}

# ---- Shared Status API integration (the "post" side) ------------------------
# When a station is confirmed operational here, ALSO push it to the shared status
# API so the Scenario Analysis tool can read it on refresh and move the station
# into its Post-March 2026 layer. Set these as env vars (never hard-code):
#   STATUS_API_URL / STATUS_API_TOKEN  (now defined near the top of this file).

# Push one confirmed-operational station to the API. Safe no-op if the URL is not
# configured, and wrapped in tryCatch so an API hiccup never breaks the Tracker.
post_operational <- function(station_id, address, open_date = "") {
  if (!nzchar(STATUS_API_URL)) return(invisible(FALSE))   # not configured -> skip
  tryCatch({
    request(paste0(STATUS_API_URL, "/confirm")) |>        # build the endpoint URL
      req_method("POST") |>                               # we are WRITING
      req_headers(`X-API-Token` = STATUS_API_TOKEN) |>    # prove we're allowed
      req_body_json(list(                                 # the JSON payload
        station_id = station_id, address = address,
        open_date = open_date, confirmed_by = "tracker")) |>
      req_timeout(15) |>
      req_perform()                                       # send it
    TRUE
  }, error = function(e) {
    message("Status API push failed: ", conditionMessage(e)); FALSE
  })
}

# Remove one station from the shared API (the mirror of post_operational). Called
# by "Reset to Coming Soon" so the Scenario tool drops the station on its next
# refresh. Safe no-op if the URL is not configured; never breaks the Tracker.
delete_operational <- function(station_id) {
  if (!nzchar(STATUS_API_URL)) return(invisible(FALSE))   # not configured -> skip
  tryCatch({
    request(paste0(STATUS_API_URL, "/confirm")) |>        # same endpoint as POST
      req_method("DELETE") |>                             # but we are REMOVING
      req_headers(`X-API-Token` = STATUS_API_TOKEN) |>    # prove we're allowed
      req_body_json(list(station_id = station_id)) |>     # which station to drop
      req_timeout(15) |>
      req_perform()
    TRUE
  }, error = function(e) {
    message("Status API delete failed: ", conditionMessage(e)); FALSE
  })
}

# ---- PlugShare status reader ------------------------------------------------
# The authoritative fields (coming_soon / "status":"OPERATIONAL") live behind
# PlugShare's authenticated JSON API (401 without a paid key), so they are NOT in
# the public HTML. We therefore read the public page's og:title and classify
# CONSERVATIVELY into three outcomes:
#   "coming_soon"  - title clearly still says "(Coming Soon)"          -> no change
#   "candidate"    - a SPECIFIC station title with NO "Coming Soon"     -> FLAG for human review
#   "inconclusive" - generic/blank title or fetch failed               -> ignore (this is what
#                    caused the Wawa false-positive: PlugShare sometimes serves the generic
#                    homepage title, which the old code misread as "operational")
# A candidate is NEVER auto-promoted; a person confirms it on PlugShare first.
PS_GENERIC_TITLE <- "(?i)find a place to charge|ev charging station map|^plugshare\\s*$|^plugshare\\s*-\\s*find"

scrape_plugshare_status <- function(id) {
  if (is.na(id) || id == "") return(list(ok = FALSE, outcome = "inconclusive"))
  url <- paste0("https://www.plugshare.com/location/", id)
  res <- tryCatch(
    httr2::req_perform(httr2::req_timeout(
      httr2::req_user_agent(httr2::request(url),
        "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36"), 25)),
    error = function(e) NULL)
  if (is.null(res) || httr2::resp_status(res) != 200)
    return(list(ok = FALSE, outcome = "inconclusive", title = ""))
  html <- httr2::resp_body_string(res)
  m <- regmatches(html, regexpr('property="og:title"[^>]*content="[^"]*"', html))
  title <- if (length(m)) sub('.*content="([^"]*)".*', "\\1", m) else ""
  title <- trimws(title)
  is_generic <- !nzchar(title) || grepl(PS_GENERIC_TITLE, title, perl = TRUE)
  is_cs      <- grepl("coming soon", title, ignore.case = TRUE)
  # A trustworthy "operational" signal = a specific location title
  # (PlugShare uses "Name | City, ST | EV Station") with no "Coming Soon".
  is_specific_open <- !is_generic && !is_cs && grepl("\\| EV Station", title, ignore.case = TRUE)
  outcome <- if (is_cs) "coming_soon"
             else if (is_specific_open) "candidate"
             else "inconclusive"
  list(ok = TRUE, outcome = outcome, title = title)
}

# ---- status display helpers + popup -----------------------------------------
# Treat a logical vector's NAs as FALSE (master_operational can be NA after a join).
isTRUE_vec <- function(x) !is.na(x) & x
status_class <- function(op, ps) ifelse(op == "Yes", "op",
  ifelse(grepl("Repair", ps), "ur", ifelse(grepl("Not found", ps), "nf", "cs")))
status_color <- function(cls) c(op = INDOT$green, cs = INDOT$teal, nf = INDOT$brown,
                                ur = INDOT$red, rv = INDOT$amber, nc = INDOT$newcs)[cls]
status_label <- function(op, ps) ifelse(op == "Yes", "Operational",
  ifelse(ps == "", "Coming Soon", ps))

# ---- Station-type & confidence labels/colors (shared with the Scenario tool) --
TYPE_LABELS <- c("Coming_Soon" = "Coming Soon", "NEVI Awarded Sites" = "NEVI Awarded",
                 "NEVI_Creditable_Stations" = "NEVI Creditable",
                 "Tesla_Supercharger" = "Tesla", "Indiana R2 NEVI Proposals" = "R2 Proposal")
type_label <- function(ds) {
  ds <- as.character(ds); lbl <- unname(TYPE_LABELS[ds])
  ifelse(is.na(lbl), ifelse(nzchar(ds), ds, "Coming Soon"), lbl)
}
# Tracker confidence palette: High = Indiana University crimson (#990000), Medium =
# yellow, Low = gray. Purple is NOT a confidence color — it belongs only to the
# "New Coming-Soon" value box (the added-stations category). Independent of the Scenario tool.
CONF_COLORS <- c("High" = "#990000", "Medium" = "#ffc107", "Low" = "#6c757d")
conf_color <- function(cl) { v <- unname(CONF_COLORS[as.character(cl)]); ifelse(is.na(v), "#6c757d", v) }
# Confidence choices: the option LABEL carries the definition (shown in the dropdown),
# while the stored VALUE stays High/Medium/Low for the rest of the app.
CONF_CHOICES <- c("High: Site is constructed but not yet powered on" = "High",
                  "Medium: Plans exist"                             = "Medium",
                  "Low: Location announced"                         = "Low")

# ---- Indiana boundary ------------------------------------------------------
# Prefer the official INDOT shapefile (Indiana_State_Boundary_2020, UTM 16N) via {sf},
# transformed to WGS84 for leaflet. Fall back to the {maps} outline if sf/the file is absent.
# The shapefile folder ships INSIDE this app folder (committed to GitHub), so look there
# FIRST, then data/, then the project root — this keeps local + deployed behaviour identical.
IN_SHP_NAME <- file.path("Indiana_State_Boundary_2020", "Indiana_State_Boundary_2020.shp")
IN_SHP_PATH <- {
  cands <- c(IN_SHP_NAME, file.path("data", IN_SHP_NAME), file.path("..", IN_SHP_NAME))
  hit <- cands[file.exists(cands)]
  if (length(hit)) hit[1] else NA_character_
}
IN_POLY <- NULL
if (!is.na(IN_SHP_PATH) && requireNamespace("sf", quietly = TRUE)) {
  IN_POLY <- tryCatch({
    g <- sf::st_transform(sf::st_read(IN_SHP_PATH, quiet = TRUE), 4326)
    sf::st_zm(sf::st_make_valid(g))
  }, error = function(e) NULL)
}
# Always keep a lat/lon outline available (used for fallback + neighbor states).
IN_BORDER <- map("state", "indiana", plot = FALSE, fill = FALSE)
BS_BORDER <- map("state", c("illinois","kentucky","ohio","michigan"), plot = FALSE, fill = FALSE)
# Indiana bounding box for "zoom to whole state" (from the shapefile if we have it).
IN_BBOX <- if (!is.null(IN_POLY)) {
  as.list(sf::st_bbox(IN_POLY))
} else {
  list(xmin = min(IN_BORDER$x, na.rm = TRUE), xmax = max(IN_BORDER$x, na.rm = TRUE),
       ymin = min(IN_BORDER$y, na.rm = TRUE), ymax = max(IN_BORDER$y, na.rm = TRUE))
}

# Add the Indiana boundary to a leaflet map: filled polygon if we have the shapefile,
# otherwise a polyline from {maps}. `fill` controls the subtle navy tint.
add_indiana <- function(lf, fill = TRUE) {
  if (!is.null(IN_POLY)) {
    lf %>% leaflet::addPolygons(data = IN_POLY, color = INDOT$navy, weight = 2.5,
      opacity = .95, fill = fill, fillColor = INDOT$navy, fillOpacity = if (fill) 0.05 else 0,
      smoothFactor = 0.5)
  } else {
    lf %>% addPolylines(lng = IN_BORDER$x, lat = IN_BORDER$y, color = INDOT$navy,
      weight = 2.5, opacity = .9)
  }
}

# ---- Inline SVG icon set (enterprise popup cards) ---------------------------
# 16px line icons, currentColor-driven so we can tint per row.
svg_icon <- function(name, col = "#5b6472", sz = 15) {
  paths <- list(
    pin   = '<path d="M8 1.5c-2.5 0-4.5 2-4.5 4.5 0 3.2 4.5 8 4.5 8s4.5-4.8 4.5-8C12.5 3.5 10.5 1.5 8 1.5z"/><circle cx="8" cy="6" r="1.8" fill="#fff"/>',
    plug  = '<path d="M5 1.5v3M11 1.5v3M3.5 4.5h9v2.5a4.5 4.5 0 0 1-9 0V4.5zM8 11.5v3"/>',
    network = '<circle cx="8" cy="3.2" r="1.7"/><circle cx="3.4" cy="12" r="1.7"/><circle cx="12.6" cy="12" r="1.7"/><path d="M8 4.9 4.2 10.6M8 4.9l3.8 5.7M5 12h6"/>',
    id    = '<rect x="2" y="3.5" width="12" height="9" rx="1.5"/><path d="M4.5 6.5h3M4.5 9h5"/>',
    check = '<circle cx="8" cy="8" r="6.3"/><path d="M5.3 8.2l1.9 1.9 3.5-3.8" stroke="#fff"/>',
    note  = '<path d="M3.5 2.5h9v11l-2-1.4-2 1.4-2-1.4-2 1.4v-11z"/><path d="M5.5 5.5h5M5.5 8h5"/>',
    ext   = '<path d="M6 3.5H3.5v9h9V10M9.5 3.5H13v3.5M13 3.5 7.5 9"/>'
  )
  sprintf('<svg viewBox="0 0 16 16" width="%d" height="%d" fill="none" stroke="%s" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" style="vertical-align:-2px;flex:none">%s</svg>',
          sz, sz, col, paths[[name]])
}

# SVG as an htmltools tag (for use in UI, e.g. the Review tab), not a popup string.
svg_to_tag <- function(name, col = "#5b6472", sz = 16) HTML(svg_icon(name, col, sz))

make_popup <- function(r) {
  esc  <- function(v) htmlEscape(ifelse(is.na(v), "", as.character(v)))
  has  <- function(v) !is.na(v) && nzchar(as.character(v))
  navy <- INDOT$navy
  row  <- function(icon, k, v) if (has(v)) sprintf(
    "<div style='display:flex;align-items:flex-start;gap:8px;padding:5px 0;border-top:1px solid #eef1f6'>
       %s<div style='flex:1'><div style='font-size:10px;text-transform:uppercase;letter-spacing:.4px;color:#9aa3b2;font-weight:700'>%s</div>
       <div style='font-size:12.5px;color:#1d2633;font-weight:600'>%s</div></div></div>",
    svg_icon(icon, navy), k, esc(v)) else ""
  plugchips <- if (has(r$plugs))
    paste0("<div style='margin:8px 0 2px'>",
      paste(vapply(trimws(strsplit(as.character(r$plugs), ",")[[1]]), function(p)
        sprintf("<span style='display:inline-block;background:#eef2f8;color:#33415c;border-radius:6px;padding:2px 9px;font-size:11px;font-weight:700;margin:2px 4px 2px 0'>%s</span>", esc(p)),
        character(1)), collapse=""), "</div>") else ""
  cta <- if (has(r$plugshare_url))
    sprintf("<a href='%s' target='_blank' rel='noopener' style='display:flex;align-items:center;justify-content:center;gap:7px;margin-top:11px;background:%s;color:#fff;text-decoration:none;font-weight:700;padding:9px 12px;border-radius:9px;font-size:12.5px'>%s Open full PlugShare listing</a>",
            r$plugshare_url, navy, svg_icon("ext", "#ffffff"))
    else "<div style='margin-top:9px;color:#9aa3b2;font-size:11.5px;font-style:italic'>Not listed on PlugShare</div>"
  notes <- if (has(r$notes))
    sprintf("<div style='display:flex;gap:8px;margin-top:8px;background:#f7f9fc;border-radius:8px;padding:8px 10px'>%s<div style='font-size:11.5px;color:#566' >%s</div></div>",
            svg_icon("note", "#9aa3b2"), esc(r$notes)) else ""
  # Confidence pill for added stations (shown next to the status badge when present).
  conf_badge <- if (has(r$confidence_level))
    sprintf("<span style='display:inline-flex;align-items:center;gap:4px;background:%s;color:%s;padding:3px 10px;border-radius:999px;font-size:11px;font-weight:800;letter-spacing:.3px;margin-left:6px'>%s CONFIDENCE</span>",
            conf_color(r$confidence_level),
            if (identical(as.character(r$confidence_level), "Medium")) "#3a3000" else "#ffffff",
            esc(toupper(r$confidence_level))) else ""
  sprintf("<div style='font-family:Inter,Segoe UI,Arial;min-width:262px;max-width:312px'>
      <div style='display:flex;align-items:flex-start;gap:9px'>
        %s
        <div style='flex:1'>
          <div style='font-weight:800;color:%s;font-size:14.5px;line-height:1.2'>%s</div>
          <div style='color:#6b7280;font-size:11.5px;margin-top:2px'>%s</div>
        </div>
      </div>
      <div style='margin-top:9px'>
        <span style='display:inline-flex;align-items:center;gap:5px;background:%s;color:#fff;padding:3px 11px;border-radius:999px;font-size:11px;font-weight:800;letter-spacing:.3px'>%s%s</span>%s
      </div>
      %s
      <div style='margin-top:6px'>%s%s%s%s%s</div>
      %s%s
    </div>",
    svg_icon("pin", r$color, 22), navy, esc(r$station_name), esc(r$address),
    r$color, svg_icon("check", "#ffffff", 12), esc(toupper(r$disp)), conf_badge,
    plugchips,
    row("network", "Network", r$network), row("plug", "Ports", r$chargers),
    row("id", "PlugShare ID", r$location_id),
    row("check", "Open date", if (!is.null(r$open_date)) r$open_date else ""),
    row("check", "Verified", r$verified_date),
    notes, cta)
}

# =============================================================================
# UI
# =============================================================================
theme_app <- bs_theme(version = 5, bootswatch = "flatly",
  primary = INDOT$navy, secondary = INDOT$gold, success = INDOT$green,
  info = INDOT$teal, danger = INDOT$red,
  base_font = font_google("Inter"), heading_font = font_google("Inter"), font_scale = 0.95)

kpi_row <- function() layout_columns(col_widths = NULL, fill = FALSE,
  value_box("Tracked", textOutput("kpi_total", inline = TRUE),
            showcase = bs_icon("ev-station-fill"), theme = value_box_theme(bg = INDOT$navy, fg = "white")),
  value_box("Operational", textOutput("kpi_op", inline = TRUE),
            showcase = bs_icon("check-circle-fill"), theme = value_box_theme(bg = INDOT$green, fg = "white")),
  value_box("Coming Soon", textOutput("kpi_cs", inline = TRUE),
            showcase = bs_icon("clock-fill"), theme = value_box_theme(bg = INDOT$teal, fg = "white")),
  value_box("New Coming-Soon", textOutput("kpi_nc", inline = TRUE),
            showcase = bs_icon("plus-circle-fill"), theme = value_box_theme(bg = INDOT$newcs, fg = "white")),
  value_box("Needs Review", textOutput("kpi_review", inline = TRUE),
            showcase = bs_icon("exclamation-triangle-fill"), theme = value_box_theme(bg = INDOT$amber, fg = "white")),
  value_box("Under Repair", textOutput("kpi_ur", inline = TRUE),
            showcase = bs_icon("tools"), theme = value_box_theme(bg = INDOT$red, fg = "white")),
  value_box("Not on PlugShare", textOutput("kpi_nf", inline = TRUE),
            showcase = bs_icon("question-circle-fill"), theme = value_box_theme(bg = INDOT$brown, fg = "white")))

app_sidebar <- sidebar(width = 300, title = "Filters & actions", open = "open",
  div(class = "filter-section",
    tags$label("Status", class = "filter-label"),
    checkboxGroupInput("flt_status", NULL,
      choices = c("Operational","Coming Soon","Under Repair","Not found"),
      selected = c("Operational","Coming Soon","Under Repair","Not found"))),
  div(class = "filter-section",
    tags$label("State", class = "filter-label"),
    checkboxGroupInput("flt_state", NULL,
      choices = TRACKER_STATES, selected = TRACKER_STATES)),
  tags$hr(),
  tags$label("Live PlugShare check", class = "filter-label"),
  actionButton("check_all", "Check all stations now", icon = icon("satellite-dish"),
               class = "btn btn-gold btn-sm w-100"),
  tags$p(class = "text-muted small mt-2",
    "Scrapes each station's PlugShare page. Any station that no longer says “Coming Soon” ",
    "is ", tags$b("flagged for review"), " (see the Review tab) — nothing is changed automatically."),
  actionButton("refresh", "Reload saved data", icon = icon("rotate"),
               class = "btn btn-outline-primary btn-sm w-100 mt-1"),
  tags$p(class = "text-muted small mt-2", textOutput("last_check_txt")))

main_ui <- page_navbar(
  title = tags$span(bs_icon("ev-station-fill", class = "me-2", style = "color:#FFC72C;"),
                    "Coming Soon Tracker"),
  window_title = "Coming Soon Tracker — Indiana NEVI",  # plain-text browser tab title (not the SVG)
  theme = theme_app, fillable = TRUE,
  navbar_options = navbar_options(bg = INDOT$navy, theme = "dark"),
  header = tags$head(tags$link(rel = "stylesheet", href = "styles.css")),
  sidebar = app_sidebar,

  nav_panel(tagList(bs_icon("geo-alt-fill"), " Map"),
    kpi_row(),
    card(full_screen = TRUE,
      card_header("Indiana Coming Soon Stations — click a marker for PlugShare detail"),
      withSpinner(leafletOutput("map", height = "calc(100vh - 330px)"), color = INDOT$navy, type = 8))),

  nav_panel(tagList(bs_icon("table"), " Tracker"),
    card(full_screen = TRUE,
      card_header(tags$span("Editable station log — saved to SQLite, shared across users"),
        tags$span(class = "ms-auto", downloadButton("dl_csv", "Export CSV", class = "btn btn-sm btn-outline-primary"))),
      div(class = "p-2",
        helpText("Double-click PlugShare status / Operational / Network / Ports / Notes to edit."),
        withSpinner(DTOutput("tbl"), color = INDOT$navy, type = 8)))),

  nav_panel(tagList(bs_icon("exclamation-triangle-fill"), " Review"),
    layout_columns(col_widths = c(7, 5),
      card(full_screen = TRUE,
        card_header(
          tags$span(tags$b("Review queue"), " — verify, then confirm"),
          tags$span(class = "ms-auto",
            actionButton("check_all2", "Run live check", icon = icon("satellite-dish"),
                         class = "btn btn-sm btn-gold"))),
        card_body(
          div(class = "review-intro",
            svg_to_tag("note", INDOT$navy, 16),
            tags$span("A station lands here when PlugShare stops listing it as “Coming Soon”. ",
              "Nothing is promoted automatically — verify it is genuinely live, then click ",
              tags$b("Confirm operational"), ". Confirmed stations flow to the ",
              tags$b("Scenario Analysis"), " tool, and should be promoted to ",
              tags$code("master_Data.csv"), ".")),
          uiOutput("review_ui"))),
      card(full_screen = TRUE,
        card_header(tagList(bs_icon("geo-alt-fill"), " Where the flagged stations are")),
        card_body(class = "p-0",
          withSpinner(leafletOutput("review_map", height = "calc(100vh - 250px)"),
                      color = INDOT$navy, type = 8))))),

  nav_panel(tagList(bs_icon("ev-front-fill"), " PlugShare"),
    layout_columns(col_widths = c(4, 8),
      div(class = "ps-side",
        tags$div(class = "filter-label mb-2", "Station detail"),
        uiOutput("ps_panel")),
      card(full_screen = TRUE,
        card_header("Click a station on the map for its PlugShare detail"),
        card_body(padding = 0,
          withSpinner(leafletOutput("ps_map", height = "calc(100vh - 180px)"),
                      color = INDOT$navy, type = 8))))),

  nav_panel(tagList(bs_icon("plus-circle-fill"), " Add Station"),
    layout_columns(col_widths = c(7, 5),
      card(full_screen = TRUE,
        card_header(tags$span(tags$b("Add a Station")),
          tags$span(class = "ms-auto muted", "Saved to the tracker database")),
        card_body(fillable = FALSE, class = "addform",
          div(class = "addform-intro",
            svg_to_tag("note", INDOT$navy, 16),
            tags$span("Enter the details from the station's PlugShare page. Fields marked ",
              tags$span(class = "req", "*"), " are required. Once saved, the station appears on ",
              "the map and is watched by the live check — when PlugShare shows it operational, ",
              "it is flagged for review automatically.")),
          tags$div(class = "form-section-label", "Identity"),
          layout_columns(col_widths = c(6, 6),
            textInput("ns_name", HTML('Station name <span class="req">*</span>'),
                      placeholder = "e.g. Pilot Travel Center"),
            textInput("ns_address", HTML('Street address <span class="req">*</span>'),
                      placeholder = "e.g. 123 Main St, Kokomo, IN 46901")),
          layout_columns(col_widths = c(4, 4, 4),
            selectInput("ns_state", HTML('State <span class="req">*</span>'),
                        choices = TRACKER_STATES),
            numericInput("ns_lat", HTML('Latitude <span class="req">*</span>'),
                         value = NA, min = -90, max = 90, step = 0.000001),
            numericInput("ns_lon", HTML('Longitude <span class="req">*</span>'),
                         value = NA, min = -180, max = 180, step = 0.000001)),
          layout_columns(col_widths = c(6, 6),
            selectInput("ns_type", HTML('Station type <span class="req">*</span>'),
                        choices = c("Coming Soon" = "Coming_Soon",
                                    "NEVI Awarded Site" = "NEVI Awarded Sites",
                                    "NEVI Creditable" = "NEVI_Creditable_Stations",
                                    "Tesla Supercharger" = "Tesla_Supercharger",
                                    "R2 Proposal" = "Indiana R2 NEVI Proposals")),
            conditionalPanel("input.ns_type == 'Coming_Soon'",   # confidence only for Coming Soon
              selectInput("ns_conf", "Confidence level",
                          choices = CONF_CHOICES, selected = "Medium"))),
          tags$div(class = "form-section-label", "PlugShare & charging"),
          layout_columns(col_widths = c(6, 6),
            textInput("ns_psid", "PlugShare location ID", placeholder = "e.g. 1090403"),
            textInput("ns_network", "Network", placeholder = "e.g. GM Energy, EVgo, Tesla")),
          layout_columns(col_widths = c(4, 4, 4),
            textInput("ns_plugs", "Connectors", placeholder = "e.g. CCS, NACS"),
            textInput("ns_chargers", "Ports / chargers", placeholder = "e.g. 4"),
            textInput("ns_open", "Expected open date", placeholder = "e.g. 2026-09")),
          textAreaInput("ns_notes", "Notes", height = "80px",
                        placeholder = "Anything useful for the next reviewer…"),
          uiOutput("ns_msg"),
          div(class = "addform-actions",
            actionButton("ns_save", tagList(bs_icon("save"), " Save to tracker database"),
                         class = "btn btn-gold"),
            actionButton("ns_clear", "Clear form", class = "btn btn-outline-secondary")))),
      card(full_screen = TRUE,
        card_header(tagList(bs_icon("info-circle"), " Where to find these")),
        card_body(fillable = FALSE, class = "addhelp-body",
          tags$div(class = "addhelp",
            tags$p(tags$b("PlugShare location ID"), " — open the station on ",
              tags$a(href = "https://www.plugshare.com", target = "_blank", rel = "noopener",
                     "plugshare.com"), "; the number at the end of the URL ",
              tags$code(".../location/1090403"), " is the ID. Adding it lets the live check ",
              "watch the station automatically."),
            tags$p(tags$b("Latitude / longitude"), " — right-click the spot in Google Maps and ",
              "click the coordinates to copy them (e.g. ", tags$code("41.343, -86.310"), ")."),
            tags$p(tags$b("Network · connectors · ports"), " — read these off the PlugShare ",
              "listing (the network badge, the plug types, and the number of stalls).")),
          tags$hr(),
          tags$div(class = "form-section-label", "Recently added"),
          uiOutput("ns_recent"),
          tags$hr(),
          tags$div(class = "form-section-label",
            "Activity log",
            actionLink("log_refresh", tagList(bs_icon("arrow-clockwise"), " Refresh"),
                       style = "float:right; font-size:12px; font-weight:400")),
          tags$div(class = "muted", style = "font-size:12px; margin-bottom:6px",
            "Every add, edit, delete and confirmation, recorded in ArcGIS."),
          uiOutput("ns_activity"))))),

  nav_panel(tagList(bs_icon("award-fill"), " R1 Awards"),
    card(full_screen = TRUE,
      card_header(
        tags$span(tags$b("Indiana R1 NEVI Awards"), class = "me-auto"),
        tags$div(class = "ms-auto", style = "display:flex; gap:6px",
          actionButton("aw_add_open", tagList(bs_icon("plus-circle"), " Add award"),
                       class = "btn btn-sm btn-gold"),
          actionButton("aw_delete", tagList(bs_icon("trash3"), " Delete selected"),
                       class = "btn btn-sm btn-outline-danger"),
          actionButton("aw_reload", tagList(bs_icon("arrow-clockwise"), " Reload"),
                       class = "btn btn-sm btn-outline-secondary"))),
      card_body(
        tags$div(class = "muted", style = "margin-bottom:8px",
          "Edit any cell directly — changes save to the ArcGIS Awards layer immediately. ",
          "Select a row and click ", tags$b("Delete selected"), " to remove it, or ",
          tags$b("Add award"), " to create a new record. The ObjectId column is read-only."),
        withSpinner(DTOutput("awards_tbl"), color = INDOT$navy, type = 8)))),

  nav_spacer(),
  nav_item(
    actionButton("logout_btn", tagList(bs_icon("box-arrow-right"), " Logout"),
                 class = "btn btn-sm logout-btn")),
  nav_panel(tagList(bs_icon("info-circle"), " About"),
    card(class = "about-card", card_body(class = "about-body",
      div(class = "about-hero",
        div(class = "about-hero-eyebrow", "INDIANA NEVI PROGRAM"),
        div(class = "about-hero-title", "Station Tracker & Data Hub"),
        div(class = "about-hero-sub",
          "Track charging stations against PlugShare, add new ones of any type, and feed them ",
          "straight into the Scenario Analysis tool - keeping the corridor gap analysis current, ",
          "with no manual data wrangling.")),
      div(class = "about-sec",
        div(class = "about-h", bs_icon("grid-1x2-fill"), tags$span("Getting around")),
        div(class = "about-grid",
          div(class = "about-card2", bs_icon("geo-alt-fill"),
              tags$div(tags$b("Map"), tags$p("Every tracked station, colored by status."))),
          div(class = "about-card2", bs_icon("table"),
              tags$div(tags$b("Tracker"), tags$p("Editable log - double-click a cell to edit."))),
          div(class = "about-card2", bs_icon("exclamation-triangle-fill"),
              tags$div(tags$b("Review"), tags$p("Verify flagged stations, then confirm them operational."))),
          div(class = "about-card2", bs_icon("ev-front-fill"),
              tags$div(tags$b("PlugShare"), tags$p("Per-station detail plus a link to the live listing."))),
          div(class = "about-card2", bs_icon("plus-circle-fill"),
              tags$div(tags$b("Add Station"), tags$p("Add a new station of any type."))),
          div(class = "about-card2", bs_icon("award-fill"),
              tags$div(tags$b("R1 Awards"), tags$p("Edit, add, or delete Indiana R1 NEVI award records."))))),
      div(class = "about-sec",
        div(class = "about-h", bs_icon("diagram-3-fill"),
            tags$span("How a station reaches the Scenario Analysis tool")),
        tags$p(class = "about-lead", "Two paths, decided by the ", tags$b("Station type"), " you pick:"),
        div(class = "about-tier tier-a",
          div(class = "about-tier-tag", "Coming Soon"),
          div(class = "about-tier-body",
            tags$b("Needs approval."),
            " It shows as Coming Soon, then a person ", tags$b("verifies and clicks Confirm operational"),
            " on the Review tab. Only then does it enter the analysis as a ",
            tags$b("Post-March 2026"), " (NEVI-creditable) station. Fully reversible - ",
            tags$b("Reset"), " sends it back.")),
        div(class = "about-tier tier-b",
          div(class = "about-tier-tag", "NEVI Awarded, Creditable, Tesla, Proposal"),
          div(class = "about-tier-body",
            tags$b("No approval needed."),
            " It flows ", tags$b("directly"), " into its matching layer and the gap analysis the ",
            "moment you save. Manage it anytime with ", tags$b("Edit / Delete"), " in Recently Added."))),
      div(class = "about-sec",
        div(class = "about-h", bs_icon("pencil-square"), tags$span("Adding a station")),
        tags$ol(class = "about-steps",
          tags$li("Open ", tags$b("Add Station"), " and complete the required fields: name, address, ",
                  "state, latitude, longitude."),
          tags$li("Choose a ", tags$b("Station type"), ". For Coming Soon, also set a ",
                  tags$b("Confidence level"), " - hover the info icon for what each level means."),
          tags$li("Optionally add the ", tags$b("PlugShare location ID"), " so the live check can watch it."),
          tags$li("Click ", tags$b("Save"), ". It is stored durably and shared with everyone; ",
                  "non-Coming-Soon types go straight to the Scenario tool."))),
      div(class = "about-sec",
        div(class = "about-h", bs_icon("bar-chart-steps"), tags$span("Confidence levels (Coming Soon)")),
        div(class = "about-conf",
          div(class = "about-conf-row",
              tags$span(class = "conf-dot", style = "background:#990000"),
              tags$b("High"), tags$span("Site is constructed but not yet powered on.")),
          div(class = "about-conf-row",
              tags$span(class = "conf-dot", style = "background:#ffc107"),
              tags$b("Medium"), tags$span("Plans exist.")),
          div(class = "about-conf-row",
              tags$span(class = "conf-dot", style = "background:#6c757d"),
              tags$b("Low"), tags$span("Location announced.")))),
      div(class = "about-sec",
        div(class = "about-h", bs_icon("palette-fill"), tags$span("Map colors")),
        tags$p(class = "about-lead",
          tags$b("Status:"), " Operational (green), Coming Soon (teal), Needs Review (amber), ",
          "Under Repair (red), Not on PlugShare (brown). ", tags$b("Added stations"),
          " carry a white ring and are colored by confidence - High (crimson), Medium (yellow), Low (gray).")),
      div(class = "about-sec",
        div(class = "about-h", bs_icon("award-fill"), tags$span("Editing R1 award records")),
        tags$ul(class = "about-list",
          tags$li(tags$b("Edit any field:"), " on the ", tags$b("R1 Awards"), " tab, ",
                  tags$b("double-click a cell"), ", type the new value, and press Enter - it saves to ",
                  "the ArcGIS Awards layer immediately."),
          tags$li(tags$b("Add an award:"), " click ", tags$b("Add award"), ", fill in the fields ",
                  "(Longitude & Latitude are required), and save - a new point is created on the layer."),
          tags$li(tags$b("Delete an award:"), " select its row and click ", tags$b("Delete selected"), "."),
          tags$li("You can also add a NEVI Awarded site from ", tags$b("Add Station"),
                  " - it is routed to the Awards layer automatically."))),
      div(class = "about-sec",
        div(class = "about-h", bs_icon("hdd-network-fill"), tags$span("ArcGIS integration & how it's shared")),
        tags$ul(class = "about-list",
          tags$li(tags$b("Single source of truth:"), " stations and awards live in two ",
                  tags$b("ArcGIS Online hosted feature layers"), " (Indiana NEVI Stations & Indiana R1 Awards). ",
                  "The Tracker reads from them and writes every change straight back."),
          tags$li(tags$b("Live link to Scenario:"), " confirming a station operational sets ",
                  tags$code("PlugShare_Operational = Yes"), " on the layer; the Scenario Analysis tool reads ",
                  "the same layer and shows it in the ", tags$b("Post-March 2026"),
                  " layer on its next refresh (its ", tags$b("Refresh Data"), " button). Adds and deletes ",
                  "flow through the same way - no CSV editing, no re-upload."),
          tags$li(tags$b("Editable in ArcGIS Pro / Online, too:"), " because the data is a standard hosted ",
                  "feature layer, you (or GIS staff) can open, symbolize, query, and edit it directly in ",
                  tags$b("ArcGIS Pro"), " or the ", tags$b("Map Viewer"),
                  " - changes made there and here are one and the same dataset."),
          tags$li(tags$b("Live auto-update:"), " ", tags$b("Check all stations now"),
                  " re-reads each Coming Soon station's PlugShare page and flags any that stop ",
                  "saying \"Coming Soon\" for review."))),
      div(class = "about-note", bs_icon("info-circle-fill"),
        tags$span("PlugShare blocks iframe embedding, so the PlugShare tab recreates the listing with ",
                  "an ESRI map plus the data we hold, and deep-links to the live page.")))))
)

# ---- Login gate UI ----------------------------------------------------------
# INDOT-themed login rendered as a FIXED FULL-SCREEN OVERLAY baked into the STATIC UI
# (so it paints on the very first frame — no flash of the app behind it). The server
# only toggles the body class `app-authed`, which CSS uses to hide the overlay. The
# real app underneath is the untouched main_ui, so its bslib layout is never disturbed.
login_overlay <- div(class = "login-wrap", id = "login-overlay",
  div(class = "login-card",
    div(class = "login-logos",
      tags$img(src = "indiana_charging_crossroads_logo.png", class = "login-logo", alt = "Indiana Charging Crossroads"),
      tags$img(src = "indiana_dot_logo.png", class = "login-logo", alt = "Indiana Department of Transportation")),
    div(class = "login-title", "Coming Soon Tracker"),
    div(class = "login-sub", "Indiana NEVI Program"),
    div(class = "login-body",
      tags$label("Username", class = "login-label", `for` = "login_user"),
      textInput("login_user", NULL, placeholder = "Username", width = "100%"),
      tags$label("Password", class = "login-label", `for` = "login_pass"),
      passwordInput("login_pass", NULL, placeholder = "Password", width = "100%"),
      uiOutput("login_err_ui"),
      actionButton("login_btn", "Sign in", class = "btn login-btn w-100"),
      div(class = "login-foot", "INDOT · Indiana Charging Crossroads"))))

# Top-level UI: the REAL app (main_ui, untouched) with the login overlay baked in as
# static markup. CSS hides main content + shows the overlay UNTIL the body gets the
# `app-authed` class (added by the server on successful login, removed on logout).
app_ui <- tagList(
  tags$head(tags$link(rel = "stylesheet", href = "styles.css")),
  main_ui,
  login_overlay,
  tags$script(htmltools::HTML(paste0(
    "document.addEventListener('keydown', function(e){",
    "  if(e.key==='Enter' && !document.body.classList.contains('app-authed')){",
    "    var b=document.getElementById('login_btn'); if(b){ b.click(); } }",
    "});",
    "if (window.Shiny) {",
    "  Shiny.addCustomMessageHandler('authToggle', function(m){",
    "    if (m && m.authed) { document.body.classList.add('app-authed'); }",
    "    else { document.body.classList.remove('app-authed'); ",
    "           var u=document.getElementById('login_user'); if(u){ u.focus(); } }",
    "  });",
    "}")))
)

# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {
  # ---- Login gate ----------------------------------------------------------
  # The overlay is baked into the static UI (no flash). We hide it by toggling the
  # body class `app-authed` (CSS does the showing/hiding). Login adds it; logout removes it.
  authed <- reactiveVal(FALSE)
  login_err <- reactiveVal(NULL)
  auto_checked <- reactiveVal(FALSE)   # ensures the auto live-check runs once per session
  output$login_err_ui <- renderUI({
    if (is.null(login_err())) NULL else div(class = "login-error", login_err())
  })
  observeEvent(input$login_btn, {
    ok <- identical(trimws(input$login_user %||% ""), AUTH_USER) &&
          identical(input$login_pass %||% "", AUTH_PASS)
    if (ok) {
      authed(TRUE); login_err(NULL)
      session$sendCustomMessage("authToggle", list(authed = TRUE))
      # Run the live PlugShare check automatically on first sign-in this session, so
      # "Needs Review" is populated immediately — no need to click "Check all stations".
      if (!isTRUE(auto_checked())) {
        auto_checked(TRUE)
        ids <- merged() %>% filter(location_id != "")
        if (nrow(ids) > 0) {
          res <- run_checks(ids)
          if (length(res$flagged) > 0)
            showNotification(HTML(paste0("<b>", length(res$flagged),
              " station(s) flagged for review.</b><br><span style='font-size:11px'>",
              "Open the <b>Review</b> tab to verify and confirm.</span>")),
              type = "warning", duration = 10)
          else
            showNotification("Live check complete — no stations currently need review.",
              type = "message", duration = 6)
        }
      }
    } else {
      login_err("Incorrect username or password.")
    }
  })
  observeEvent(input$logout_btn, {
    authed(FALSE); login_err(NULL)
    updateTextInput(session, "login_user", value = "")
    updateTextInput(session, "login_pass", value = "")
    session$sendCustomMessage("authToggle", list(authed = FALSE))
  })

  rv <- reactiveValues(track = read_tracking())
  # The station universe (identity rows). Starts as BASE — which already includes any
  # custom stations loaded at startup — and grows when one is added at runtime, so the
  # map/tracker/review update without a page reload.
  stations_rv <- reactiveVal(BASE)

  merged <- reactive({
    m <- stations_rv()[, c("station_id","station_name","address","state","lat","lon",
                  "location_id","plugshare_url","master_operational","open_date","is_custom",
                  "confidence_level","data_source")]
    m <- dplyr::left_join(m, rv$track, by = "station_id")
    if (!"review_flag" %in% names(m)) m$review_flag <- ""
    m$review_flag[is.na(m$review_flag)] <- ""
    m$cls <- status_class(m$operational, m$ps_status)
    m$disp <- status_label(m$operational, m$ps_status)
    # A flagged candidate is still "Coming Soon" underneath, but we surface it as amber
    # "Needs review" everywhere it's shown, so it stands out without changing the status.
    rv_flag <- m$review_flag == "candidate" & m$cls == "cs"
    m$cls[rv_flag] <- "rv"
    m$disp[rv_flag] <- "Needs review"
    # Stations flagged operational in master_Data.csv (Schmidt, Pilot Greenfield, BIC) are shown
    # GREEN/"Operational" everywhere — map marker, KPI count, and Tracker row — for consistency.
    op_flag <- isTRUE_vec(m$master_operational)
    m$cls[op_flag] <- "op"
    m$disp[op_flag] <- "Operational"
    # User-added stations still in plain Coming-Soon state get their own "New Coming-Soon"
    # class (violet) — distinct from master Coming Soon, but they still flip to amber when
    # flagged and green when confirmed (handled above, so this only catches the leftover cs).
    nc_flag <- isTRUE_vec(m$is_custom) & m$cls == "cs"
    m$cls[nc_flag] <- "nc"
    m$disp[nc_flag] <- "New Coming Soon"
    m$color <- vapply(m$cls, status_color, character(1))
    # Added ("custom") stations get a distinct VIOLET RING so they read as user-added,
    # and Coming-Soon customs are FILLED by confidence (match the Scenario palette:
    # High=green, Medium=amber, Low=gray). Master stations keep the neutral dark ring.
    m$border  <- ifelse(isTRUE_vec(m$is_custom), "#FFFFFF", "#333333")
    m$mweight <- ifelse(isTRUE_vec(m$is_custom), 2.5, 1)
    conf_flag <- isTRUE_vec(m$is_custom) & m$cls == "nc" &
                 !is.na(m$confidence_level) & m$confidence_level != ""
    if (any(conf_flag)) m$color[conf_flag] <- conf_color(m$confidence_level[conf_flag])
    m
  })

  filtered <- reactive({
    m <- merged()
    keep <- function(d) {
      if (d == "Operational") "Operational" %in% input$flt_status
      else if (grepl("Repair", d)) "Under Repair" %in% input$flt_status
      else if (grepl("Not found", d)) "Not found" %in% input$flt_status
      else "Coming Soon" %in% input$flt_status   # "Needs review" rides along with Coming Soon
    }
    m[vapply(m$disp, keep, logical(1)) & m$state %in% input$flt_state, ]
  })

  # KPIs (over all tracked, not filtered). cls is authoritative: master_operational stations
  # (Schmidt, Pilot Greenfield, BIC) are already forced to "op" in merged(), so counts, map
  # color, and Tracker rows all agree.
  output$kpi_total <- renderText(nrow(merged()))
  output$kpi_op <- renderText({ m <- merged(); sum(m$cls == "op", na.rm = TRUE) })
  output$kpi_cs <- renderText({ m <- merged(); sum(m$cls == "cs", na.rm = TRUE) })
  output$kpi_nc <- renderText({ m <- merged(); sum(m$cls == "nc", na.rm = TRUE) })
  output$kpi_ur <- renderText({ m <- merged(); sum(m$cls == "ur", na.rm = TRUE) })
  output$kpi_nf <- renderText({ m <- merged(); sum(m$cls == "nf", na.rm = TRUE) })
  output$last_check_txt <- renderText({
    lc <- rv$track$last_checked; lc <- lc[lc != "" & !is.na(lc)]
    if (length(lc) == 0) "No live check yet." else paste("Last live check:", max(lc))
  })

  # ---- Map ----
  output$map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldStreetMap, group = "ESRI Streets") %>%
      addProviderTiles(providers$Esri.WorldTopoMap,  group = "ESRI Topo") %>%
      addProviderTiles(providers$Esri.WorldImagery,  group = "ESRI Imagery") %>%
      addPolylines(lng = BS_BORDER$x, lat = BS_BORDER$y, color = "#9aa5b5", weight = 1,
                   opacity = .6, group = "State borders") %>%
      add_indiana(fill = TRUE) %>%
      addLayersControl(baseGroups = c("ESRI Streets","ESRI Topo","ESRI Imagery"),
                       options = layersControlOptions(collapsed = FALSE)) %>%
      fitBounds(IN_BBOX$xmin, IN_BBOX$ymin, IN_BBOX$xmax, IN_BBOX$ymax)
  })
  observe({
    m <- filtered(); m <- m[!is.na(m$lat) & !is.na(m$lon), ]
    proxy <- leafletProxy("map") %>% clearMarkers() %>% clearControls()
    if (nrow(m) > 0) {
      proxy %>% addCircleMarkers(lng = m$lon, lat = m$lat, radius = 8, color = m$border,
        weight = m$mweight, fillColor = m$color, fillOpacity = .9,
        popup = vapply(seq_len(nrow(m)), function(i) make_popup(m[i, ]), character(1)),
        label = lapply(m$station_name, HTML)) %>%
        addLegend("topright",
          colors = c(INDOT$green, INDOT$teal, INDOT$amber, INDOT$red, INDOT$brown),
          labels = c("Operational","Coming Soon","Needs Review","Under Repair","Not on PlugShare"),
          title = "Status", opacity = .9, className = "info legend status-legend")
      # Added-station confidence key (violet ring = user-added; fill = confidence)
      if (any(isTRUE_vec(m$is_custom) & m$cls == "nc")) {
        proxy %>% addLegend("topright",   # stacks directly under the Status legend
          colors = c(CONF_COLORS[["High"]], CONF_COLORS[["Medium"]], CONF_COLORS[["Low"]]),
          labels = c("High", "Medium", "Low"),
          title = "Added station - confidence", opacity = .9,
          className = "info legend conf-legend")
      }
    }
  })

  # ---- Review tab map: amber pins for the stations flagged for review ----
  # Draw the flagged-station pins INSIDE renderLeaflet (not a separate observe), so they
  # appear when the Review tab becomes visible. A click opens a rich popup with verify info.
  output$review_map <- renderLeaflet({
    rdf <- review_df()
    rdf <- rdf[!is.na(rdf$lat) & !is.na(rdf$lon), , drop = FALSE]
    map <- leaflet() %>%
      addProviderTiles(providers$Esri.WorldStreetMap) %>%
      add_indiana(fill = TRUE)
    if (nrow(rdf) == 0)
      return(map %>% fitBounds(IN_BBOX$xmin, IN_BBOX$ymin, IN_BBOX$xmax, IN_BBOX$ymax))
    popups <- vapply(seq_len(nrow(rdf)), function(i) {
      r <- rdf[i, ]
      link <- if (!is.na(r$plugshare_url) && r$plugshare_url != "")
        sprintf("<br><a href='%s' target='_blank' rel='noopener'>Verify on PlugShare &#8599;</a>", r$plugshare_url) else ""
      paste0(
        "<div style='min-width:190px'>",
        "<div style='font-weight:800;color:#0B2D5B;font-size:13px'>", htmlEscape(r$station_name), "</div>",
        "<div style='color:#5b6472;font-size:12px;margin:2px 0 6px'>", htmlEscape(r$address), "</div>",
        "<div style='font-size:12px'>Network: <b>", ifelse(is.na(r$network)||r$network=="","—",htmlEscape(r$network)), "</b></div>",
        "<div style='font-size:12px'>PlugShare ID: <b>", ifelse(r$location_id=="","—",r$location_id), "</b></div>",
        if (!is.na(r$review_at) && r$review_at != "")
          paste0("<div style='font-size:12px'>Flagged: ", substr(r$review_at,1,16), "</div>") else "",
        "<div style='margin-top:6px;color:#9a6b00;font-weight:700;font-size:12px'>Needs review</div>",
        link, "</div>")
    }, character(1))
    map <- map %>% addCircleMarkers(lng = rdf$lon, lat = rdf$lat, radius = 10,
      color = "#7a5600", weight = 1.5, fillColor = INDOT$amber, fillOpacity = .92,
      label = lapply(rdf$station_name, HTML), popup = popups)
    if (nrow(rdf) == 1)
      map %>% setView(rdf$lon[1], rdf$lat[1], zoom = 9)
    else
      map %>% fitBounds(min(rdf$lon) - .3, min(rdf$lat) - .3, max(rdf$lon) + .3, max(rdf$lat) + .3)
  })

  # ---- Tracker ----
  dt_df <- reactive({
    m <- merged()
    # The displayed "Operational" column reflects the TRUE operational state: a station counts as
    # operational if flagged in master_Data.csv (Schmidt, Pilot Greenfield, BIC) or confirmed in the
    # tracker. This is what drives the green row highlight below (so BIC's row is green too, even
    # though its map marker stays red = Under Repair).
    m$operational <- ifelse(isTRUE_vec(m$master_operational) |
                              (!is.na(m$operational) & m$operational == "Yes"),
                            "Yes", ifelse(is.na(m$operational), "", m$operational))
    df <- m[, c("station_id","station_name","state","disp","ps_status","operational",
                "network","chargers","notes","plugshare_url")]
    df$plugshare <- ifelse(df$plugshare_url != "",
      sprintf("<a href='%s' target='_blank' rel='noopener'>PlugShare &#8599;</a>", df$plugshare_url),
      "<span style='color:#999'>not listed</span>")
    df$plugshare_url <- NULL
    names(df) <- c("station_id","Station","State","Status","PlugShare status","Operational",
                   "Network","Ports","Notes","PlugShare")
    df
  })
  output$tbl <- renderDT({
    df <- dt_df()
    ed <- which(names(df) %in% c("PlugShare status","Operational","Network","Ports","Notes")) - 1
    op_col <- which(names(df) == "Operational") - 1  # 0-based column index for the JS callback
    # Tag OPERATIONAL rows with a CSS class via rowCallback. A class (styled with !important in
    # styles.css) wins permanently over DataTables' hover/stripe styles — so the whole row stays
    # light green at all times, not just on hover. Text stays normal/black like other rows.
    dt <- datatable(df, escape = FALSE, rownames = FALSE, selection = "none",
      editable = list(target = "cell", disable = list(columns = setdiff(seq_len(ncol(df)) - 1, ed))),
      options = list(pageLength = 25, scrollX = TRUE, dom = "ftip",
        columnDefs = list(list(visible = FALSE, targets = 0)),
        rowCallback = DT::JS(sprintf(
          "function(row, data) { if (data[%d] === 'Yes') { $(row).addClass('op-row-green'); } }",
          op_col))),
      class = "row-border hover")
    dt
  }, server = FALSE)
  field_map <- c("PlugShare status"="ps_status","Operational"="operational",
                 "Network"="network","Ports"="chargers","Notes"="notes")
  # Tracking field -> ArcGIS Stations canonical field, so an inline table edit also
  # writes through to the shared layer.
  arc_cell_map <- c(ps_status="status", operational="PlugShare_Operational",
                    network="network", chargers="charger_count", notes="SDL_notes")
  observeEvent(input$tbl_cell_edit, {
    info <- input$tbl_cell_edit; df <- dt_df(); cn <- names(df)[info$col + 1]
    if (cn %in% names(field_map)) {
      sid <- df$station_id[info$row]; tfield <- field_map[[cn]]
      update_cell(sid, tfield, info$value)
      rv$track <- read_tracking()
      arc_addr <- merged()[merged()$station_id == sid, ][1, ]$address   # mirror the edit to ArcGIS
      afield   <- unname(arc_cell_map[tfield])
      if (!is.na(afield) && !is.null(arc_addr) && !is.na(arc_addr) && nzchar(arc_addr))
      {
        ok <- arc_update(ARC_STATIONS_URL, "address", arc_addr, setNames(list(info$value), afield))
        old_val <- tryCatch(as.character(df[[cn]][info$row]), error = function(e) "")
        arc_log("edit", "Stations", df$station_name[info$row], arc_addr,
                afield, old_val, as.character(info$value),
                if (isTRUE(ok)) "inline table edit" else "inline table edit; ARCGIS WRITE FAILED")
        # NEVER fail silently: the edit shows here (local copy) but the Scenario tool reads
        # ArcGIS, so a failed write means the two tools disagree.
        if (arc_ready() && !isTRUE(ok))
          showNotification(HTML(paste0(
            "<b>Edit saved here, but NOT in ArcGIS.</b><br>",
            "<span style='font-size:11px'>The Scenario tool will not see this change. ",
            "Please retry the edit; if it fails again, contact the tool administrator.</span>")),
            type = "error", duration = NULL)
      }
    }
  })
  observeEvent(input$refresh, { rv$track <- read_tracking() })
  output$dl_csv <- downloadHandler(
    filename = function() "coming_soon_tracker_export.csv",
    content = function(file) {
      m <- merged()
      out <- m[, c("station_name","address","state","disp","ps_status","operational",
                   "network","plugs","chargers","open_date","notes","location_id","plugshare_url","last_checked")]
      names(out) <- c("Station","Address","State","Status","PlugShare_Status","Operational",
                      "Network","Plugs","Ports","Open_Date","Notes","PlugShare_ID","PlugShare_URL","Last_Checked")
      write.csv(out, file, row.names = FALSE)
    })

  # ---- Live check (FLAG for review — never auto-flip) ----
  # Returns counts so the caller can craft a message. A "candidate" is a station whose
  # PlugShare title no longer says "Coming Soon" AND is a specific listing (not the
  # generic homepage title). It is FLAGGED, not promoted: a person confirms it.
  run_checks <- function(ids_df) {
    flagged <- character(0); inconclusive <- 0L; n <- nrow(ids_df)
    withProgress(message = "Checking PlugShare…", value = 0, {
      for (i in seq_len(n)) {
        r <- ids_df[i, ]
        incProgress(1 / n, detail = r$station_name)
        res <- scrape_plugshare_status(r$location_id)
        if (!isTRUE(res$ok)) { inconclusive <- inconclusive + 1L; next }
        cur_cs <- status_class(r$operational, r$ps_status) == "cs"
        if (res$outcome == "candidate" && cur_cs) {
          flagged <- c(flagged, r$station_name)
          flag_review(r$station_id)         # raise the amber flag; status stays Coming Soon
        } else if (res$outcome == "coming_soon") {
          touch_checked(r$station_id)        # still coming soon — just record we looked
        } else {
          inconclusive <- inconclusive + 1L  # generic/blank title — DON'T act (avoids false positives)
          touch_checked(r$station_id)
        }
      }
    })
    rv$track <- read_tracking()
    list(flagged = flagged, inconclusive = inconclusive)
  }
  observeEvent(input$check_all, {
    ids <- merged() %>% filter(location_id != "")
    res <- run_checks(ids)
    if (length(res$flagged) == 0)
      showNotification(sprintf("Checked PlugShare — no new candidates.%s",
        if (res$inconclusive > 0) sprintf(" (%d page(s) returned no clear status.)", res$inconclusive) else ""),
        type = "message", duration = 7)
    else
      showNotification(HTML(paste0(
        "<b>", length(res$flagged), " station(s) flagged for review:</b><br>",
        paste(htmlEscape(res$flagged), collapse = "<br>"),
        "<br><span style='font-size:11px'>PlugShare no longer lists these as \"Coming Soon\". ",
        "<b>Verify on PlugShare</b>, then click <b>Confirm operational</b> in the Review tab. ",
        "Nothing was changed automatically.</span>")),
        type = "warning", duration = NULL)
  })
  # "Run live check" button on the Review tab triggers the same scan as the sidebar.
  observeEvent(input$check_all2, {
    ids <- merged() %>% filter(location_id != "")
    res <- run_checks(ids)
    if (length(res$flagged) == 0)
      showNotification("Checked PlugShare — no new candidates.", type = "message", duration = 6)
    else
      showNotification(HTML(paste0("<b>", length(res$flagged),
        " station(s) flagged below for review.</b>")), type = "warning", duration = 8)
  })
  observeEvent(input$check_one, {
    s <- sel_station(); req(!is.null(s), nrow(s) == 1, s$location_id != "")
    res <- run_checks(s)
    showNotification(
      if (length(res$flagged))
        HTML(paste0("<b>", htmlEscape(s$station_name), "</b> may have gone live — ",
                    "flagged for review. Verify on PlugShare, then confirm."))
      else if (res$inconclusive)
        paste0(s$station_name, ": PlugShare returned no clear status (try again later).")
      else paste0(s$station_name, ": still Coming Soon."),
      type = if (length(res$flagged)) "warning" else "message", duration = 8)
  })

  # ---- Review queue: confirm / dismiss flagged candidates ----
  review_df <- reactive({
    m <- merged()
    m[!is.na(m$review_flag) & m$review_flag == "candidate", , drop = FALSE]
  })
  # Stations confirmed via THIS tracker (ps_status set by confirm_operational). These
  # get an "undo" control so a test confirmation can be rolled back cleanly. Stations
  # operational from master_Data.csv have a different ps_status and never appear here.
  confirmed_df <- reactive({
    m <- merged()
    m[!is.na(m$ps_status) & m$ps_status == "Operational (confirmed)", , drop = FALSE]
  })
  output$kpi_review <- renderText({ nrow(review_df()) })
  output$review_ui <- renderUI({
    rdf <- review_df()
    cdf <- confirmed_df()
    # --- Part A: stations awaiting review (the candidate queue) ---
    review_part <- if (nrow(rdf) == 0)
      div(class = "review-empty",
        svg_to_tag("check", INDOT$green, 26),
        tags$div(tags$b("No stations awaiting review."),
                 tags$div(class = "muted", "Run “Check all stations now” to scan PlugShare. ",
                          "Any station that stops showing “Coming Soon” appears here for you to verify.")))
    else
    tagList(lapply(seq_len(nrow(rdf)), function(i) {
      r <- rdf[i, ]
      div(class = "review-card",
        div(class = "rc-head",
          span(class = "rc-badge", "NEEDS REVIEW"),
          div(class = "rc-headtext",
              tags$div(class = "rc-name", r$station_name),
              tags$div(class = "rc-addr", r$address))),
        div(class = "rc-body",
          tags$div(class = "rc-meta",
            tags$span(class = "rc-chip", sprintf("Network: %s", ifelse(is.na(r$network) || r$network=="", "—", r$network))),
            tags$span(class = "rc-chip", sprintf("State: %s", ifelse(is.na(r$state) || r$state=="", "—", r$state))),
            tags$span(class = "rc-chip", sprintf("PlugShare ID: %s", ifelse(r$location_id=="", "—", r$location_id))),
            if (!is.na(r$open_date) && r$open_date != "")
              tags$span(class = "rc-chip", sprintf("Open date: %s", r$open_date)),
            if (!is.na(r$review_at) && r$review_at != "")
              tags$span(class = "rc-chip", sprintf("Flagged: %s", substr(r$review_at,1,16)))),
          tags$div(class = "rc-steps",
            tags$div(class = "rc-step",
              tags$span(class = "rc-stepnum", "1"),
              tags$div(tags$b("Verify on PlugShare."),
                " Open the listing and confirm it is genuinely live — chargers present and recent check-ins.")),
            tags$div(class = "rc-step",
              tags$span(class = "rc-stepnum", "2"),
              tags$div(tags$b("Confirm."),
                " This marks it Operational and pushes it to the Scenario Analysis tool’s Post-March 2026 layer.")))),
        div(class = "rc-actions",
          if (r$plugshare_url != "")
            tags$a(class = "btn btn-sm btn-outline-primary", href = r$plugshare_url,
                   target = "_blank", rel = "noopener", HTML("&#9312; Verify on PlugShare &#8599;")),
          actionButton(paste0("confirm_", r$station_id), HTML("&#9313; Confirm operational"),
                       class = "btn btn-sm btn-success"),
          actionButton(paste0("dismiss_", r$station_id), "Still coming soon",
                       class = "btn btn-sm btn-outline-secondary"),
          actionButton(paste0("del_", r$station_id), "Delete",
                       class = "btn btn-sm btn-outline-danger")))
    }))
    # --- Part B: confirmed this session — one-click undo (test/demo reset) ---
    undo_part <- if (nrow(cdf) > 0)
      tagList(
        tags$hr(style = "margin:18px 0"),
        tags$div(class = "rc-headtext", style = "margin-bottom:10px",
          tags$div(class = "rc-name", "Confirmed operational"),
          tags$div(class = "muted",
            "Reset a station to send it back to “needs review” and remove it from the ",
            "Scenario tool (it also clears the station from the status API). ",
            "Use this to undo a test confirmation before a demo.")),
        lapply(seq_len(nrow(cdf)), function(i) {
          r <- cdf[i, ]
          div(class = "review-card",
            div(class = "rc-head",
              span(class = "rc-badge", style = "background:#e8f5e9;color:#1b5e20", "OPERATIONAL"),
              div(class = "rc-headtext",
                  tags$div(class = "rc-name", r$station_name),
                  tags$div(class = "rc-addr", r$address))),
            div(class = "rc-actions",
              actionButton(paste0("reset_", r$station_id),
                           HTML("&#8634; Reset to Coming Soon"),
                           class = "btn btn-sm btn-outline-warning"),
              actionButton(paste0("del_", r$station_id), "Delete",
                           class = "btn btn-sm btn-outline-danger")))
        }))
    else NULL
    tagList(review_part, undo_part)
  })
  # Confirm / dismiss / reset handlers, wired ONCE per station id (guarded by a registry
  # so they never stack — and so a station ADDED at runtime can be wired on the fly).
  wired_env <- new.env()
  wire_station <- function(id) {
    if (!is.null(wired_env[[id]])) return(invisible())
    wired_env[[id]] <- TRUE
    # Confirm opens a short dialog to fill in / confirm the station's live details
    # (network + ports) so that info lands in the ArcGIS layer and shows in the
    # Scenario tool's popup — addressing "missing info when promoted to operational".
    observeEvent(input[[paste0("confirm_", id)]], {
      row <- merged()[merged()$station_id == id, ][1, ]
      showModal(modalDialog(
        title = tagList(HTML("&#9313; "), "Confirm operational"),
        div(class = "addform",
          tags$p(tags$b(row$station_name), tags$br(),
                 tags$span(class = "muted", row$address)),
          layout_columns(col_widths = c(6, 6),
            textInput(paste0("cop_net_", id), "Network", value = row$network %||% ""),
            textInput(paste0("cop_ports_", id), "Ports / chargers", value = row$chargers %||% "")),
          textInput(paste0("cop_open_", id), "Open date (optional)", value = row$open_date %||% ""),
          tags$div(class = "muted", style = "font-size:12px",
            "These fill in the station details shown in the Scenario tool's map popup. ",
            "Confirming marks it Operational and moves it to the Post-March 2026 layer.")),
        footer = tagList(modalButton("Cancel"),
          actionButton(paste0("confirmok_", id), HTML("&#9313; Confirm operational"),
                       class = "btn btn-success")),
        easyClose = TRUE))
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0("confirmok_", id)]], {
      row   <- merged()[merged()$station_id == id, ][1, ]
      nm    <- row$station_name
      net   <- trimws(as.character(input[[paste0("cop_net_", id)]]   %||% ""))
      ports <- trimws(as.character(input[[paste0("cop_ports_", id)]] %||% ""))
      opend <- trimws(as.character(input[[paste0("cop_open_", id)]]  %||% ""))
      confirm_operational(id)                              # local: mark operational
      if (nzchar(net))   update_cell(id, "network",  net)  # persist entered details locally
      if (nzchar(ports)) update_cell(id, "chargers", ports)
      rv$track <- read_tracking()
      post_operational(id, row$address, opend)             # Render (legacy)
      af <- list(PlugShare_Operational = "Yes", status = "Operational")  # ArcGIS write
      if (nzchar(net))   af$network       <- net
      if (nzchar(ports)) af$charger_count <- ports
      arc_update(ARC_STATIONS_URL, "address", row$address, af)
      arc_log("confirm", "Stations", nm, row$address, "PlugShare_Operational", "", "Yes",
              paste0("confirmed operational",
                     if (nzchar(net))   paste0("; network: ", net) else "",
                     if (nzchar(ports)) paste0("; ports: ", ports) else ""))
      removeModal()
      showNotification(HTML(paste0("<b>", htmlEscape(nm), "</b> confirmed Operational.<br>",
        "<span style='font-size:11px'>Details saved to the ArcGIS layer — the Scenario tool ",
        "shows it in the Post-March 2026 layer on its next refresh.</span>")),
        type = "message", duration = 8)
    }, ignoreInit = TRUE)
    # Delete a station entirely (from the ArcGIS layer + local overlay). Works for ANY
    # station in the queue, not just user-added ones. Opens a confirm dialog first.
    observeEvent(input[[paste0("del_", id)]], {
      row <- merged()[merged()$station_id == id, ][1, ]
      showModal(modalDialog(title = "Delete station?",
        tags$p(HTML(paste0("Permanently remove <b>", htmlEscape(row$station_name),
          "</b> from the ArcGIS layer and the tracker? This cannot be undone."))),
        footer = tagList(modalButton("Cancel"),
          actionButton(paste0("delok_", id), "Delete", class = "btn btn-danger")),
        easyClose = TRUE))
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0("delok_", id)]], {
      row  <- merged()[merged()$station_id == id, ][1, ]
      addr <- row$address
      del_ok <- arc_delete(ARC_STATIONS_URL, "address", addr)   # remove from the ArcGIS layer
      arc_log("delete", "Stations", row$station_name, addr, details =
              if (isTRUE(del_ok)) "deleted from layer + tracker" else "ARCGIS DELETE FAILED (local only)")
      delete_custom_station(id); delete_operational(id); api_delete_station(id)  # local + legacy
      su <- stations_rv(); stations_rv(su[su$station_id != id, , drop = FALSE])
      rv$track <- read_tracking(); removeModal()
      showNotification(HTML(paste0("<b>", htmlEscape(row$station_name),
        "</b> deleted from the ArcGIS layer and tracker.")), type = "message", duration = 6)
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0("dismiss_", id)]], {
      # "Still coming soon" = NOT operational, so also clear it from the API (safe
      # no-op if it was never there) — keeps the Scenario tool in sync either way.
      clear_review(id); delete_operational(id); rv$track <- read_tracking()
    }, ignoreInit = TRUE)
    # Reset a confirmed station: undo locally AND remove it from the shared API.
    observeEvent(input[[paste0("reset_", id)]], {
      row <- merged()[merged()$station_id == id, ][1, ]
      nm  <- row$station_name
      reset_review(id); rv$track <- read_tracking()  # local: back to "needs review"
      delete_operational(id)                         # API: drop it (Scenario clears on refresh)
      arc_update(ARC_STATIONS_URL, "address", row$address,   # ArcGIS: clear the operational flag
                 list(PlugShare_Operational = "", status = "Coming Soon"))
      arc_log("reset", "Stations", nm, row$address, "PlugShare_Operational", "Yes", "",
              "reset to Coming Soon (confirmation withdrawn)")
      showNotification(HTML(paste0("<b>", htmlEscape(nm), "</b> reset to Coming Soon.<br>",
        "<span style='font-size:11px'>Returned to the review queue &amp; removed from the status API — ",
        "the Scenario tool drops it on its next refresh.</span>")),
        type = "warning", duration = 8)
    }, ignoreInit = TRUE)
  }
  for (sid in BASE$station_id) wire_station(sid)

  # ---- Add Station form -----------------------------------------------------
  ns_msg <- reactiveVal(NULL)
  output$ns_msg <- renderUI({
    m <- ns_msg(); if (is.null(m)) return(NULL)
    div(class = paste0("ns-alert ns-", m$type), HTML(m$text))
  })
  ns_reset_form <- function() {
    updateTextInput(session, "ns_name", value = "")
    updateTextInput(session, "ns_address", value = "")
    updateNumericInput(session, "ns_lat", value = NA)
    updateNumericInput(session, "ns_lon", value = NA)
    updateTextInput(session, "ns_psid", value = "")
    updateTextInput(session, "ns_network", value = "")
    updateTextInput(session, "ns_plugs", value = "")
    updateTextInput(session, "ns_chargers", value = "")
    updateTextInput(session, "ns_open", value = "")
    updateTextAreaInput(session, "ns_notes", value = "")
    updateSelectInput(session, "ns_type", selected = "Coming_Soon")
    updateSelectInput(session, "ns_conf", selected = "Medium")
  }
  observeEvent(input$ns_clear, { ns_reset_form(); ns_msg(NULL) })
  observeEvent(input$ns_save, {
    g    <- function(x) trimws(as.character(x %||% ""))
    name <- g(input$ns_name); addr <- g(input$ns_address); st <- g(input$ns_state)
    lat  <- suppressWarnings(as.numeric(input$ns_lat))
    lon  <- suppressWarnings(as.numeric(input$ns_lon))
    miss <- c(if (!nzchar(name)) "Station name", if (!nzchar(addr)) "Street address",
              if (!nzchar(st)) "State", if (is.na(lat)) "Latitude", if (is.na(lon)) "Longitude")
    if (length(miss) > 0) {
      ns_msg(list(type = "err", text = paste0("Please complete the required field(s): <b>",
                  paste(miss, collapse = ", "), "</b>."))); return()
    }
    if (lat < -90 || lat > 90 || lon < -180 || lon > 180) {
      ns_msg(list(type = "err",
        text = "Latitude must be between -90 and 90, and longitude between -180 and 180.")); return()
    }
    id <- slugify(addr)
    if (id %in% stations_rv()$station_id || custom_exists(id)) {
      ns_msg(list(type = "err",
        text = "A station with this address already exists in the tracker.")); return()
    }
    dsrc <- g(input$ns_type); if (!nzchar(dsrc)) dsrc <- "Coming_Soon"
    conf <- if (identical(dsrc, "Coming_Soon")) g(input$ns_conf) else ""
    rec <- data.frame(station_id = id, station_name = name, address = addr, state = st,
      lat = as.character(lat), lon = as.character(lon), location_id = g(input$ns_psid),
      network = g(input$ns_network), plugs = g(input$ns_plugs), chargers = g(input$ns_chargers),
      open_date = g(input$ns_open), notes = g(input$ns_notes),
      added_at = as.character(Sys.time()), data_source = dsrc, confidence_level = conf,
      stringsAsFactors = FALSE)
    ok <- tryCatch({ add_custom_station(rec); seed_tracking(rec); TRUE },
                   error = function(e) { ns_msg(list(type = "err",
                     text = paste("Save failed:", htmlEscape(conditionMessage(e))))); FALSE })
    if (!ok) return()
    api_save_station(rec)   # legacy Render copy (a no-op once STATUS_API_URL is unset)
    # Route to the correct ArcGIS layer: NEVI Awarded sites -> Awards layer (where
    # Scenario reads them); every other type -> Stations layer. Station rows are tagged
    # added_by_tracker so the "added here" identity lives in the LAYER and survives the
    # container restarts that wipe the local SQLite.
    arc_ok <- if (identical(dsrc, "NEVI Awarded Sites")) {
      arc_add(ARC_AWARDS_URL, arc_award_fields(rec), rec$lon, rec$lat)
    } else {
      f <- arc_station_fields(rec)
      f$added_by_tracker <- "Yes"
      f$added_at <- as.character(Sys.time())
      arc_add(ARC_STATIONS_URL, f, rec$lon, rec$lat)
    }
    arc_log("add", if (identical(dsrc, "NEVI Awarded Sites")) "Awards" else "Stations",
            name, addr, details = paste0("type: ", dsrc,
              if (identical(dsrc, "Coming_Soon")) paste0("; confidence: ", conf) else "",
              if (isTRUE(arc_ok)) "" else "; ARCGIS WRITE FAILED"))
    # NEVER fail silently: a station that didn't reach ArcGIS is lost on the next restart.
    if (arc_ready() && !isTRUE(arc_ok)) {
      showNotification(HTML(paste0(
        "<b>Saved locally, but the ArcGIS write FAILED.</b><br>",
        "<span style='font-size:11px'>This station is <b>not</b> in the shared layer and ",
        "will be lost when the app restarts. Check the ArcGIS connection, then delete and ",
        "re-add it.</span>")), type = "error", duration = NULL)
    }
    # Coming Soon customs join the live map/review universe; other types are passthrough.
    brow <- custom_to_base(rec)
    if (!is.null(brow)) {
      stations_rv(rbind(stations_rv(), brow[, names(stations_rv())]))
      wire_station(id)
    }
    rv$track <- read_tracking()
    ns_reset_form()
    msg_tail <- if (identical(dsrc, "Coming_Soon"))
      "added to the map. It will be flagged for review automatically when PlugShare shows it operational."
    else
      paste0("sent straight to the Scenario tool's <b>", type_label(dsrc),
             "</b> layer — no approval needed.")
    ns_msg(list(type = "ok", text = paste0("<b>", htmlEscape(name),
      "</b> saved to the tracker database — ", msg_tail)))
    showNotification(HTML(paste0("<b>", htmlEscape(name), "</b> added to the tracker.")),
                     type = "message", duration = 5)
  })
  output$ns_recent <- renderUI({
    rv$track  # re-render after each add / edit / delete
    cs <- read_custom_stations()
    if (nrow(cs) == 0) return(div(class = "ns-empty", "No stations added yet."))
    cs <- cs[order(cs$added_at, decreasing = TRUE), , drop = FALSE]
    rows <- lapply(seq_len(nrow(cs)), function(i) {
      r <- cs[i, ]
      tags$tr(
        tags$td(
          tags$div(class = "ns-tname", r$station_name),   # tags$ auto-escapes; no htmlEscape
          tags$div(class = "ns-taddr", r$address),
          tags$div(class = "ns-tmeta",
            tags$span(class = "ns-typechip", type_label(r$data_source)),
            if (identical(as.character(r$data_source), "Coming_Soon") &&
                nzchar(as.character(r$confidence_level %||% "")))
              tags$span(class = "ns-confchip",
                        style = paste0("background:", conf_color(r$confidence_level), ";color:",
                                       ifelse(r$confidence_level == "Medium", "#3a3000", "#fff")),
                        r$confidence_level))),
        tags$td(class = "ns-tc", r$state),
        tags$td(class = "ns-tc", substr(as.character(r$added_at), 1, 10)),
        tags$td(class = "ns-tactions",
          actionButton(paste0("cedit_", r$station_id), bs_icon("pencil-square"),
                       class = "btn btn-xs btn-edit", title = "Edit"),
          actionButton(paste0("cdel_", r$station_id), bs_icon("trash3"),
                       class = "btn btn-xs btn-del", title = "Delete")))
    })
    tags$table(class = "ns-table",
      tags$thead(tags$tr(tags$th("Station"), tags$th("State"), tags$th("Added"), tags$th(""))),
      tags$tbody(rows))
  })

  # Wire Edit/Delete handlers for each custom station (guarded, like wire_station),
  # and re-run when the custom set changes so newly-added stations get wired too.
  wired_custom <- new.env()
  wire_custom <- function(id) {
    if (!is.null(wired_custom[[id]])) return(invisible())
    wired_custom[[id]] <- TRUE
    # --- Delete: confirm, then remove from DB, map, and review queue ---
    observeEvent(input[[paste0("cdel_", id)]], {
      cs <- read_custom_stations(); r <- cs[cs$station_id == id, ]
      nm <- if (nrow(r)) r$station_name[1] else id
      showModal(modalDialog(title = "Delete station?",
        tags$p(HTML(paste0("Remove <b>", htmlEscape(nm), "</b> from the tracker entirely? ",
          "This deletes it from the database, the map, and the review queue — it cannot be undone."))),
        footer = tagList(modalButton("Cancel"),
          actionButton(paste0("cdelok_", id), "Delete", class = "btn btn-danger")),
        easyClose = TRUE))
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0("cdelok_", id)]], {
      cs0 <- read_custom_stations(); r0 <- cs0[cs0$station_id == id, ]   # grab address BEFORE delete
      addr0 <- if (nrow(r0)) r0$address[1] else ""
      delete_custom_station(id); delete_operational(id)   # also clear API if ever confirmed
      api_delete_station(id)                               # remove from the durable registry too
      if (nzchar(addr0)) {
        d_ok <- arc_delete(ARC_STATIONS_URL, "address", addr0)   # remove from the ArcGIS layer
        arc_log("delete", "Stations", nm, addr0, details =
                if (isTRUE(d_ok)) "deleted from layer + tracker" else "ARCGIS DELETE FAILED (local only)")
      }
      su <- stations_rv(); stations_rv(su[su$station_id != id, , drop = FALSE])
      rv$track <- read_tracking(); removeModal()
      showNotification("Station deleted.", type = "message", duration = 4)
    }, ignoreInit = TRUE)
    # --- Edit: open a dialog pre-filled with the station's fields ---
    observeEvent(input[[paste0("cedit_", id)]], {
      cs <- read_custom_stations(); r <- cs[cs$station_id == id, ]
      if (!nrow(r)) return(); r <- r[1, ]
      showModal(modalDialog(title = tagList(bs_icon("pencil-square"), " Edit station"), size = "l",
        div(class = "addform",
          layout_columns(col_widths = c(12),
            textInput(paste0("e_name_", id), HTML('Station name <span class="req">*</span>'),
                      value = r$station_name)),
          layout_columns(col_widths = c(4, 4, 4),
            selectInput(paste0("e_state_", id), "State", choices = TRACKER_STATES,
                        selected = r$state),
            textInput(paste0("e_lat_", id), HTML('Latitude <span class="req">*</span>'), value = r$lat),
            textInput(paste0("e_lon_", id), HTML('Longitude <span class="req">*</span>'), value = r$lon)),
          layout_columns(col_widths = c(6, 6),
            selectInput(paste0("e_type_", id), "Station type",
                        choices = c("Coming Soon" = "Coming_Soon",
                                    "NEVI Awarded Site" = "NEVI Awarded Sites",
                                    "NEVI Creditable" = "NEVI_Creditable_Stations",
                                    "Tesla Supercharger" = "Tesla_Supercharger",
                                    "R2 Proposal" = "Indiana R2 NEVI Proposals"),
                        selected = if (nzchar(r$data_source %||% "")) r$data_source else "Coming_Soon"),
            conditionalPanel(paste0("input['e_type_", id, "'] == 'Coming_Soon'"),
              selectInput(paste0("e_conf_", id), "Confidence",
                          choices = CONF_CHOICES,
                          selected = if (nzchar(r$confidence_level %||% "")) r$confidence_level else "Medium"))),
          layout_columns(col_widths = c(6, 6),
            textInput(paste0("e_psid_", id), "PlugShare location ID", value = r$location_id),
            textInput(paste0("e_net_", id), "Network", value = r$network)),
          layout_columns(col_widths = c(4, 4, 4),
            textInput(paste0("e_plugs_", id), "Connectors", value = r$plugs),
            textInput(paste0("e_chg_", id), "Ports / chargers", value = r$chargers),
            textInput(paste0("e_open_", id), "Expected open date", value = r$open_date)),
          textAreaInput(paste0("e_notes_", id), "Notes", value = r$notes, height = "70px"),
          tags$div(class = "muted", style = "font-size:12px",
            "Address can't be edited (it is the station's key). Delete and re-add to change it.")),
        footer = tagList(modalButton("Cancel"),
          actionButton(paste0("ceditok_", id), "Save changes", class = "btn btn-gold")),
        easyClose = FALSE))
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0("ceditok_", id)]], {
      gg  <- function(s) trimws(as.character(input[[paste0(s, id)]] %||% ""))
      nm  <- gg("e_name_"); lat <- suppressWarnings(as.numeric(gg("e_lat_")))
      lon <- suppressWarnings(as.numeric(gg("e_lon_"))); st <- gg("e_state_")
      if (!nzchar(nm) || is.na(lat) || is.na(lon)) {
        showNotification("Name, latitude and longitude are required.", type = "error", duration = 5); return()
      }
      dsrc <- gg("e_type_"); if (!nzchar(dsrc)) dsrc <- "Coming_Soon"
      before <- read_custom_stations()          # snapshot BEFORE the update, to diff against
      brow <- before[before$station_id == id, ]
      f <- list(station_name = nm, state = st, lat = as.character(lat), lon = as.character(lon),
                location_id = gg("e_psid_"), network = gg("e_net_"), plugs = gg("e_plugs_"),
                chargers = gg("e_chg_"), open_date = gg("e_open_"), notes = gg("e_notes_"),
                data_source = dsrc,
                confidence_level = if (identical(dsrc, "Coming_Soon")) gg("e_conf_") else "")
      update_custom_station(id, f)
      cur <- read_custom_stations(); cr <- cur[cur$station_id == id, ]
      if (nrow(cr)) api_save_station(cr[1, , drop = FALSE])   # push the edit to the durable API
      if (nrow(cr)) arc_update(ARC_STATIONS_URL, "address", cr$address[1],  # push the edit to ArcGIS
                               arc_station_fields(cr[1, , drop = FALSE]))
      # One audit row per field that actually changed, so the log shows what was edited.
      if (nrow(brow) && nrow(cr)) {
        for (k in c("station_name","state","network","plugs","chargers","open_date",
                    "notes","data_source","confidence_level","lat","lon","location_id")) {
          ov <- as.character(brow[[k]][1] %||% ""); nv <- as.character(cr[[k]][1] %||% "")
          if (is.na(ov)) ov <- ""; if (is.na(nv)) nv <- ""
          if (!identical(ov, nv))
            arc_log("edit", "Stations", nm, cr$address[1], k, ov, nv, "edited via Edit dialog")
        }
      }
      # refresh this station's identity row in the live universe
      su <- stations_rv(); i <- which(su$station_id == id)
      if (length(i) == 1) {
        su$station_name[i] <- nm; su$state[i] <- st
        su$lat[i] <- lat; su$lon[i] <- lon
        su$location_id[i] <- f$location_id
        su$plugshare_url[i] <- if (nzchar(f$location_id))
          paste0("https://www.plugshare.com/location/", f$location_id) else ""
        su$network[i] <- f$network; su$open_date[i] <- f$open_date
        su$data_source[i] <- f$data_source            # so type change re-colors live
        su$confidence_level[i] <- f$confidence_level  # so confidence re-colors live
        stations_rv(su)
      }
      rv$track <- read_tracking(); removeModal()
      showNotification(HTML(paste0("<b>", htmlEscape(nm), "</b> updated.")),
                       type = "message", duration = 4)
    }, ignoreInit = TRUE)
  }
  observe({ rv$track; for (cid in read_custom_stations()$station_id) wire_custom(cid) })

  # ---- Activity log panel (reads the ArcGIS audit table) -------------------------
  # Shows the most recent actions right under "Recently added", so whoever is adding
  # stations sees the consequences of their edits in context. Reads straight from the
  # audit TABLE in ArcGIS, so it is the same durable history everyone else sees.
  activity_rv <- reactiveVal(NULL)
  load_activity <- function(n = 30) {
    if (!arc_ready() || !nzchar(ARC_AUDIT_URL)) return(NULL)
    tryCatch({
      .arc_auth()
      d <- arcgislayers::arc_read(ARC_AUDIT_URL)
      if (inherits(d, "sf")) d <- sf::st_drop_geometry(d)
      d <- as.data.frame(d, stringsAsFactors = FALSE)
      if (nrow(d) > 0 && "timestamp" %in% names(d))
        d <- d[order(as.character(d$timestamp), decreasing = TRUE), , drop = FALSE]
      utils::head(d, n)
    }, error = function(e) {
      message("Activity log read failed: ", conditionMessage(e)); NULL })
  }
  observe({ rv$track; activity_rv(load_activity()) })   # refresh after any tracker change
  observeEvent(input$log_refresh, {
    activity_rv(load_activity())
    showNotification("Activity log refreshed.", type = "message", duration = 3)
  })
  output$ns_activity <- renderUI({
    d <- activity_rv()
    if (is.null(d))
      return(div(class = "ns-empty", "Activity log not connected yet."))
    if (nrow(d) == 0)
      return(div(class = "ns-empty", "No activity recorded yet."))
    act_chip <- function(a) {
      col <- switch(tolower(a),
                    "add" = "#2e7d32", "delete" = "#c62828", "edit" = "#1565c0",
                    "confirm" = "#00695c", "reset" = "#ef6c00", "#546e7a")
      tags$span(class = "ns-typechip",
                style = paste0("background:", col, ";color:#fff"), toupper(a))
    }
    rows <- lapply(seq_len(nrow(d)), function(i) {
      r <- d[i, ]
      g <- function(k) {
        v <- if (k %in% names(r)) r[[k]] else ""
        if (is.null(v) || length(v) == 0 || is.na(v)) "" else as.character(v)
      }
      detail <- if (nzchar(g("field")))
        paste0(g("field"), ": ",
               if (nzchar(g("old_value"))) g("old_value") else "—", " → ",
               if (nzchar(g("new_value"))) g("new_value") else "—")
      else g("details")
      tags$tr(
        tags$td(
          tags$div(class = "ns-tname", if (nzchar(g("station_name"))) g("station_name") else "—"),
          tags$div(class = "ns-tmeta", act_chip(g("action")),
                   tags$span(class = "muted", style = "margin-left:6px", detail))),
        tags$td(class = "ns-tc", g("layer")),
        tags$td(class = "ns-tc", substr(g("timestamp"), 1, 16)))
    })
    tags$table(class = "ns-table",
      tags$thead(tags$tr(tags$th("Action"), tags$th("Layer"), tags$th("When"))),
      tags$tbody(rows))
  })

  # ---- R1 Awards editor (ArcGIS Awards layer: edit any field / add / delete) -----
  awards_rv <- reactiveVal(NULL)
  load_awards <- function(refresh = FALSE) {
    if (!arc_ready()) return(data.frame())
    if (refresh) arc_snapshot(ARC_AWARDS_URL, TRUE)
    df   <- arc_canonical_df(ARC_AWARDS_URL, AWARD_COLS)
    oidn <- names(df)[.arc_norm(names(df)) == "objectid"]
    if (length(oidn)) df <- df[, c(oidn, setdiff(names(df), oidn)), drop = FALSE]  # ObjectId first
    df
  }
  observe({ if (is.null(awards_rv())) awards_rv(load_awards()) })
  observeEvent(input$aw_reload, {
    awards_rv(load_awards(refresh = TRUE))
    showNotification("Awards reloaded from ArcGIS.", type = "message", duration = 3)
  })
  output$awards_tbl <- renderDT({
    df <- awards_rv(); req(!is.null(df))
    if (nrow(df) == 0)
      return(datatable(data.frame(Message = "No awards to show (or ArcGIS is not enabled)."),
                       rownames = FALSE, options = list(dom = "t")))
    datatable(df, rownames = FALSE, selection = "single",
      editable = list(target = "cell", disable = list(columns = 0)),   # ObjectId read-only
      options = list(scrollX = TRUE, pageLength = 10, dom = "tip"))
  }, server = FALSE)
  observeEvent(input$awards_tbl_cell_edit, {
    info <- input$awards_tbl_cell_edit
    df   <- awards_rv(); req(!is.null(df), nrow(df) > 0)
    colname <- names(df)[info$col + 1]
    if (identical(.arc_norm(colname), "objectid")) return()      # never edit the key
    oid <- df[[1]][info$row]
    old_val <- tryCatch(as.character(df[info$row, colname]), error = function(e) "")
    ok  <- arc_update_oid(ARC_AWARDS_URL, oid, setNames(list(info$value), colname))
    if (ok) {
      hostcol0 <- which(.arc_norm(names(df)) == "sitehost")
      arc_log("edit", "Awards",
              if (length(hostcol0)) as.character(df[[hostcol0[1]]][info$row]) else "",
              "", colname, old_val, as.character(info$value), "R1 Awards inline edit")
      df[info$row, colname] <- info$value; awards_rv(df)
      showNotification(sprintf("Saved %s.", colname), type = "message", duration = 3)
    } else {
      showNotification("Save failed (check ArcGIS connection).", type = "error", duration = 5)
      awards_rv(load_awards(refresh = TRUE))   # re-sync so the table matches the layer
    }
  })
  aw_fid <- function(col) paste0("awadd_", gsub("[^A-Za-z0-9]", "_", col))
  observeEvent(input$aw_add_open, {
    fields <- lapply(AWARD_COLS, function(c) textInput(aw_fid(c), c, value = ""))
    showModal(modalDialog(title = tagList(bs_icon("plus-circle"), " Add R1 award"), size = "l",
      div(class = "addform",
        tags$div(class = "muted", style = "margin-bottom:8px",
          "Longitude and Latitude are required — they place the point on the map."),
        do.call(tagList, fields)),
      footer = tagList(modalButton("Cancel"),
        actionButton("aw_add_save", "Add award", class = "btn btn-gold")),
      easyClose = FALSE))
  })
  observeEvent(input$aw_add_save, {
    vals <- setNames(lapply(AWARD_COLS, function(c) trimws(as.character(input[[aw_fid(c)]] %||% ""))),
                     AWARD_COLS)
    lon <- suppressWarnings(as.numeric(vals[["Longitude"]]))
    lat <- suppressWarnings(as.numeric(vals[["Latitude"]]))
    if (is.na(lon) || is.na(lat)) {
      showNotification("Longitude and Latitude are required and must be numeric.",
                       type = "error", duration = 5); return()
    }
    fields <- vals[setdiff(AWARD_COLS, c("Longitude", "Latitude"))]   # geometry from lon/lat
    ok <- arc_add(ARC_AWARDS_URL, fields, lon, lat)
    arc_log("add", "Awards", as.character(vals[["Site.Host"]] %||% ""),
            as.character(vals[["Site.Address"]] %||% ""),
            details = if (isTRUE(ok)) "award added" else "ARCGIS WRITE FAILED")
    if (ok) {
      removeModal(); awards_rv(load_awards(refresh = TRUE))
      showNotification("Award added to the ArcGIS layer.", type = "message", duration = 5)
    } else {
      showNotification("Add failed (check ArcGIS connection).", type = "error", duration = 6)
    }
  })
  observeEvent(input$aw_delete, {
    df <- awards_rv(); sel <- input$awards_tbl_rows_selected
    if (is.null(sel) || length(sel) != 1) {
      showNotification("Select a single row to delete.", type = "warning", duration = 4); return()
    }
    hostcol <- which(.arc_norm(names(df)) == "sitehost")
    lbl <- if (length(hostcol)) df[[hostcol[1]]][sel] else ""
    showModal(modalDialog(title = "Delete award?",
      tags$p(HTML(paste0("Permanently remove this award",
        if (length(lbl) && !is.na(lbl) && nzchar(lbl)) paste0(" (<b>", htmlEscape(lbl), "</b>)") else "",
        " from the ArcGIS layer? This cannot be undone."))),
      footer = tagList(modalButton("Cancel"),
        actionButton("aw_delete_ok", "Delete", class = "btn btn-danger")),
      easyClose = TRUE))
  })
  observeEvent(input$aw_delete_ok, {
    df <- awards_rv(); sel <- input$awards_tbl_rows_selected; req(length(sel) == 1)
    hostcol1 <- which(.arc_norm(names(df)) == "sitehost")
    ok <- arc_delete_oid(ARC_AWARDS_URL, df[[1]][sel])
    arc_log("delete", "Awards",
            if (length(hostcol1)) as.character(df[[hostcol1[1]]][sel]) else "", "",
            details = if (isTRUE(ok)) "award deleted" else "ARCGIS DELETE FAILED")
    removeModal()
    if (ok) {
      awards_rv(load_awards(refresh = TRUE))
      showNotification("Award deleted.", type = "message", duration = 4)
    } else {
      showNotification("Delete failed (check ArcGIS connection).", type = "error", duration = 6)
    }
  })

  # ---- PlugShare tab (click a marker → detail on the left + popup on the map) ----
  ps_selected <- reactiveVal(NULL)   # holds the clicked station_id (NULL = nothing selected yet)
  sel_station <- reactive({
    id <- ps_selected(); if (is.null(id)) return(NULL)
    m <- merged(); s <- m[m$station_id == id, ]
    if (nrow(s) == 0) NULL else s[1, ]
  })

  # The map is drawn ONCE: all stations + the Indiana boundary, fit to the whole state.
  # Markers carry layerId = station_id so a click tells us which station was tapped.
  output$ps_map <- renderLeaflet({
    all <- isolate(merged()); all <- all[!is.na(all$lat) & !is.na(all$lon), ]
    leaflet(options = leafletOptions(zoomControl = TRUE)) %>%
      addProviderTiles(providers$Esri.WorldStreetMap, group = "ESRI Streets") %>%
      addProviderTiles(providers$Esri.WorldTopoMap,   group = "ESRI Topo") %>%
      addProviderTiles(providers$Esri.WorldImagery,   group = "ESRI Imagery") %>%
      addLayersControl(baseGroups = c("ESRI Streets","ESRI Topo","ESRI Imagery"),
                       options = layersControlOptions(collapsed = TRUE)) %>%
      addPolylines(lng = BS_BORDER$x, lat = BS_BORDER$y, color = "#9aa5b5",
                   weight = 1, opacity = .7) %>%
      add_indiana(fill = TRUE) %>%
      # No click popup here — clicking a marker fills the sidebar detail panel instead
      # (avoids duplicating the same info on the map and in the sidebar). Hover shows the name.
      addCircleMarkers(data = all, lng = ~lon, lat = ~lat, layerId = ~station_id,
        radius = 9, color = "#fff", weight = 2, fillColor = ~color, fillOpacity = .95,
        label = lapply(paste0("<b>", htmlEscape(all$station_name), "</b><br>",
                              htmlEscape(all$disp)), HTML)) %>%
      addLegend("topright",
        colors = c(INDOT$green, INDOT$teal, INDOT$amber, INDOT$red, INDOT$brown),
        labels = c("Operational","Coming Soon","Needs Review","Under Repair","Not on PlugShare"),
        title = "Status", opacity = .9, className = "info legend status-legend") %>%
      {if (any(all$cls == "nc", na.rm = TRUE))
         addLegend(., "topright",
           colors = c(CONF_COLORS[["High"]], CONF_COLORS[["Medium"]], CONF_COLORS[["Low"]]),
           labels = c("High", "Medium", "Low"),
           title = "Added station - confidence", opacity = .9,
           className = "info legend conf-legend")
       else .} %>%
      fitBounds(IN_BBOX$xmin, IN_BBOX$ymin, IN_BBOX$xmax, IN_BBOX$ymax)
  })

  # Keep marker colours in sync with status changes (flag/confirm) without redrawing the map.
  observe({
    all <- merged(); all <- all[!is.na(all$lat) & !is.na(all$lon), ]
    leafletProxy("ps_map") %>% clearMarkers() %>%
      addCircleMarkers(data = all, lng = ~lon, lat = ~lat, layerId = ~station_id,
        radius = 9, color = "#fff", weight = 2, fillColor = ~color, fillOpacity = .95,
        label = lapply(paste0("<b>", htmlEscape(all$station_name), "</b><br>",
                              htmlEscape(all$disp)), HTML))
  })

  # A marker click selects the station: left panel updates, and we ease the map toward it.
  observeEvent(input$ps_map_marker_click, {
    clk <- input$ps_map_marker_click
    ps_selected(clk$id)
    leafletProxy("ps_map") %>% flyTo(clk$lng, clk$lat, zoom = 13)
  })

  output$ps_panel <- renderUI({
    s <- sel_station()
    if (is.null(s))   # default prompt before anything is clicked
      return(div(class = "ps-empty",
        svg_to_tag("pin", INDOT$navy, 26),
        tags$div(tags$b("Click a station on the map"),
          tags$div(class = "muted",
            "Its PlugShare detail and a link to the live listing will appear here."))))
    line <- function(k, v) if (!is.na(v) && v != "")
      div(class = "ps-line", span(class = "k", k), span(class = "v", v)) else NULL
    plugs <- if (!is.na(s$plugs) && s$plugs != "")
      lapply(strsplit(s$plugs, ",\\s*")[[1]], function(p) span(class = "ps-plug", p)) else NULL
    open <- if (s$plugshare_url != "")
      tags$a(class = "ps-open", href = s$plugshare_url, target = "_blank", rel = "noopener",
             HTML("Open full PlugShare listing &#8599;"))
      else span(class = "ps-note", "Not listed on PlugShare.")
    div(class = "ps-panel",
      div(class = "ps-head", tags$h3(s$station_name), div(class = "ps-sub", s$address),
          span(class = paste("ps-status", paste0("st-", s$cls)), s$disp)),
      div(class = "ps-body",
        if (!is.null(plugs)) div(style = "margin-bottom:8px", plugs),
        line("Network", s$network), line("Ports", s$chargers),
        line("PlugShare ID", s$location_id),
        line("Open date", if (!is.null(s$open_date)) s$open_date else ""),
        line("Verified", s$verified_date),
        line("Last live check", s$last_checked),
        if (!is.na(s$notes) && s$notes != "") div(class = "ps-note", s$notes),
        if (s$location_id != "")
          actionButton("check_one", "Check this station's live status",
                       icon = icon("satellite-dish"), class = "btn btn-gold btn-sm w-100 mt-2 mb-2"),
        open,
        div(class = "ps-note", "PlugShare blocks iframe embedding, so this recreates the listing; the link opens the live page.")))
  })
}

shinyApp(app_ui, server)
