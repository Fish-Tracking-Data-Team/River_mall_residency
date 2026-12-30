# ============================================================================
# residency_functions.R
# ----------------------------------------------------------------------------
# Turn raw detections into a RESIDENCY table: one row per "event" (tag-receiver
# interaction), in time order, for every tag in the study.
#
# Functions
#   read_rivermall_inputs()    read + check the receivers / releases / tags workbook
#   slim_detections()          cut FathomR detections down to 3 columns + study tags
#   build_residency()          detections -> residency table
#   read_residency_external()  colleague's Out_Residency_*.xlsx -> residency table
#   plot_rivermall_fish()      builds rivermall plot for individual fish 
#
# Requires: TelemetryHelpeR/R/Functions.R
# ============================================================================

library(data.table)
library(readxl)
library(ggplot2)

# ---- 0. Get the slim detections (raw files -> det.rds -> det_slim.rds) -----

#' Load slim detections, making them from the raw receiver files if needed
#'
#' Uses the first of these it finds:
#'   1. det_slim_file – slim detections (fast; every normal run)
#'   2. det_full_file – full FathomR detections -> slimmed and saved
#'   3. raw_dir       – receiver CSVs, parsed with FathomR -> full detections
#'                      saved (if save_full) -> slimmed and saved
#' Delete det_slim.rds if the tags sheet changes; delete both .rds files if
#' the raw receiver files change – the next run remakes them.
#'
#' @param raw_dir       Folder with the receiver CSV files 
#' @param det_full_file Path for the full detections .rds.
#' @param det_slim_file Path for the slim detections .rds.
#' @param tags          The tags table from read_rivermall_inputs().
#' @param save_full     Save the full detections too (useful for other analyses).
#' @return Slim detections (see slim_detections()).
load_detections <- function(raw_dir, det_full_file, det_slim_file, tags, save_full = TRUE) {
  
  # 1. Slim file already made? Use it.
  if (file.exists(det_slim_file)) {
    message("Loading slim detections: ", det_slim_file)
    return(readRDS(det_slim_file))
  }
  
  # 2. Full detections already made? Load them. 3. Otherwise parse the raw files.
  if (file.exists(det_full_file)) {
    message("Loading full detections (slow): ", det_full_file)
    det_full <- readRDS(det_full_file)
  } else {
    message("Parsing receiver files in ", raw_dir, " (slow) ...")
    # FathomR first; if it fails (e.g. FathomR / data.table version issue),
    # read the DET rows straight from the CSVs with TelemetryHelpeR instead
    det_full <- tryCatch(
      FathomR::parse_fathom_files(raw_dir, rec_type = "det",
                                  output = "list", as_tibble = FALSE)$det,
      error = function(e) {
        message("FathomR failed (", conditionMessage(e), ") – reading DET rows directly instead.")
        as.data.table(read_fathom_diag_tables(raw_dir, records = "DET")$det)
      })
    if (save_full) saveRDS(det_full, det_full_file)
  }
  
  # Slim, save, free memory
  det <- slim_detections(det_full, tags)
  rm(det_full); gc()
  saveRDS(det, det_slim_file)
  det
}


# ---- 1. Read the inputs workbook --------------------------------------------

#' Read and check the rivermall inputs workbook
#'
#' The workbook has three sheets (see rivermall_inputs.xlsx for a filled-in
#' example):
#'   receivers: receiver_sn, station, station_label (optional), latitude,
#'              longitude, river_km
#'   releases:  release_site, latitude, longitude, river_km (may be blank)
#'   tags:      tag_id, hr_id, subcode, release_site,
#'              release_time (optional, local time)
#'              tag_model, pred_id, pred_subcode (optional – predation tags)
#'
#' river_km = distance along the river from one common reference point
#' (negative = downstream). Must be entered for every receiver.
#' A release site without river_km gets the river_km of its nearest receiver.
#'
#' @param path Path to the .xlsx workbook.
#' @param tz   Time zone that release_time is recorded in.
#' @return A list with data.tables: receivers, releases, tags.
read_rivermall_inputs <- function(path, tz = "America/Halifax") {

  receivers <- as.data.table(read_excel(path, sheet = "receivers"))
  releases  <- as.data.table(read_excel(path, sheet = "releases"))
  tags      <- as.data.table(read_excel(path, sheet = "tags"))

  .rm_check_cols(receivers, c("receiver_sn", "station", "latitude",
                              "longitude", "river_km"), "receivers")
  .rm_check_cols(releases, c("release_site", "latitude", "longitude", "river_km"),
                 "releases")
  .rm_check_cols(tags, c("tag_id", "hr_id", "subcode", "release_site"), "tags")

  # Consistent types so joins with the detections work
  receivers[, receiver_sn := as.integer(receiver_sn)]
  receivers[, river_km := as.numeric(river_km)]
  releases[, river_km := as.numeric(river_km)]
  
  # Optional station_label: add it if missing; blanks show the short station code
  if (!"station_label" %in% names(receivers)) receivers[, station_label := NA_character_]
  receivers[, station_label := as.character(station_label)]
  receivers[is.na(station_label) | station_label == "", station_label := station]

  tags[, `:=`(tag_id = as.character(tag_id),
              hr_id = as.character(hr_id),
              subcode = as.character(as.integer(subcode)))]

  # ---- Basic checks ----
  if (anyDuplicated(receivers$receiver_sn)) stop("Duplicate receiver_sn in 'receivers'.", call. = FALSE)
  if (anyDuplicated(tags$tag_id))           stop("Duplicate tag_id in 'tags' – each fish needs a unique label.", call. = FALSE)
  if (anyDuplicated(tags[, .(hr_id, subcode)])) stop("Duplicate hr_id + subcode in 'tags'.", call. = FALSE)
  bad_site <- setdiff(tags$release_site, releases$release_site)
  if (length(bad_site) > 0) {
    stop("release_site in 'tags' not found in 'releases': ",
         paste(bad_site, collapse = ", "), call. = FALSE)
  }

  # ---- River km: must be entered for every receiver ----
  missing_km <- receivers[is.na(river_km), station]
  if (length(missing_km) > 0) {
    stop("river_km is blank for receiver(s): ", paste(missing_km, collapse = ", "),
         ". Enter river km for every receiver.", call. = FALSE)
  }

  # Release sites with no river_km: borrow the nearest receiver's value
  for (i in which(is.na(releases$river_km))) {
    d <- haversine(releases$latitude[i], releases$longitude[i],
                   receivers$latitude, receivers$longitude) / 1000   # km
    releases$river_km[i] <- receivers$river_km[which.min(d)]
    message("Release site '", releases$release_site[i], "' has no river_km; using nearest receiver (",
            receivers$station[which.min(d)], ", ", round(min(d), 2), " km away).")
  }
  
  # ---- Optional predation columns (V3D tags) ----
  # pred_id / pred_subcode: the ID + subcode the tag switches to once it detects
  # it has been eaten. Blank (or 0) for ordinary tags. tag_model is for reference.
  for (col in c("tag_model", "pred_id", "pred_subcode")) {
    if (!col %in% names(tags)) tags[, (col) := NA_character_]
  }
  tags[, `:=`(tag_model    = as.character(tag_model),
              pred_id      = as.character(pred_id),
              pred_subcode = as.character(as.integer(pred_subcode)))]
  tags[pred_id %in% c("", "0"), `:=`(pred_id = NA_character_, pred_subcode = NA_character_)]
  
  # A predation ID must be unique, and must not be another tag's own ID
  pred <- tags[!is.na(pred_id), .(pred_id, pred_subcode)]
  if (anyDuplicated(pred)) stop("Duplicate pred_id + pred_subcode in 'tags'.", call. = FALSE)
  clash <- pred[tags, on = .(pred_id = hr_id, pred_subcode = subcode), nomatch = NULL]
  if (nrow(clash) > 0) {
    stop("pred_id + pred_subcode is also another tag's own hr_id + subcode: ",
         paste(clash$pred_id, collapse = ", "), call. = FALSE)
  }

  # Optional release time (local)
  if ("release_time" %in% names(tags)) {
    tags[, release_time := lubridate::force_tz(as.POSIXct(release_time), tz)]
  } else {
    tags[, release_time := as.POSIXct(NA)]
  }

  list(receivers = receivers, releases = releases, tags = tags)
}

# ---- Small helpers (internal) ----------------------------------------------

# Stop with a clear message if a sheet is missing required columns.
.rm_check_cols <- function(dt, required, sheet) {
  missing <- setdiff(required, names(dt))
  if (length(missing) > 0) {
    stop("Sheet '", sheet, "' is missing column(s): ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
}


# ---- 2. Slim the detections -------------------------------------------------

#' Cut FathomR detections down to what the residency step needs
#'
#' The full FathomR table is ~20 text columns and very large (~9 GB in memory
#' for Mersey). This keeps 3 columns and only rows for tags in the study,
#' which also drops receivers' own sync/reference tags. Save the result with
#' saveRDS() and load THAT in future instead of the full file.
#' 
#' Times are returned in UTC, using each row's Time Offset (h) column
#' (works for Fathom exports in local time and time-synced files in UTC).
#'
#' @param det    Detections from FathomR::parse_fathom_files() (rec_type = "det").
#' @param tags   The tags table from read_rivermall_inputs().
#' @param id_col,full_id_col,time_col,serial_col Column names in `det`.
#' @return data.table: tag_id, receiver_sn, time
slim_detections <- function(det, tags,
                            id_col = "ID", full_id_col = "Full ID",
                            time_col = "Time", serial_col = "Serial",
                            offset_col = "Time Offset (h)") {

  n_in <- nrow(det)

  # Hours each row's Time is offset from UTC (-3 = local ADT, 0 or blank = UTC)
  offset_h <- suppressWarnings(as.numeric(det[[offset_col]]))
  offset_h[is.na(offset_h)] <- 0
  
  # Subcode depends on the tag type, which the shape of Full ID tells us:
  #   HTI:      "3103.52-01"      -> subcode = last part ("01")
  #   HR / PPM: "H307-1902-4778"  -> subcode = middle part (code space "1902");
  #             the ID column already holds the last part ("4778")
  full_id <- as.character(det[[full_id_col]])
  three_part <- grepl("^[^-]+-[^-]+-[^-]+$", full_id)
  full_id_subcode <- ifelse(three_part,
                            sub("^[^-]+-([^-]+)-.*$", "\\1", full_id),
                            sub("^.*-", "", full_id))
  
  slim <- data.table(
    hr_id       = as.character(det[[id_col]]),
    subcode     = as.character(as.integer(full_id_subcode)),   # "06" -> "6"
    receiver_sn = as.integer(det[[serial_col]]),
    # Convert every row to true UTC: UTC = Time - offset
    time        = lubridate::force_tz(det[[time_col]], "UTC") - offset_h * 3600
  )

  # A detection belongs to a fish if it matches the tag's own ID
  # (predated = FALSE) or, for predation tags, its predation ID (predated = TRUE)
  lookup <- tags[, .(hr_id, subcode, tag_id, predated = FALSE)]
  if ("pred_id" %in% names(tags)) {
    lookup <- rbind(lookup, tags[!is.na(pred_id), .(hr_id = pred_id, subcode = pred_subcode,
                                                    tag_id, predated = TRUE)])
  }
  slim <- slim[lookup, on = .(hr_id, subcode), nomatch = NULL]
  slim[, c("hr_id", "subcode") := NULL]
  setcolorder(slim, c("tag_id", "receiver_sn", "time", "predated"))
  setorder(slim, tag_id, time)

  not_found <- setdiff(tags$tag_id, unique(slim$tag_id))
  message("slim_detections: kept ", format(nrow(slim), big.mark = ","), " of ",
          format(n_in, big.mark = ","), " detections for ",
          uniqueN(slim$tag_id), " of ", nrow(tags), " study tags.")
  if (any(slim$predated)) {
    message("  ", format(sum(slim$predated), big.mark = ","), " detections on predation IDs, from ",
            uniqueN(slim[predated == TRUE, tag_id]), " fish.")
  }
  if (length(not_found) > 0) {
    message("  ", length(not_found), " study tag(s) never detected (first few: ",
            paste(head(not_found, 5), collapse = ", "), ").")
  }
  slim[]
}


# ---- 3. Build the residency table -------------------------------------------

#' Build a residency (event) table from detections
#'
#' Steps, per tag, in time order:
#'  1. Optional time window (study_start / study_end, and each fish's release_time).
#'  2. Attach each detection's station (receiver) from the inputs sheet.
#'  3. Remove duplicate detections at the same receiver less than `dedup_s`
#'     seconds apart (HR3 receivers log one transmission on 2 channels).
#'  4. Group detections into events per fish per station: a new event starts
#'     when that station hasn't heard the fish for more than `gap_s` seconds.
#'     Events at neighbouring stations can overlap in time.
#'  5. Flag events with fewer than `min_detections` detections as false
#'     (false_event = TRUE). Nothing is removed – plots can show or hide them.
#'
#' @param det            Output of slim_detections().
#' @param inputs         Output of read_rivermall_inputs().
#' @param gap_s          Seconds with no detection that ends an event (default 1 h).
#' @param min_detections Events with fewer detections are flagged false (default 2).
#' @param dedup_s        Detections at one receiver closer than this are duplicates.
#' @param study_start,study_end Optional POSIXct limits, in any time zone
#' @return data.table, one row per event (see "Residency columns" at the end of
#'         this file).
build_residency <- function(det, inputs,
                            gap_s = 3600,
                            min_detections = 2,
                            dedup_s = 1,
                            study_start = NULL, study_end = NULL) {

  rcv  <- inputs$receivers
  tags <- inputs$tags

  # Work on a copy so the caller's table is untouched
  d <- copy(as.data.table(det))
  if (!"predated" %in% names(d)) d[, predated := FALSE]   # older det_slim.rds files
  d <- d[, .(tag_id, receiver_sn, time, predated)]

  # ---- 1. Time window ----
  if (!is.null(study_start)) d <- d[time >= study_start]
  if (!is.null(study_end))   d <- d[time <= study_end]
  d <- d[tags[, .(tag_id, release_time)], on = "tag_id", nomatch = NULL]
  d <- d[is.na(release_time) | time >= release_time][, release_time := NULL]

  # ---- 2. Location for each detection ----
  unknown_rcv <- setdiff(unique(d$receiver_sn), rcv$receiver_sn)
  if (length(unknown_rcv) > 0) {
    warning("Dropping detections from receivers not in the inputs sheet: ",
            paste(unknown_rcv, collapse = ", "), call. = FALSE)
  }
 
  d <- d[rcv[, .(receiver_sn)], on = "receiver_sn", nomatch = NULL]
  
  # Numeric seconds are much faster than POSIXct arithmetic on millions of rows
  setorder(d, tag_id, time)
  d[, t := as.numeric(time)]

  # ---- 3. Remove duplicates at the same receiver ----
  d[, dt_same := t - shift(t), by = .(tag_id, receiver_sn, predated)]
  n_before <- nrow(d)
  d <- d[is.na(dt_same) | dt_same >= dedup_s][, dt_same := NULL]
  message("build_residency: removed ", format(n_before - nrow(d), big.mark = ","),
          " duplicate detections (< ", dedup_s, " s apart at the same receiver).")
  
  # ---- 4. Split into events (per fish, per receiver, before/after predation) ----
  # A new event starts only when that receiver hasn't heard the fish for more
  # than gap_s. Events at different receivers can overlap in time. Detections
  # on the predation ID (predated = TRUE) always form their own events.
  setorder(d, tag_id, receiver_sn, predated, t)
  d[, new_event := is.na(shift(t)) | (t - shift(t)) > gap_s,
    by = .(tag_id, receiver_sn, predated)]
  d[, ev := cumsum(new_event), by = .(tag_id, receiver_sn, predated)]
  
  ev <- d[, .(start = min(t), end = max(t), n_detections = .N),
          by = .(tag_id, ev, receiver_sn, predated)]
  
  rm(d); gc(verbose = FALSE)   # free the big table early

  # ---- 5. Flag events with too few detections as false (kept, not removed) ----
  ev[, false_event := n_detections < min_detections]
  message("build_residency: ", format(nrow(ev), big.mark = ","), " events; ",
          format(sum(ev$false_event), big.mark = ","), " flagged false (fewer than ",
          min_detections, " detections).")

  # ---- Tidy output ----
  tz <- attr(det$time, "tzone"); if (is.null(tz)) tz <- ""
  ev[, `:=`(event_start = as.POSIXct(start, origin = "1970-01-01", tz = tz),
            event_end   = as.POSIXct(end,   origin = "1970-01-01", tz = tz))]
  ev[, c("start", "end", "ev") := NULL]
  
  .rm_finish_residency(ev, inputs)
}

# ---- 4. Read an external residency file ------------------------------------

#' Convert Out_Residency_*.xlsx into a residency table
#'
#' Reads the rows tagged "<99>" in column A, using the header row tagged
#' "<19>". Events in this file are always per receiver. Times are converted
#' to UTC using the file's own offset (row "<08>"). Station details come from
#' the file itself. The residency file doesn't say where each fish was
#' released, so release sites come from the INPUT spec file
#' (input_path) if given; otherwise release_site / dist_from_release_km are empty.
#'
#' @param output_path      Out_Residency file (.xlsx or .csv)
#' @param input_path       Optional path to the matching IN_*_Specs.xlsx input file.
#' @param min_detections   Events with fewer detections are flagged false (default 2).
#' @return Residency data.table (same columns as build_residency()).
read_residency_external <- function(output_path, input_path = NULL, min_detections = 2) {
  
  # Read everything as text (.xlsx or .csv – same helper as the spec file)
  raw <- .rm_read_spec_raw(output_path)
  
  header_row <- which(raw[[1]] == "<19>")[1]
  if (is.na(header_row)) stop("Could not find the '<19>' header row.", call. = FALSE)
  
  dat <- raw[raw[[1]] == "<99>"]
  setnames(dat, make.names(as.character(unlist(raw[header_row])), unique = TRUE))
  
  # The file's own offset from UTC (row "<08>", 4th column)
  offset_h <- as.numeric(raw[raw[[1]] == "<08>"][[4]][1])
  if (is.na(offset_h)) stop("Could not read the time zone offset from row '<08>'.", call. = FALSE)
  
  # Times are local clock time in the file -> convert to UTC.
  #   .xlsx: Excel day numbers (days since 1899-12-30), e.g. 46161.43
  #   .csv:  text, e.g. "5/19/2026 10:16:26 AM"
  to_utc <- function(x) {
    num <- suppressWarnings(as.numeric(x))
    local_clock <- if (!anyNA(num)) {
      as.POSIXct(num * 86400, origin = "1899-12-30", tz = "UTC")
    } else {
      lubridate::mdy_hms(x, tz = "UTC")
    }
    local_clock - offset_h * 3600
  }
  
  # Pick out and rename the columns we need
  ev <- dat[, .(tag_id       = paste(as.integer(TagId), as.integer(cSpaceorSubCode), sep = "-"),  # e.g. "2530-9"
                location     = StructureLbl,
                receiver_sn  = as.integer(RcvrSN),
                river_km     = round(as.numeric(Distance.km.), 3),
                latitude     = as.numeric(Latitude),
                longitude    = as.numeric(Longitude),
                event_start  = to_utc(InTime),
                event_end    = to_utc(OutTime),
                n_detections = as.integer(NumDetects))]
  
  # ---- Release site per fish, from the input spec file (optional) ----
  if (!is.null(input_path)) {
    rel <- .rm_read_spec_tags(input_path)
    
    # Release river km = river km of the receiver at the release coordinates
    stations <- unique(ev[, .(location, river_km, latitude, longitude)])
    rel_sites <- unique(rel[, .(release_site, release_lat, release_lon)])
    for (i in seq_len(nrow(rel_sites))) {
      d_km <- haversine(rel_sites$release_lat[i], rel_sites$release_lon[i],
                        stations$latitude, stations$longitude) / 1000
      j <- which.min(d_km)
      rel_sites[i, `:=`(release_km = stations$river_km[j], at_station = stations$location[j],
                        offset_m = round(d_km[j] * 1000))]
    }
    message("Release sites matched to receivers: ",
            paste0(rel_sites$release_site, " = ", rel_sites$at_station,
                   " (", rel_sites$offset_m, " m)", collapse = ", "))
    
    rel <- rel[rel_sites, on = "release_site"]
    ev <- rel[, .(tag_id, release_site, release_km)][ev, on = "tag_id"]
    if (anyNA(ev$release_site)) {
      warning(uniqueN(ev[is.na(release_site), tag_id]), " fish in the residency file are not in the spec file.",
              call. = FALSE)
    }
    ev[, dist_from_release_km := river_km - release_km][, release_km := NULL]
  }
  
  # Same false-event rule as build_residency()
  ev[, false_event := n_detections < min_detections]
  
  .rm_finish_residency(ev, inputs = NULL)
}

# One row per included fish from an IN_*_Specs file (.xlsx or .csv, either
# layout): release site, release coordinates, tag model and predation tag.
# Columns are found by their header names, not their position.
.rm_read_spec_tags <- function(spec_path) {
  sp   <- .rm_read_spec_raw(spec_path)
  rel  <- .rm_spec_section(sp, "Release Label")
  tags <- .rm_spec_section(sp, "HR Id", "<300>")
  
  # Release number -> release site name (the column is called
  # "ReleaseNumber(0-20)" in one file and "ReleaseNumber(0-10)" in another)
  sites <- data.table(rel_num      = as.integer(rel[[grep("^ReleaseNumber", names(rel))[1]]]),
                      release_site = rel[["Release Label"]])
  
  fish <- data.table(
    tag_id       = paste(as.integer(tags[["HR Id"]]), as.integer(tags[["HR Subcode"]]), sep = "-"),
    rel_num      = as.integer(tags[[grep("^ReleaseNumber", names(tags))[1]]]),
    release_lat  = as.numeric(tags[["Fish Release Latitude"]]),
    release_lon  = as.numeric(tags[["Fish Release Longitude"]]),
    tag_model    = tags[["MODEL"]],
    pred_id      = as.character(as.integer(tags[["Predation Id"]])),
    pred_subcode = as.character(as.integer(tags[["Predation SubCode"]]))
  )
  # Predation Id of 0 (or blank) = not a predation tag
  fish[is.na(pred_id) | pred_id == "0", `:=`(pred_id = NA_character_, pred_subcode = NA_character_)]
  
  fish <- sites[fish, on = "rel_num"]
  if (anyNA(fish$release_site)) stop("Some tags in the spec file have an unknown release number.", call. = FALSE)
  if (anyDuplicated(fish$tag_id)) stop("Duplicate tag ID + subcode in the spec file.", call. = FALSE)
  
  fish[, .(tag_id, release_site, release_lat, release_lon, tag_model, pred_id, pred_subcode)]
}

# Read an IN_*_Specs file (.xlsx or .csv) as an all-text table with columns
# V1, V2, ... Column V1 holds the row codes ("<100>", "<297>", ...).
# Rows have different lengths, so for .csv we count the widest row first.
.rm_read_spec_raw <- function(spec_path) {
  if (grepl("\\.csv$", spec_path, ignore.case = TRUE)) {
    n_col <- max(count.fields(spec_path, sep = ",", quote = "\"",
                              blank.lines.skip = FALSE), na.rm = TRUE)
    sp <- fread(spec_path, header = FALSE, sep = ",", colClasses = "character",
                fill = TRUE, col.names = paste0("V", seq_len(n_col)))
  } else {
    sp <- as.data.table(read_excel(spec_path, col_names = FALSE, col_types = "text",
                                   .name_repair = "minimal"))
    setnames(sp, paste0("V", seq_along(sp)))
  }
  sp[, V1 := trimws(V1)]
  sp[]
}

# Pull one section out of a spec file as a table with its real column names.
#   header_text: a column name found only in that section's header row
#                (e.g. "HR Id" for tags, "Release Label" for release sites)
#   codes:       row codes to keep (e.g. "<300>" = included tags). If NULL,
#                takes the rows straight after the header row, stopping at
#                the first row whose 2nd column isn't a whole number. Release
#                rows use different codes in different files, so this finds
#                them without needing to know the code.
.rm_spec_section <- function(sp, header_text, codes = NULL) {
  h <- which(apply(sp, 1, function(r) header_text %in% trimws(r)))[1]
  if (is.na(h)) stop("Could not find a header row containing '", header_text, "'.", call. = FALSE)
  hdr <- trimws(as.character(unlist(sp[h])))
  
  if (is.null(codes)) {
    nxt  <- (h + 1):nrow(sp)
    ok   <- grepl("^[0-9]+$", trimws(sp$V2[nxt]))
    rows <- sp[nxt[seq_len(which(!ok)[1] - 1)]]
  } else {
    rows <- sp[V1 %in% codes]
  }
  
  # Keep named columns only (drop the code column and blank headers)
  keep <- !is.na(hdr) & hdr != ""
  keep[1] <- FALSE
  out <- rows[, which(keep), with = FALSE]
  setnames(out, make.unique(hdr[keep]))
  out[]
}

# ---- Shared final step: add station details + standard column order -------

.rm_finish_residency <- function(ev, inputs) {
  
  if (!is.null(inputs)) {
    # Station details from the receivers sheet, matched by receiver serial
    loc <- inputs$receivers[, .(receiver_sn, station, station_label,
                                river_km, latitude, longitude)]
    ev <- loc[ev, on = "receiver_sn"]

    # Release site and distance from it (each release batch has its own 0)
    rel <- inputs$tags[inputs$releases, on = "release_site",
                       .(tag_id, release_site, release_km = i.river_km)]
    ev <- rel[ev, on = "tag_id"]
    ev[, dist_from_release_km := river_km - release_km]
    ev[, release_km := NULL]
  } else {
    # No inputs sheet (external file): the file gave the station details;
    # the station code doubles as its label. Release info is only there if
    # read_residency_external() was given the spec file.
    setnames(ev, "location", "station")
    ev[, station_label := station]
    if (!"release_site" %in% names(ev)) {
      ev[, `:=`(release_site = NA_character_, dist_from_release_km = NA_real_)]
    }
  }
  
  # External residency files have no false-event flag
  if (!"false_event" %in% names(ev)) ev[, false_event := NA]
  if (!"predated" %in% names(ev))    ev[, predated := FALSE]   # e.g. external files
  
  setorder(ev, tag_id, event_start)
  ev[, event_id := seq_len(.N), by = tag_id]
  ev[, duration_min := round(as.numeric(difftime(event_end, event_start, units = "mins")), 2)]
  
  # ---- Residency columns (the standard every route returns) ----
  cols <- c("tag_id", "release_site", "event_id", "station", "station_label", "receiver_sn",
            "river_km", "dist_from_release_km", "latitude", "longitude",
            "event_start", "event_end", "duration_min", "n_detections", "false_event", "predated")
  setcolorder(ev, cols)
  ev[, ..cols][]
}

#' Group mobile detections into events, the same way build_residency() does
#' for fixed receivers: per fish, per mobile pass, before/after predation, a
#' new event starts when that pass hasn't heard the fish for more than gap_s.
#' @param mobile          mobile detections (from mobile_river_km.R): tag_id,
#'                        release_site, predated, track, pass, receiver_sn, time,
#'                        river_km, position_flag
#' @param gap_s           seconds of silence that start a new event
#' @param min_detections  events with fewer detections are flagged false
#' @return one row per mobile event: river_km = median of its detections;
#'         position_flag = any doubtful-position flags in the event (NA if none)
build_mobile_events <- function(mobile, gap_s = 3600, min_detections = 2) {
  m <- copy(as.data.table(mobile))
  setorder(m, tag_id, track, pass, receiver_sn, predated, time)
  
  # new event when this pass hasn't heard the fish for more than gap_s
  m[, t := as.numeric(time)]
  m[, ev := cumsum(is.na(shift(t)) | (t - shift(t)) > gap_s),
    by = .(tag_id, track, pass, receiver_sn, predated)]
  
  out <- m[, .(release_site  = release_site[1],
               event_start   = min(time),
               event_end     = max(time),
               n_detections  = .N,
               river_km      = round(median(river_km), 3),
               position_flag = if (all(is.na(position_flag))) NA_character_
               else paste(unique(na.omit(position_flag)), collapse = "; ")),
           by = .(tag_id, track, pass, receiver_sn, predated, ev)]
  out[, ev := NULL]
  out[, false_event := n_detections < min_detections]
  setorder(out, tag_id, event_start)
  
  message("build_mobile_events: ", nrow(out), " events from ", nrow(m), " detections (",
          sum(out$false_event), " flagged false, ", sum(!is.na(out$position_flag)), " with doubtful positions)")
  out[]
}

# ---- 4. Build and Plot Rivermall  ------------------------------------

#' Rivermall plot for one fish: river km (x) vs time (y).
#' One marker per event at its first detection, joined in time order.
#' Markers: triangle = only event at that receiver, circle = first,
#' small circle = middle, square = last. Possibly false events
#' (false_event = TRUE) get a large open grey ring around their marker.
#' Every receiver is drawn as a small black dot along the bottom.
#'
#' @param residency    residency table (times in UTC)
#' @param tag          tag_id to plot, e.g. "2641-18"
#' @param receivers    receivers table (station, river_km); NULL = stations in residency
#' @param colours      named station colours; NULL = .rm_station_colours(receivers)
#' @param tags,        inputs$tags – for the release point (black asterisk); NULL = no release point
#' @param releases     inputs$releases - for the release point (black asterisk); NULL = no release point
#' @param local_tz     time zone for the y axis, e.g. "America/Halifax"
#' @param y_range      "fish" = zoomed to this fish; "study" = study_start to study_end
#' @param study_start,study_end  POSIXct, needed when y_range = "study"
#' @param circle_false TRUE = grey ring around possibly false events
#' @param by_station   TRUE = merge receiver events into one event per station visit
#' @param gap_s        gap used to build the events (only used when by_station = TRUE)
#' @param line_colour  colour of the track line
#' @return a ggplot
plot_rivermall_fish <- function(residency, tag, receivers = NULL,
                                colours  = NULL,
                                tags     = NULL, releases = NULL,
                                local_tz = "UTC",
                                y_range  = c("fish", "study"),
                                study_start = NULL, study_end = NULL,
                                circle_false = TRUE,
                                by_station   = FALSE, gap_s = 3600,
                                line_colour  = INN_COLORS["bright_orange"],
                                mobile = NULL, mobile_colour = "#F6222E",
                                extra_times = NULL) {
  y_range <- match.arg(y_range)
  if (is.null(receivers)) receivers <- unique(residency[, .(station, river_km)])
  # with mobile data, the mobile colour is taken out of the receiver colours
  if (is.null(colours))   colours   <- .rm_station_colours(receivers, avoid = if (!is.null(mobile)) mobile_colour)  
  
  # Receiver events as built, or merged into one event per station visit
  fish <- residency[tag_id == tag]
  if (by_station) fish <- .rm_condense_by_station(fish, gap_s)
  # Own-ID events get first / middle / last / only markers (counted among
  # own-ID events only); every event on the predation ID gets "pred" (triangle)
  if (!"predated" %in% names(fish)) fish[, predated := FALSE]   # e.g. external files
  ev <- rbind(.rm_event_markers(fish[predated == FALSE], by = if (by_station) "station" else "receiver_sn"),
              copy(fish[predated == TRUE])[, marker := "pred"])
  setorder(ev, event_start)
  if (nrow(ev) == 0) stop("No events for tag ", tag, call. = FALSE)
  
  # Fixed list of legend entries, so the legend always shows all of them
  lv <- c("release", "only", "first", "middle", "last", "pred", "trigger", "false", "mobile")
  ev[, marker := factor(marker, levels = lv)]
  fa <- ev[false_event == TRUE]
  fa[, marker := factor("false", levels = lv)]
  
  # Release point (black asterisk): needs this fish's release_time (tags sheet)
  # and its release site's river_km (releases sheet). Skipped if either is
  # missing, or if the release time is before study_start (e.g. a 1900 placeholder).
  rel <- NULL
  if (!is.null(tags) && !is.null(releases)) {
    rt <- tags[tag_id == tag, release_time][1]
    rk <- releases[release_site == ev$release_site[1], river_km][1]
    if (length(rt) == 1 && !is.na(rt) && length(rk) == 1 && !is.na(rk) &&
        (is.null(study_start) || rt >= study_start)) {
      rel <- data.table(river_km = rk, event_start = rt, marker = factor("release", levels = lv))
    }
  }
  
  # Tag model (tags sheet, e.g. V3-1x or V3D-1x) for the subtitle; NA if not given
  model <- if (!is.null(tags) && "tag_model" %in% names(tags)) tags[tag_id == tag, tag_model][1] else NA
  
  # Mobile events for this fish (from build_mobile_events): red diamonds, joined
  # into the track line. Grey ring if possibly false OR the position is doubtful.
  mob <- NULL
  if (!is.null(mobile)) {
    mob <- mobile[tag_id == tag]
    if (nrow(mob) == 0) mob <- NULL else mob[, marker := factor("mobile", levels = lv)]
  }
  mfa <- if (is.null(mob)) NULL else mob[false_event == TRUE | !is.na(position_flag)]
  if (!is.null(mfa)) mfa[, marker := factor("false", levels = lv)]
  
  # Predation trigger (black triangle): the fish's first event on its predation
  # ID, fixed or mobile
  pred_ev <- rbind(ev[predated == TRUE, .(river_km, event_start, mobile = FALSE)],
                   if (!is.null(mob)) mob[predated == TRUE, .(river_km, event_start, mobile = TRUE)])
  trig <- NULL
  if (nrow(pred_ev) > 0) {
    trig <- pred_ev[which.min(event_start)]
    trig[, marker := factor("trigger", levels = lv)]
  }
  
  # y limits: this fish's own release + events (padded), or the whole study
  if (y_range == "study") {
    if (is.null(study_start) || is.null(study_end)) {
      stop("y_range = 'study' needs study_start and study_end.", call. = FALSE)
    }
    y_lim <- c(study_start, study_end)
  } else {
    times <- ev$event_start
    if (!is.null(rel)) times <- c(rel$event_start, times)   # include the release time
    if (!is.null(mob)) times <- c(times, mob$event_start)   # and mobile events
    if (!is.null(extra_times)) times <- c(times, extra_times)   # e.g. events drawn on top by the review app
    pad   <- max(0.04 * as.numeric(difftime(max(times), min(times), units = "secs")), 1800)
    y_lim <- c(min(times) - pad, max(times) + pad / 2)
  }
  
  # Track line runs from the release point (if known) through every event,
  # fixed and mobile, in time order. A segment is a black dashed line when BOTH
  # its ends are on the predation ID; otherwise it's the normal track colour.
  path <- ev[, .(river_km, event_start, predated)]
  if (!is.null(rel)) path <- rbind(rel[, .(river_km, event_start, predated = FALSE)], path)
  if (!is.null(mob)) path <- rbind(path, mob[, .(river_km, event_start, predated)])
  setorder(path, event_start)
  seg <- path[, .(x = shift(river_km), y = shift(event_start), xend = river_km, yend = event_start,
                  predated = predated & shift(predated))][-1]
  
  # Legend lists only the stations this fish visited, upstream to downstream.
  # Shows "R17 - DB Entrance" when a station has its own label.
  used <- unique(ev[, .(station, station_label, river_km)], by = "station")[order(river_km)]
  used[, lab := fifelse(station_label == station, station, paste0(station, " - ", station_label))]
  
  # Marker legend: what each entry looks like (named by marker type)
  shape_lab <- c(release = "Release", only = "Only event at receiver", first = "First event at receiver",
                 middle = "Other event", last = "Last event at receiver",
                 pred = "Event on predation ID", trigger = "Predation trigger",
                 false = "Possible false event", mobile = "Mobile detection")
  key_fill   <- c(release = NA,      only = "grey80", first = "grey80", middle = "grey80", last = "grey80", pred = "grey80", trigger = "black", false = NA, mobile = unname(mobile_colour))
  key_colour <- c(release = "black", only = "grey20", first = "grey20", middle = "grey20", last = "grey20", pred = "grey20", trigger = "black", false = "grey55", mobile = "black")
  key_size   <- c(release = 3.5,     only = 3,        first = 3,        middle = 1.8,      last = 3,        pred = 3, trigger = 3.5,     false = 5.5, mobile = 3.2)
  key_stroke <- c(release = 1.2,     only = 0.4,      first = 0.4,      middle = 0.4,      last = 0.4,      pred = 0.4, trigger = 0.4,     false = 0.8, mobile = 0.5)
  keep <- lv
  if (is.null(rel))  keep <- setdiff(keep, "release")   # no release point -> no legend entry
  keep <- setdiff(keep, "pred")   # predation-ID triangles: never in the legend (the trigger entry explains them)
  if (is.null(trig)) keep <- setdiff(keep, "trigger")   # not predated -> no legend entry
  if (is.null(mob))  keep <- setdiff(keep, "mobile")    # no mobile events -> no legend entry
  if (!circle_false) keep <- setdiff(keep, "false")     # rings off -> no legend entry
  
  ggplot() +
    # every receiver as a small black dot along the bottom
    geom_point(data = receivers, aes(x = river_km, y = y_lim[1]), colour = "black", size = 0.8) +
    # track line: normal colour, dashed black between predation-ID events
    { if (any(!seg$predated)) geom_segment(data = seg[predated == FALSE], aes(x, y, xend = xend, yend = yend),
                                           colour = line_colour, linewidth = 0.6) } +
    { if (any(seg$predated))  geom_segment(data = seg[predated == TRUE],  aes(x, y, xend = xend, yend = yend),
                                           colour = "black", linewidth = 0.6, linetype = "dashed") } +
    # every event, real or possibly false; show.legend keeps unused types in the legend
    geom_point(data = ev, aes(river_km, event_start, fill = station, shape = marker, size = marker),
               colour = "grey20", stroke = 0.4, show.legend = TRUE) +
    # possibly false events: large open grey ring around the marker
    { if (circle_false && nrow(fa) > 0)
      geom_point(data = fa, aes(river_km, event_start, shape = marker, size = marker),
                 colour = "grey55", stroke = 0.8, show.legend = FALSE) } +
    # mobile events: red diamonds; on the predation ID, a small black triangle inside
    { if (!is.null(mob))
      geom_point(data = mob, aes(river_km, event_start, shape = marker, size = marker),
                 fill = mobile_colour, colour = "black", stroke = 0.5, show.legend = FALSE) } +
    { if (!is.null(mob) && any(mob$predated))
      geom_point(data = mob[predated == TRUE], aes(river_km, event_start),
                 shape = 25, fill = "black", colour = "black", size = 1.3, show.legend = FALSE) } +
    # mobile events possibly false or with a doubtful position: grey ring
    { if (circle_false && !is.null(mfa) && nrow(mfa) > 0)
      geom_point(data = mfa, aes(river_km, event_start, shape = marker, size = marker),
                 colour = "grey55", stroke = 0.8, show.legend = FALSE) } +
    # (skipped when the trigger is a mobile event: its diamond already has the small black triangle)
    { if (!is.null(trig) && !trig$mobile)
      geom_point(data = trig, aes(river_km, event_start, shape = marker, size = marker),
                 fill = "black", colour = "black", stroke = 0.4, show.legend = FALSE) } +
    # release point: black asterisk
    { if (!is.null(rel))
      geom_point(data = rel, aes(river_km, event_start, shape = marker, size = marker),
                 colour = "black", stroke = 1.2, show.legend = FALSE) } +
    scale_shape_manual(values = c(release = 8, only = 24, first = 21, middle = 21, last = 22, pred = 25, trigger = 25, false = 1, mobile = 23),
                       breaks = keep, labels = unname(shape_lab[keep]), drop = FALSE, name = NULL) +
    scale_size_manual(values = key_size, drop = FALSE, guide = "none") +
    scale_fill_manual(values = colours, breaks = used$station,
                      labels = paste0(used$lab, " (", used$river_km, " km)"), name = "Receiver") +
    guides(shape = guide_legend(position = "top", ncol=4, override.aes = list(
      fill   = unname(key_fill[keep]),
      colour = unname(key_colour[keep]),
      size   = unname(key_size[keep]),
      stroke = unname(key_stroke[keep]))),
      # receivers down the right; a second column only if more than 30
      fill  = guide_legend(position = "right", ncol = ceiling(nrow(used) / 30),
                           override.aes = list(shape = 21, size = 3))) +
    # x axis: every receiver, plus the release site
    scale_x_continuous(limits = range(c(receivers$river_km, rel$river_km)) + c(-0.5, 0.5)) +
    scale_y_datetime(limits = y_lim, timezone = local_tz,
                     # always show the date: date + hour up to 3 days, date only beyond
                     date_labels = if (as.numeric(diff(range(y_lim)), units = "days") <= 3)
                       "%b %d %H:%M" else "%b %d") +
    labs(x = "River km", y = paste0("Time (", local_tz, ")"),
         title = tag,
         subtitle = sprintf("Released: %s%s%s  |  %d %s events (%d possibly false)",
                            ev$release_site[1],
                            if (!is.null(rel)) format(rel$event_start, " %b %d %H:%M", tz = local_tz) else "",
                            if (!is.na(model)) paste0("  |  ", model) else "",
                            nrow(ev) + NROW(mob), if (by_station) "station" else "receiver",
                            nrow(fa) + NROW(mfa))) +
    theme_custom +
    theme(legend.position = "right",
          legend.justification.right = "top",       # receiver legend starts at the top
          legend.justification.top   = "left",      # shape legend lines up on the left
          legend.key.height = unit(0.4, "cm"),      # tighter rows so ~30 receivers fit
          legend.text = element_text(size = 8))
}

#' One fixed colour per station, the same on every plot.
#' Up to 31 stations: Polychrome 36 (a palette built into R for many distinct
#' colours) minus greys and very pale shades. More than 31: evenly spaced hues,
#' one per station. Either way colours are handed out in river-km order,
#' stepping through the palette so similar shades sit far apart on the river.
#' @param receivers  receivers table (needs station, river_km)
#' @param avoid      colours to leave out of the palette (e.g. for mobile events); NULL = none
#' @return named vector: names = station, values = hex colour
.rm_station_colours <- function(receivers, avoid = NULL) {
  st <- unique(as.data.table(receivers)[, .(station, river_km)], by = "station")[order(river_km)]
  n  <- nrow(st)
  
  pc <- unname(palette.colors(36, "Polychrome 36")[-c(1, 2, 24, 28, 30)])
  pc <- pc[!toupper(pc) %in% toupper(avoid)]   # e.g. the mobile colour, so no receiver shares it
  if (n > length(pc)) pc <- hcl.colors(n, "Dark 3")
  
  # Step size that visits every colour once (no common factor with the count)
  gcd  <- function(a, b) if (b == 0) a else gcd(b, a %% b)
  step <- c(5, 7, 3, 11, 13, 1)[sapply(c(5, 7, 3, 11, 13, 1), gcd, b = length(pc)) == 1][1]
  
  setNames(pc[((seq_len(n) - 1) * step) %% length(pc) + 1], st$station)
}

#' Marker for each event, by its place among that fish's events at that station:
#'   "only" = only event there (triangle), "first" (circle),
#'   "middle" (small circle), "last" (square).
#' Possibly false events are included like any other (they get a grey ring on
#' the plot instead of a different marker).
#' @param ev  residency table (tag_id, station, event_start)
#' @param by  "station" or "receiver_sn": count first/last per station or per receiver
#' @return a copy of ev with a new column: marker
.rm_event_markers <- function(ev, by = "station") {
  ev <- copy(as.data.table(ev))
  setorder(ev, tag_id, event_start)
  ev[, `:=`(k = seq_len(.N), nk = .N), by = c("tag_id", by)]
  ev[, marker := fcase(nk == 1,  "only",
                       k == 1,   "first",
                       k == nk,  "last",
                       default = "middle")]
  ev[, c("k", "nk") := NULL]
  ev[]
}

#' Condense receiver-level events into station-level events (for plotting).
#' Events of the same fish at the same station are merged when they overlap or
#' are less than gap_s apart. A merged event is possibly false only if every
#' event in it was possibly false.
#' @param residency  residency table (one row per receiver event)
#' @param gap_s      same gap used to build the events (seconds)
#' @return residency table with one row per station event; receiver_sn lists
#'         the receivers involved, e.g. "710052, 710065"
.rm_condense_by_station <- function(residency, gap_s = 3600) {
  ev <- copy(as.data.table(residency))
  if (!"predated" %in% names(ev)) ev[, predated := FALSE]   # e.g. external files
  setorder(ev, tag_id, station, predated, event_start)
  ev[, `:=`(s = as.numeric(event_start), e = as.numeric(event_end))]
  # new group when this event starts more than gap_s after everything before it ended
  ev[, grp := cumsum(c(TRUE, s[-1] > cummax(e)[-.N] + gap_s)), by = .(tag_id, station, predated)]
  out <- ev[, .(release_site  = release_site[1],
                station_label = station_label[1],
                receiver_sn   = paste(sort(unique(receiver_sn)), collapse = ", "),
                river_km      = river_km[1],
                dist_from_release_km = dist_from_release_km[1],
                latitude      = latitude[1],
                longitude     = longitude[1],
                event_start   = min(event_start),
                event_end     = max(event_end),
                n_detections  = sum(n_detections),   # a transmission heard by 2 receivers counts twice
                false_event   = all(false_event)),
            by = .(tag_id, station, predated, grp)]
  out[, grp := NULL]
  setorder(out, tag_id, event_start)
  out[, event_id := seq_len(.N), by = tag_id]
  out[, duration_min := round(as.numeric(difftime(event_end, event_start, units = "mins")), 2)]
  setcolorder(out, names(residency))
  out[]
}



