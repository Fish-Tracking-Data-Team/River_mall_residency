# ============================================================================
# review_app.R – Shiny app to review rivermall plots (one fish at a time)
# ----------------------------------------------------------------------------
# Needs: shiny, data.table, ggplot2 + residency_functions.R and the shared
# TelemetryHelpeR Functions.R (source both before this file).
# Run from the RivermallPlots R project, e.g.
# ============================================================================

library(shiny)
library(bslib)  

# ---- Look of the app: Innovasea colours + Manrope font ----
.RA_THEME <- bs_theme(
  version   = 5,
  primary   = "#00393f",   # sea blue
  secondary = "#0086a5",   # blue
  info      = "#23becc",   # teal
  base_font    = font_collection(font_google("Manrope", local = FALSE), "Arial", "sans-serif"),
  heading_font = font_collection(font_google("Manrope", local = FALSE), "Arial", "sans-serif"),
  "border-radius" = "8px"
) |>
  bs_add_rules("
    body        { background: #f3f6f6; }
    /* Header bar: title, run, reviewer, progress */
    .ra-header  { background: #00393f; color: #fff; padding: 14px 24px; margin: 0 -12px 16px;
                  display: flex; flex-wrap: wrap; align-items: flex-end; gap: 12px 24px; }
    .ra-eyebrow { color: #23becc; font-size: 12px; font-weight: 700; }
    .ra-title   { font-size: 20px; font-weight: 800; }
    .ra-header .form-group { margin: 0; }
    .ra-header label { color: #cfe7ea; font-size: 12px; font-weight: 600; margin-bottom: 2px; }
    .ra-header .form-control, .ra-header .selectize-input { border: 0; min-height: 36px; }
    .ra-progress { margin-left: auto; align-self: center; color: #cfe7ea; font-size: 13px; }
    /* Cards: white, rounded, no border */
    .well       { background: #fff; border: 0; border-radius: 10px; box-shadow: none; padding: 16px;
                  margin-bottom: 16px; }
    .ra-card-title { font-weight: 700; font-size: 16px; margin-bottom: 8px; }
    .btn        { padding: 6px 12px; font-size: 14px; font-weight: 600; line-height: 1.3;
                  border-radius: 6px; white-space: nowrap; }
    .btn-default:not(.btn-primary) { background: #fff; border: 1px solid rgba(0,57,63,.28); color: #00393f; }
    .btn-default:not(.btn-primary):hover { background: rgba(35,190,204,.15); }
    .btn-group > .btn { flex: 1 1 0; }
    .nav-pills .nav-link.active { background: #00393f; }
    hr { border-top: 1px solid rgba(0,57,63,.2); }
    /* Fish list */
    .ra-fish-list { max-height: 380px; overflow-y: auto; margin-bottom: 10px; }
    .ra-fish    { display: flex; justify-content: space-between; align-items: center; padding: 6px 10px;
                  border-radius: 6px; font-size: 14px; cursor: pointer; }
    .ra-fish:hover { background: rgba(35,190,204,.10); }
    .ra-fish-on { background: rgba(35,190,204,.20); font-weight: 700; }
    .ra-badge   { font-size: 12px; font-weight: 700; }
    .ra-filters .form-group { margin-bottom: 2px; }
    .ra-filters .checkbox { font-size: 14px; }
    /* Workflow panels under the plot */
    .ra-step { min-height: 380px; }
    .ra-step .form-group { margin-bottom: 8px; }
    .ra-step-title { font-weight: 800; color: #00393f; font-size: 16px; margin-bottom: 6px; }
    .ra-step-text  { font-size: 14px; min-height: 42px; margin-bottom: 8px; }
    .ra-step .btn-group { margin-bottom: 8px; }
    /* Decision chips: the current decision is filled */
    .ra-chips   { display: flex; gap: 6px; margin-bottom: 8px; }
    .btn.chip   { flex: 1 1 0; border-radius: 999px; font-size: 13px; font-weight: 700; }
    .btn.chip.chip-on { background: #00393f; color: #fff; border-color: #00393f; }
    /* Events table */
    table.shiny-table { width: 100%; }
    table.shiny-table th { font-size: 12px; color: #4a5a5c; font-weight: 700;
                           border-bottom: 1px solid rgba(0,57,63,.28); }
    table.shiny-table td { font-size: 14px; border-bottom: 1px solid rgba(0,57,63,.14); }
    table.shiny-table th, table.shiny-table td { white-space: nowrap; }
    table.shiny-table tr:has(.ra-sel) td { background: rgba(253,185,19,.18); font-weight: 700; }
    .ra-muted { color: #4a5a5c; }
    /* Summary tab */
    .ra-sum-actions { display: flex; justify-content: flex-end; align-items: flex-end; gap: 12px; flex-wrap: wrap;
                      margin-bottom: 16px; }
    .ra-sum-actions .form-group { margin: 0; }
    .ra-sum-actions label { font-size: 13px; white-space: nowrap; }
    .ra-tiles   { display: grid; grid-template-columns: repeat(auto-fit, minmax(150px, 1fr)); gap: 16px; margin-bottom: 16px; }
    .ra-tile    { background: #fff; border-radius: 10px; padding: 14px 16px; border-top: 4px solid #00393f; }
    .ra-tile b  { display: block; font-size: 28px; font-weight: 800; line-height: 1.1; }
    .ra-tile span { font-size: 13px; color: #4a5a5c; font-weight: 600; }
    .ra-fbar    { margin-bottom: 14px; }
    .ra-fbar-lab { font-size: 14px; font-weight: 700; margin-bottom: 4px; }
    .ra-stack   { display: flex; height: 32px; gap: 2px; }
    .ra-stack i { display: grid; place-items: center; font-style: normal; font-weight: 800; font-size: 13px;
                  color: #fff; min-width: 22px; }
    .ra-stack i:first-child { border-radius: 4px 0 0 4px; }
    .ra-stack i:last-child  { border-radius: 0 4px 4px 0; }
    .ra-leg     { display: flex; flex-wrap: wrap; gap: 4px 18px; font-size: 14px; margin: 4px 0 14px; }
    .ra-leg i   { width: 12px; height: 12px; border-radius: 3px; display: inline-block; margin-right: 6px; vertical-align: -1px; }
    .ra-eq      { min-height: 300px; }
    .ra-sum-head { display: flex; justify-content: space-between; align-items: flex-start; flex-wrap: wrap; gap: 8px; }
    .ra-sum-head .form-group { margin: 0; }
    .ra-reach   { width: 100%; border-collapse: collapse; font-size: 14px; }
    .ra-reach th { font-size: 12px; color: #4a5a5c; font-weight: 700; text-align: left; padding: 6px 10px;
                   border-bottom: 1px solid rgba(0,57,63,.28); }
    .ra-reach td { padding: 6px 10px; border-bottom: 1px solid rgba(0,57,63,.14); white-space: nowrap; }
    .ra-reach td.bar { width: 45%; }
    .ra-reach td.bar i { display: block; height: 16px; background: #257de0; border-radius: 0 4px 4px 0; min-width: 2px; }
    .ra-reach td.bar i.orig { background: #c9d4d4; height: 8px; margin-bottom: 2px; }
    .ra-reach td.bar i.revd { height: 8px; }
    .ra-reach tr.ra-click { cursor: pointer; }
    .ra-reach tr.ra-click:hover td { background: rgba(35,190,204,.10); }
    .ra-down { color: #9a4a00; font-weight: 700; }
    .ra-up   { color: #00564c; font-weight: 700; }
    .ra-reach td.bar i.run-a { background: #00393f; height: 8px; margin-bottom: 2px; }
    .ra-reach td.bar i.run-b { background: #23becc; height: 8px; }
    .ra-sub  { font-weight: 700; font-size: 15px; margin: 16px 0 6px; }
  ")
#' Read everything the app needs for one run (nothing is changed on disk)
#' @param project_dir  project folder, e.g. "Russian_River_Sonoma_2026"
#' @param run_name     run folder name in <project_dir>/Output/
#' @return list: settings (one-row data.table), residency, inputs, mobile
#'         (mobile events, or NULL if the project has no mobile file)
.ra_load_run <- function(project_dir, run_name) {
  run_dir <- file.path(project_dir, "Output", run_name)
  
  # Settings saved by the run script (one row); times are local clock times
  settings <- fread(file.path(run_dir, "settings.csv"), colClasses = "character")
  tz       <- settings$local_tz
  settings[study_start == "", study_start := NA]      # e.g. runs read from a file
  settings[study_end   == "", study_end   := NA]
  settings[, `:=`(study_start = as.POSIXct(study_start, tz = tz),
                  study_end   = as.POSIXct(study_end,   tz = tz),
                  gap_s          = as.numeric(gap_s),
                  min_detections = as.numeric(min_detections))]
  
  # Residency (UTC) and the inputs workbook
  residency <- readRDS(file.path(run_dir, "residency.rds"))
  inputs    <- read_rivermall_inputs(file.path(project_dir, "rivermall_inputs.xlsx"), tz = tz)
  
  # Mobile events, grouped with the run's own settings (if the project has any)
  mobile_file <- file.path(project_dir, "Data_Processed", "mobile_detections_rkm.rds")
  mobile <- NULL
  if (file.exists(mobile_file)) {
    mobile <- build_mobile_events(readRDS(mobile_file), gap_s = settings$gap_s,
                                  min_detections = settings$min_detections)
  }
  
  list(settings = settings, residency = residency, inputs = inputs, mobile = mobile)
}

#' One fish's events (fixed receivers + mobile) as one table, in time order
#' @param run  list from .ra_load_run()
#' @param tag  tag_id
#' @return data.table: the key columns (source, receiver_sn, event_start in UTC)
#'         that review decisions will be attached to, plus display columns, and
#'         visit = which station visit (point on the station plot) each row is in
.ra_fish_events <- function(run, tag, gap_s = run$settings$gap_s) {
  fixed <- run$residency[tag_id == tag,
                         .(source = "Fixed", station, receiver_sn, river_km, event_start, event_end,
                           duration_min, n_detections, predated, false_event,
                           position_flag = NA_character_)]
  # Station visits: same grouping as .rm_condense_by_station() (same station,
  # own vs predation ID, starts no more than gap_s after the visit so far ended)
  setorder(fixed, station, predated, event_start)
  fixed[, visit := paste(station, predated,
                         cumsum(c(TRUE, as.numeric(event_start)[-1] >
                                    cummax(as.numeric(event_end))[-.N] + gap_s))),
        by = .(station, predated)]
  mob <- NULL
  if (!is.null(run$mobile)) {
    mob <- run$mobile[tag_id == tag,
                      .(source = "Mobile", station = paste0("Mobile ", track, " / ", pass), receiver_sn,
                        river_km, event_start, event_end,
                        duration_min = round(as.numeric(difftime(event_end, event_start, units = "mins")), 1),
                        n_detections, predated, false_event, position_flag)]
    mob[, visit := paste("Mobile", seq_len(.N))]       # each mobile event is its own point
  }
  ev <- rbind(fixed, mob)
  setorder(ev, event_start)
  ev[]
}

#' Which events a click on the plot points at
#' @param ev          events from .ra_fish_events()
#' @param click       input$plot_click (river km on x, time in seconds on y)
#' @param by_station  TRUE = the plot shows station visits: return all rows of the visit
#' @param max_dist    how near the click must be, as a share of the plot's width/height
#' @return row numbers of ev (empty if nothing is near enough)
.ra_clicked_rows <- function(ev, click, by_station, max_dist = 0.03) {
  if (is.null(click) || nrow(ev) == 0) return(integer(0))
  pts <- if (by_station) {
    ev[, .(river_km = river_km[1], t = min(as.numeric(event_start))), by = visit]
  } else {
    ev[, .(visit = .I, river_km, t = as.numeric(event_start))]
  }
  # distance in "share of the plot" units, so km and time are comparable
  d    <- click$domain
  dist <- sqrt(((pts$river_km - click$x) / (d$right - d$left))^2 +
                 ((pts$t        - click$y) / (d$top   - d$bottom))^2)
  if (min(dist) > max_dist) return(integer(0))
  hit <- pts$visit[which.min(dist)]
  if (by_station) which(ev$visit == hit) else hit
}

#' Step the selection to the previous/next point on the plot (time order)
#' @param ev          events from .ra_fish_events()
#' @param selected    currently selected rows of ev
#' @param by_station  TRUE = points are station visits
#' @param by          -1 = previous, +1 = next
#' @return row numbers of ev for the new point
.ra_step_rows <- function(ev, selected, by_station, by) {
  if (nrow(ev) == 0) return(integer(0))
  pts <- if (by_station) {
    ev[, .(t = min(as.numeric(event_start))), by = visit][order(t)]
  } else {
    ev[, .(visit = .I, t = as.numeric(event_start))][order(t)]
  }
  cur <- if (length(selected) == 0) NA else
    if (by_station) match(ev$visit[selected[1]], pts$visit) else match(selected[1], pts$visit)
  i <- if (is.na(cur)) (if (by > 0) 1 else nrow(pts)) else min(max(cur + by, 1), nrow(pts))
  hit <- pts$visit[i]
  if (by_station) which(ev$visit == hit) else hit
}

#' Row of evd that a reviewer set as the fate location ("Use selected event"), or NA
#' The latest "point" row in review_decisions.csv for this fish wins; "cleared" = none.
.ra_point_row <- function(evd, dec, tag) {
  p <- dec[tag_id == tag & type == "point"]
  if (nrow(p) == 0) return(NA_integer_)
  p <- p[.N]
  if (p$decision != "set") return(NA_integer_)
  which(evd$source == p$source & as.character(evd$receiver_sn) == p$receiver_sn &
          format(evd$event_start, "%Y-%m-%d %H:%M:%S", tz = "UTC") == p$event_start_utc)[1]
}

#' Display version of .ra_fish_events(): local times, readable columns
#' @param selected  row numbers to mark as selected
#' @param colours   named station colours (as on the plot); mobile rows get mobile_colour
#' @return a table whose Station cells hold HTML (a coloured dot), so show it with
#'         renderTable(..., sanitize.text.function = identity); free text is escaped
.ra_events_display <- function(ev, tz, selected = integer(0), colours = NULL,
                               mobile_colour = "#F6222E", fate_row = NA) {
  dot <- ifelse(ev$source == "Mobile", mobile_colour,
                if (is.null(colours)) "grey" else unname(colours[ev$station]))
  dec_col <- c(real = "#00564c", false = "#00393f", unsure = "#9a4a00")
  ev[, .(` ` = ifelse(seq_len(.N) %in% selected, '<span class="ra-sel">&#9654;</span>', ""),
         `Time (local)` = format(event_start, "%b %d %H:%M", tz = tz),
         Station        = sprintf('<span style="color:%s;font-size:1.3em">&#9679;</span> %s',
                                  dot, htmltools::htmlEscape(station)),
         Receiver       = receiver_sn,
         km             = sprintf("%.1f", river_km),
         Detections     = n_detections,
         `Duration (min)` = sprintf("%.0f", duration_min),
         ID             = ifelse(predated, "Predation", "Own"),
         Flag           = sprintf('<span class="ra-muted">%s%s</span>',
                                  ifelse(recheck & event_decision == "",
                                         '<b style="color:#9a4a00">Re-check</b> ', ""),
                                  trimws(paste(ifelse(false_event, "Possibly false", ""),
                                               ifelse(is.na(position_flag), "", paste0("(", position_flag, ")"))))),
         Suggested      = ifelse(suggest == "" | event_decision != "", "",
                                 sprintf('<span title="%s" style="color:#0086a5;font-weight:700">%s?</span>',
                                         htmltools::htmlEscape(suggest_why), tools::toTitleCase(suggest))),
         Decision       = ifelse(event_decision == "", '<span class="ra-muted">&ndash;</span>',
                                 sprintf('<span style="color:%s;font-weight:700">%s &middot; %s</span>',
                                         dec_col[event_decision],
                                         tools::toTitleCase(event_decision),
                                         htmltools::htmlEscape(event_reviewer))),
         `Fate location` = ifelse(seq_len(.N) %in% fate_row, "&#9679;", ""),
         Note           = htmltools::htmlEscape(event_note))]
}

# ---- Review decisions (saved in the run folder; one new row per change) ----

# Columns of review_decisions.csv, in order
.RA_DECISION_COLS <- c("tag_id", "source", "receiver_sn", "event_start_utc", "event_start_local",
                       "type", "decision", "note", "reviewer", "decided_at")

#' Read review_decisions.csv (an empty table if there isn't one yet)
.ra_read_decisions <- function(run_dir) {
  f <- file.path(run_dir, "review_decisions.csv")
  if (!file.exists(f)) {
    return(setnames(data.table(matrix(character(0), 0, length(.RA_DECISION_COLS))), .RA_DECISION_COLS))
  }
  fread(f, colClasses = "character", na.strings = NULL)   # all text; "" stays ""
}

#' Add decisions to review_decisions.csv (never changes rows already there)
#' @param ev        the event rows being decided (from .ra_fish_events())
#' @param tag       tag_id
#' @param type      "event" (possibly false?) or "predation" (is this the trigger?)
#' @param decision  "real" / "false" / "unsure" (event) or "true" / "false" / "unsure" (predation)
#' @param tz        local time zone (for the readable event_start_local column)
.ra_add_decisions <- function(run_dir, ev, tag, type, decision, note = "", reviewer = "", tz = "UTC") {
  new <- ev[, .(tag_id            = tag,
                source,
                receiver_sn       = as.character(receiver_sn),
                event_start_utc   = format(event_start, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                event_start_local = format(event_start, "%Y-%m-%d %H:%M",    tz = tz),
                type              = type,
                decision          = decision,
                note              = note,
                reviewer          = reviewer,
                decided_at        = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"))]
  f <- file.path(run_dir, "review_decisions.csv")
  fwrite(new, f, append = file.exists(f))   # header only when the file is new
  invisible(new)
}

#' Latest decision per event and type (later rows replace earlier ones)
.ra_latest_decisions <- function(dec) {
  if (nrow(dec) == 0) return(dec)
  dec <- copy(dec)[, row := .I]
  dec <- dec[order(row)][, .SD[.N], by = .(tag_id, source, receiver_sn, event_start_utc, type)]
  dec[, row := NULL][]
}

#' Add the latest decisions to a fish's events (from .ra_fish_events())
#' @return ev with event_decision, event_note, event_reviewer and pred_decision
#'         columns ("" where nothing has been decided)
.ra_attach_decisions <- function(ev, latest, tag) {
  ev  <- copy(ev)[, .row := .I]          # remember the order, so rows still match `selected`
  ev[, event_start_utc := format(event_start, "%Y-%m-%d %H:%M:%S", tz = "UTC")]
  ev[, receiver_sn := as.character(receiver_sn)]
  dec <- latest[tag_id == tag]
  e <- dec[type == "event",     .(source, receiver_sn, event_start_utc,
                                  event_decision = decision, event_note = note, event_reviewer = reviewer)]
  p <- dec[type == "predation", .(source, receiver_sn, event_start_utc, pred_decision = decision)]
  ev <- e[ev, on = .(source, receiver_sn, event_start_utc)]
  ev <- p[ev, on = .(source, receiver_sn, event_start_utc)]
  for (col in c("event_decision", "event_note", "event_reviewer", "pred_decision")) {
    set(ev, which(is.na(ev[[col]])), col, "")
  }
  setorder(ev, .row)
  ev[, .row := NULL][]
}

#' Apply the latest event decisions to one fish's data, for the plot
#' @param run  list from .ra_load_run()
#' @param tag  tag_id
#' @param evd  the fish's events with decisions (.ra_attach_decisions())
#' @return list: residency and mobile rows for this fish with "real" events no
#'         longer flagged and "false" events taken out, plus removed = the
#'         taken-out events (river_km, event_start) to draw as a faded ×
.ra_apply_decisions <- function(run, tag, evd) {
  dec <- evd[event_decision != "", .(source, receiver_sn, event_start, event_decision)]
  
  res <- copy(run$residency[tag_id == tag])[, receiver_sn := as.character(receiver_sn)]
  res <- dec[source == "Fixed", !"source"][res, on = .(receiver_sn, event_start)]
  res[event_decision %in% "real", false_event := FALSE]
  
  mob <- NULL
  if (!is.null(run$mobile)) {
    mob <- copy(run$mobile[tag_id == tag])[, receiver_sn := as.character(receiver_sn)]
    mob <- dec[source == "Mobile", !"source"][mob, on = .(receiver_sn, event_start)]
    mob[event_decision %in% "real", `:=`(false_event = FALSE, position_flag = NA_character_)]
  }
  
  removed <- rbind(res[event_decision %in% "false", .(river_km, event_start)],
                   if (!is.null(mob)) mob[event_decision %in% "false", .(river_km, event_start)])
  res <- res[!event_decision %in% "false"][, event_decision := NULL]
  setcolorder(res, names(run$residency))
  if (!is.null(mob)) mob <- mob[!event_decision %in% "false"][, event_decision := NULL]
  list(residency = res, mobile = mob, removed = removed)
}

# ---- Fish-level review (fish_review.csv; one new row per change) ----

#' Read fish_review.csv (an empty table if there isn't one yet)
.ra_read_fish_review <- function(run_dir) {
  f <- file.path(run_dir, "fish_review.csv")
  if (!file.exists(f)) {
    return(data.table(tag_id = character(0), reviewed = character(0), fate = character(0),
                      fate_note = character(0), reviewer = character(0), updated_at = character(0)))
  }
  fr <- fread(f, colClasses = "character", na.strings = NULL)
  if (!"fate" %in% names(fr)) fr[, fate := ""]          # files saved before the fate column existed
  fr
}


.ra_add_fish_review <- function(run_dir, tag, reviewed, fate = "", fate_note = "", reviewer = "") {
  new <- data.table(tag_id = tag, reviewed = as.character(reviewed), fate = fate,
                    fate_note = fate_note, reviewer = reviewer,
                    updated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  # Old rows are kept as they are; the whole file is rewritten only so that every
  # row has the same columns (e.g. a file saved before "fate" existed)
  all <- rbind(.ra_read_fish_review(run_dir), new, use.names = TRUE, fill = TRUE)
  setcolorder(all, names(new))
  fwrite(all, file.path(run_dir, "fish_review.csv"))
  invisible(new)
}

# Fate choices (fish level)
.RA_FATES <- c("", "Alive / moved on", "Predated", "Dead - other/unknown cause", "Unknown")

# ---- Suggested decisions  ----

#'   P: predation-ID single detection on a fish with <= lone_pred
#'      predation-ID events in all (a lone ping: the tag did not switch)  -> "false"

# Settings for the rules (change here, or per project later)
.RA_SUGGEST <- list(jump_km = 5,    # single detection this far from the previous station -> False
                    gap_h   = 24,   # single detection this long from any other detection -> False
                    near_km = 1,    # within this distance ...
                    near_h  = 6,    # ... and this time of its neighbours -> leave as real
                    lone_pred = 2,  # a predation-ID ping on a fish with this many or fewer -> False
                    mobile_km = 2)  # mobile detection within this of the fish's path -> Real

#' A suggested decision for each undecided possibly-false event of one fish
#' Neighbours = the fish's own-ID fixed-receiver events not marked false.
#'   A: single detection, >= jump_km from the previous station           -> "false"
#'   B: single detection, >= gap_h from any other detection, and not back
#'      at the station it was last at                                     -> "false"
#'   C: 1-2 detections, < near_km and < near_h from its neighbours        -> "real"
#' @param evd  the fish's events with decisions (.ra_attach_decisions())
#' @return list(suggest = "false"/"real"/"", why = reason in words), one per row of evd
.ra_suggest <- function(evd, rules = .RA_SUGGEST) {
  n <- nrow(evd); sug <- character(n); why <- character(n)
  own <- which(!evd$predated & evd$source == "Fixed" & evd$event_decision != "false")
  hrs <- function(a, b) as.numeric(difftime(a, b, units = "hours"))
  for (i in which(evd$false_event & evd$event_decision == "")) {
    o  <- setdiff(own, i)
    pv <- o[evd$event_end[o] <= evd$event_start[i]]
    nx <- o[evd$event_start[o] >= evd$event_end[i]]
    p  <- if (length(pv)) pv[which.max(evd$event_end[pv])] else NA
    q  <- if (length(nx)) nx[which.min(evd$event_start[nx])] else NA
    jump <- if (!is.na(p)) abs(evd$river_km[i] - evd$river_km[p]) else NA
    gaps <- c(if (!is.na(p)) hrs(evd$event_start[i], evd$event_end[p]),
              if (!is.na(q)) hrs(evd$event_start[q], evd$event_end[i]))
    gap  <- if (length(gaps)) min(gaps) else NA
    same <- !is.na(p) && evd$station[p] == evd$station[i]
    gap_txt <- if (!is.na(gap) && gap >= 48) sprintf("%.0f days", gap / 24) else sprintf("%.0f h", gap)
    single <- evd$n_detections[i] == 1
    n_pred <- sum(evd$predated)
    if (single && evd$predated[i] && n_pred <= rules$lone_pred) {
      sug[i] <- "false"; why[i] <- sprintf("lone predation-ID ping (%d on this fish)", n_pred)
    } else if (evd$source[i] == "Mobile") {
      # M: mobile detections are usually accepted, above all when they sit on the
      # fish's path (between the stations before and after, or at the next one)
      km  <- evd$river_km[i]; tol <- rules$mobile_km
      kp  <- if (!is.na(p)) evd$river_km[p] else NA
      kq  <- if (!is.na(q)) evd$river_km[q] else NA
      between <- !is.na(kp) && !is.na(kq) && km >= min(kp, kq) - tol && km <= max(kp, kq) + tol
      at_next <- !is.na(kq) && abs(km - kq) <= tol
      if (at_next) {
        sug[i] <- "real"; why[i] <- sprintf("mobile detection at the next station (%s)", evd$station[q])
      } else if (between) {
        sug[i] <- "real"; why[i] <- "mobile detection on the fish's path between its stations"
      }                                                    # otherwise: no suggestion, your call
    } else if (single && !is.na(jump) && jump >= rules$jump_km) {      sug[i] <- "false"; why[i] <- sprintf("single detection, %.0f km from the previous station", jump)
    } else if (single && !is.na(gap) && gap >= rules$gap_h && !same) {
      sug[i] <- "false"; why[i] <- sprintf("single detection, %s from any other detection", gap_txt)
    } else if (evd$n_detections[i] <= 2 && (is.na(jump) || jump < rules$near_km) &&
               !is.na(gap) && gap < rules$near_h) {
      sug[i] <- "real"; why[i] <- "close in time and place to its other detections"
    }
  }
  list(suggest = sug, why = why)
}

#' Where/when a fish died or was eaten (Predated or Dead only)
#' 1. an event the reviewer chose ("Use selected event as fate location");
#' 2. Predated: the first real predation-ID event (the tag switched there);
#' 3. otherwise the last own-ID event not marked false.
#' @param point_row  from .ra_point_row() (NA = none chosen)
#' @return a row number of evd, or NA
.ra_fate_point <- function(evd, fate, point_row = NA_integer_) {
  if (!fate %in% c("Predated", "Dead - other/unknown cause")) return(NA_integer_)
  if (!is.na(point_row)) return(point_row)
  ord <- order(evd$event_start)
  real <- evd$event_decision[ord] != "false"
  if (fate == "Predated") {
    pred <- ord[evd$predated[ord] & real]
    if (length(pred) > 0) return(pred[1])
  }
  own <- ord[!evd$predated[ord] & real]
  if (length(own) > 0) own[length(own)] else NA_integer_
}

#' How the predation tag performed: worked out from step 1 (are the predation-ID
#' pings real?) and step 3 (fate). V3D tags only; nothing extra to choose.
.ra_trigger_outcome <- function(evd, fate, is_pred_tag) {
  if (!is_pred_tag || !fate %in% .RA_FATES[2:4]) return("")
  triggered <- any(evd$predated & evd$event_decision != "false")   # a real predation-ID detection
  if (fate == "Predated") {
    if (triggered) "Triggered correctly" else "Missed trigger (should have triggered)"
  } else {
    if (triggered) "False trigger (triggered, should not have)" else "Correctly did not trigger"
  }
}


#' Latest fish-level row for one fish (NULL if there is none)
.ra_latest_fish_review <- function(fr, tag) {
  x <- fr[tag_id == tag]
  if (nrow(x) == 0) NULL else x[.N]
}

# ---- Fish list: one status per fish ----

#' Review status of every fish, for the fish list and its filters (fast: one pass)
#' @param run  list from .ra_load_run(); dec = review_decisions.csv; fr = fish_review.csv
#' @return data.table: tag_id, reviewed, n_open (possibly false, undecided),
#'         n_unsure, v3d, own_after (undecided own-ID events after the first real
#'         predation-ID detection), label + colour for the list
.ra_fish_status <- function(run, dec, fr, recheck = NULL) {
  cols <- c("tag_id", "receiver_sn", "event_start", "predated", "false_event")
  ev <- run$residency[, ..cols][, source := "Fixed"]
  if (!is.null(run$mobile)) ev <- rbind(ev, run$mobile[, ..cols][, source := "Mobile"])
  ev[, `:=`(receiver_sn = as.character(receiver_sn),
            event_start_utc = format(event_start, "%Y-%m-%d %H:%M:%S", tz = "UTC"))]
  lat <- .ra_latest_decisions(dec)
  lat <- lat[type == "event", .(tag_id, source, receiver_sn, event_start_utc, decision)]
  ev  <- lat[ev, on = .(tag_id, source, receiver_sn, event_start_utc)]
  ev[is.na(decision), decision := ""]
  ev[, recheck := FALSE]
  if (!is.null(recheck) && nrow(recheck) > 0) {
    ev[recheck, on = .(tag_id, source, receiver_sn, event_start_utc), recheck := TRUE]
  }
  st <- ev[, {
    real_pred <- predated & decision != "false"
    t1 <- if (any(real_pred)) min(event_start[real_pred]) else NULL
    .(n_open    = sum(false_event & decision == ""),
      n_unsure  = sum(decision == "unsure"),
      n_recheck = sum(recheck & decision == ""),
      n_decided = sum(decision != ""),
      v3d       = any(predated),
      own_after = !is.null(t1) && any(!predated & event_start > t1 & decision == ""))
  }, by = tag_id]
  st <- st[data.table(tag_id = sort(unique(run$residency$tag_id))), on = "tag_id"]
  tags <- run$inputs$tags
  if ("pred_id" %in% names(tags)) st[tag_id %in% tags[!is.na(pred_id), tag_id], v3d := TRUE]
  last <- if (nrow(fr) > 0) fr[, .SD[.N], by = tag_id] else fr
  st[, reviewed := tag_id %in% last[reviewed == "TRUE", tag_id]]
  st[, started  := n_decided > 0 | tag_id %in% last$tag_id]
  st[, `:=`(label  = fifelse(n_recheck > 0, paste(n_recheck, "to re-check"),
                             fifelse(n_unsure > 0, paste(n_unsure, "unsure"),
                                     fifelse(reviewed, "Reviewed", fifelse(started, "In progress", "Not started")))),
            colour = fifelse(n_recheck > 0 | n_unsure > 0, "#9a4a00",
                             fifelse(reviewed, "#00564c", fifelse(started, "#00393f", "#4a5a5c"))))]
  st[]
}

# ---- Summary tab ----

#' One row per fish: release, tag, review state, fate, trigger outcome, and the
#' stations it reached (own-ID events not marked false, before a true trigger)
#' @param run  list from .ra_load_run()
#' @param dec  review_decisions.csv contents; fr = fish_review.csv contents
#' @return list(fish = per-fish table, arrivals = first/last time per fish x station,
#'              n_released = fish released per site)
.ra_summary_data <- function(run, dec, fr) {
  latest <- .ra_latest_decisions(dec)
  tags   <- run$inputs$tags
  rel    <- run$inputs$releases
  ids    <- sort(unique(run$residency$tag_id))
  per_fish <- lapply(ids, function(tg) {
    evd  <- .ra_attach_decisions(.ra_fish_events(run, tg), latest, tg)
    tinf <- tags[tag_id == tg]
    last <- .ra_latest_fish_review(fr, tg)
    fate <- if (is.null(last)) "" else last$fate
    v3d  <- any(evd$predated) || ("pred_id" %in% names(tinf) && !is.na(tinf$pred_id[1]))
    fp   <- .ra_fate_point(evd, fate, .ra_point_row(evd, dec, tg))
    # events that show where the fish itself went (before it was eaten)
    own  <- evd[!predated & event_decision != "false" & source == "Fixed"]
    if (fate == "Predated" && !is.na(fp)) own <- own[event_start <= evd$event_start[fp]]
    list(
      fish = data.table(
        tag_id = tg, release_site = tinf$release_site[1],
        tag_model = if ("tag_model" %in% names(tinf)) tinf$tag_model[1] else NA_character_,
        predation_tag = v3d,
        release_time = if ("release_time" %in% names(tinf)) tinf$release_time[1] else as.POSIXct(NA),
        reviewed = !is.null(last) && last$reviewed == "TRUE",
        fate = if (fate == "") "Not set" else fate,
        fate_station = if (is.na(fp)) NA_character_ else evd$station[fp],
        fate_km = if (is.na(fp)) NA_real_ else evd$river_km[fp],
        fate_time = if (is.na(fp)) as.POSIXct(NA) else evd$event_start[fp],
        tag_outcome = .ra_trigger_outcome(evd, fate, v3d),
        any_unsure = any(evd$event_decision == "unsure"),
        n_events = nrow(evd), n_real = sum(evd$event_decision == "real"),
        n_false = sum(evd$event_decision == "false"), n_unsure = sum(evd$event_decision == "unsure"),
        n_open_flags = sum(evd$false_event & evd$event_decision == "")),
      arrivals = if (nrow(own) == 0) NULL else
        own[, .(river_km = river_km[1], first = min(event_start), last = max(event_end)),
            by = station][, tag_id := tg]
    )
  })
  fish <- rbindlist(lapply(per_fish, `[[`, "fish"))
  arr  <- rbindlist(lapply(per_fish, `[[`, "arrivals"))
  arr  <- fish[, .(tag_id, release_site, release_time, fate)][arr, on = "tag_id"]
  arr  <- rel[, .(release_site, release_km = river_km)][arr, on = "release_site"]
  arr[, `:=`(days_from_release = as.numeric(difftime(first, release_time, units = "days")),
             hours_at_station  = as.numeric(difftime(last, first, units = "hours")))]
  list(fish = fish, arrivals = arr, n_released = tags[, .N, by = release_site])
}

#' The summary tables, from .ra_summary_data()
.ra_summary_tables <- function(sd, pause_h = 24) {
  f <- sd$fish; a <- sd$arrivals
  pct <- function(x, n) sprintf("%.0f%%", 100 * x / n)
  
  progress <- data.table(
    Item  = c("Fish in run", "Fish reviewed", "Fish with an unsure decision",
              "Events marked real", "Events marked false", "Events marked unsure",
              "Possibly false events still undecided"),
    Count = c(nrow(f), sum(f$reviewed), sum(f$any_unsure),
              sum(f$n_real), sum(f$n_false), sum(f$n_unsure), sum(f$n_open_flags)))
  
  fate <- dcast(f[, .N, by = .(release_site, tag_model, fate)],
                release_site + tag_model ~ fate, value.var = "N", fill = 0)
  
  v3d  <- f[predation_tag == TRUE & tag_outcome != ""]
  tagp <- v3d[, .(Fish = .N), by = .(Outcome = tag_outcome)][order(-Fish)]
  if (nrow(v3d) > 0) {
    n_missed  <- sum(v3d$tag_outcome == "Missed trigger (should have triggered)")
    n_falsetr <- sum(v3d$tag_outcome == "False trigger (triggered, should not have)")
    tagp <- rbind(tagp, data.table(
      Outcome = c("Missed-trigger rate", "False-trigger rate", "Malfunctions (missed + false)"),
      Fish    = c(pct(n_missed, nrow(v3d)), pct(n_falsetr, nrow(v3d)),
                  pct(n_missed + n_falsetr, nrow(v3d)))), fill = TRUE)
  }
  v3_pred <- f[predation_tag == FALSE & fate == "Predated", .N]
  
  reach <- a[, .(`Fish reached` = uniqueN(tag_id),
                 `Mean days from release`   = round(mean(days_from_release, na.rm = TRUE), 1),
                 `Median days from release` = round(median(days_from_release, na.rm = TRUE), 1)),
             by = .(release_site, station, river_km)]
  reach <- sd$n_released[reach, on = "release_site"]
  reach[, `% of released` := pct(`Fish reached`, N)][, N := NULL]
  setorder(reach, release_site, river_km)
  
  surv <- a[fate == "Alive / moved on", .SD[which.max(river_km)], by = tag_id]
  migr <- surv[, .(`Survivors` = .N,
                   `Median days to last station` = round(median(days_from_release, na.rm = TRUE), 1),
                   `Mean days to last station`   = round(mean(days_from_release, na.rm = TRUE), 1),
                   `Median km/day` = round(median((river_km - release_km) / pmax(days_from_release, 1/24),
                                                  na.rm = TRUE), 1)),
               by = release_site]
  
  pauses <- a[fate == "Alive / moved on",
              .(`Survivors detected here` = uniqueN(tag_id),
                `Median hours at station` = round(median(hours_at_station), 1),
                `Max hours` = round(max(hours_at_station), 1),
                `Stayed > pause` = sum(hours_at_station > pause_h)),
              by = .(release_site, station, river_km)][order(release_site, river_km)]
  setnames(pauses, "Stayed > pause", sprintf("Stayed > %d h", pause_h))
  
  list(progress = progress, fate = fate, tag_perf = tagp, v3_predated = v3_pred,
       reach = reach, migration = migr, pauses = pauses)
}

# ---- Reviewed outputs (phase 4) ----

#' Event table(s) with the review added (for residency_reviewed.csv / mobile_reviewed.csv)
#' @param ev      residency or mobile events (UTC times)
#' @param src     "Fixed" or "Mobile" (how the decisions are keyed)
#' @param latest  .ra_latest_decisions(); reviewed_ids = fish marked reviewed
#' @return ev + decision, note, reviewer, false_reviewed, review_status, local times
.ra_events_reviewed <- function(ev, src, latest, reviewed_ids, tz) {
  ev <- copy(ev)[, .row := .I]
  ev[, `:=`(receiver_sn = as.character(receiver_sn),
            event_start_utc = format(event_start, "%Y-%m-%d %H:%M:%S", tz = "UTC"))]
  d <- latest[type == "event" & source == src,
              .(tag_id, receiver_sn, event_start_utc, decision, note, reviewer)]
  ev <- d[ev, on = .(tag_id, receiver_sn, event_start_utc)]
  for (col in c("decision", "note", "reviewer")) set(ev, which(is.na(ev[[col]])), col, "")
  # Final "possibly false" flag: real -> FALSE, false -> TRUE, otherwise as built
  ev[, false_reviewed := fifelse(decision == "real", FALSE, fifelse(decision == "false", TRUE, false_event))]
  ev[, review_status := fifelse(decision != "", "decided",
                                fifelse(tag_id %in% reviewed_ids, "accepted", "not reviewed"))]
  ev[, `:=`(event_start_local = format(event_start, "%Y-%m-%d %H:%M:%S", tz = tz),
            event_end_local   = format(event_end,   "%Y-%m-%d %H:%M:%S", tz = tz))]
  setorder(ev, .row)
  ev[, c(".row", "event_start_utc") := NULL][]
}

#' Write the reviewed outputs for one run (nothing else is changed)
#' Files in <project_dir>/Output/<run_name>/reviewed/:
#'   residency_reviewed.csv  every fixed-receiver event + the review (false events are
#'                           kept and marked: filter decision != "false" to drop them)
#'   mobile_reviewed.csv     the same for mobile events (if the project has any)
#'   fish_reviewed.csv       one row per fish: fate, fate location/time, tag outcome,
#'                           reviewed, notes, event counts
#' @param project_dir  project folder, e.g. "Russian_River_Sonoma_2026"
#' @param run_name     run folder name in <project_dir>/Output/
#' @param run          optional: already loaded run (.ra_load_run()), to save time
#' @return the paths written (invisibly)
write_reviewed_outputs <- function(project_dir, run_name, run = NULL) {
  if (is.null(run)) run <- .ra_load_run(project_dir, run_name)
  run_dir <- file.path(project_dir, "Output", run_name)
  out     <- file.path(run_dir, "reviewed")
  dir.create(out, showWarnings = FALSE)
  tz  <- run$settings$local_tz
  dec <- .ra_read_decisions(run_dir)
  fr  <- .ra_read_fish_review(run_dir)
  latest <- .ra_latest_decisions(dec)
  last   <- if (nrow(fr) > 0) fr[, .SD[.N], by = tag_id] else fr
  reviewed_ids <- last[reviewed == "TRUE", tag_id]
  
  files <- file.path(out, "residency_reviewed.csv")
  fwrite(.ra_events_reviewed(run$residency, "Fixed", latest, reviewed_ids, tz), files)
  if (!is.null(run$mobile)) {
    f <- file.path(out, "mobile_reviewed.csv")
    fwrite(.ra_events_reviewed(run$mobile, "Mobile", latest, reviewed_ids, tz), f)
    files <- c(files, f)
  }
  
  # One row per fish (same numbers as the Summary tab) + the fish-level notes
  fish <- .ra_summary_data(run, dec, fr)$fish
  fish <- last[, .(tag_id, fate_note, reviewer, updated_at_utc = updated_at)][fish, on = "tag_id"]
  fish[, `:=`(release_time_local = format(release_time, "%Y-%m-%d %H:%M:%S", tz = tz),
              fate_time_local    = format(fate_time,    "%Y-%m-%d %H:%M:%S", tz = tz))]
  setnames(fish, c("release_time", "fate_time"), c("release_time_utc", "fate_time_utc"))
  setcolorder(fish, c("tag_id", "release_site", "tag_model", "predation_tag", "release_time_local",
                      "reviewed", "fate", "fate_station", "fate_km", "fate_time_local", "tag_outcome",
                      "fate_note", "reviewer", "updated_at_utc"))
  f <- file.path(out, "fish_reviewed.csv")
  fwrite(fish, f)
  invisible(c(files, f))
}

# ---- Compare tab: original (as built) vs reviewed, same run ----

#' What the review changed in one run
#' Original = as built (every own-ID fixed event, no decisions). Reviewed = events
#' marked false left out and, for predated fish, nothing after the fate location
#' (the same as the Summary tab).
#' @param run  list from .ra_load_run(); dec / fr = the review files; sd = .ra_summary_data()
#' @return list(totals = one-row counts, reach = fish per station before/after,
#'              fish = one row per fish that changed, sorted by most changed)
.ra_compare_review <- function(run, dec, fr, sd) {
  latest <- .ra_latest_decisions(dec)
  last   <- if (nrow(fr) > 0) fr[, .SD[.N], by = tag_id] else fr
  rev_ids <- last[reviewed == "TRUE", tag_id]
  ev <- .ra_events_reviewed(run$residency, "Fixed", latest, rev_ids, "UTC")
  if (!is.null(run$mobile)) {
    ev <- rbind(ev, .ra_events_reviewed(run$mobile, "Mobile", latest, rev_ids, "UTC"),
                use.names = TRUE, fill = TRUE)
  }
  totals <- ev[, .(marked_false   = sum(decision == "false"),
                   flags_resolved = sum(false_event & decision %in% c("real", "false")),
                   flags_open     = sum(false_event & decision %in% c("", "unsure")),
                   marked_unsure  = sum(decision == "unsure"))]
  
  # Stations reached per fish: original vs reviewed
  orig <- unique(run$residency[predated == FALSE, .(tag_id, release_site, station, river_km)],
                 by = c("tag_id", "station"))
  revd <- unique(sd$arrivals[, .(tag_id, station)])
  revd[, reached := TRUE]
  both <- revd[orig, on = .(tag_id, station)][is.na(reached), reached := FALSE]
  
  reach <- both[, .(original = .N, reviewed = sum(reached)), by = .(release_site, station, river_km)]
  setorder(reach, release_site, river_km)
  
  f <- both[, .(orig_last = station[which.max(river_km)], orig_km = max(river_km),
                lost = paste(station[!reached][order(river_km[!reached])], collapse = ", "),
                n_lost = sum(!reached),
                rev_km = if (any(reached)) max(river_km[reached]) else NA_real_,
                rev_last = if (any(reached)) station[reached][which.max(river_km[reached])] else NA_character_),
            by = tag_id]
  f <- sd$fish[, .(tag_id, fate, n_false)][f, on = "tag_id"]
  f <- f[n_false > 0 | n_lost > 0]
  setorder(f, -n_lost, -n_false, tag_id)
  list(totals = totals, reach = reach, fish = f, n_fish_changed = nrow(f))
}

# ---- Compare two runs (run vs run, or build vs build) ----

#' Compare two runs of the same project (e.g. High vs Med filter, or our build vs
#' Dale's file). Works on the residency tables as built; optionally leaves out events
#' marked false in review and/or events flagged possibly false.
#' @param project_dir   project folder
#' @param run_a, run_b  run folder names in <project_dir>/Output/
#' @param use_reviewed  TRUE = leave out events marked false in each run's review
#' @param drop_flagged  TRUE = stations only count when reached by an event that is
#'                      not flagged possibly false (as built, or as reviewed)
#' @return list(overview, fish, stations, run_a, run_b)
compare_runs <- function(project_dir, run_a, run_b, use_reviewed = FALSE, drop_flagged = TRUE) {
  load_one <- function(rn) {
    d   <- file.path(project_dir, "Output", rn)
    res <- readRDS(file.path(d, "residency.rds"))
    set <- fread(file.path(d, "settings.csv"), colClasses = "character", na.strings = NULL)
    res[, flag := false_event]
    if (use_reviewed) {
      lat <- .ra_latest_decisions(.ra_read_decisions(d))
      if (nrow(lat) > 0) {
        ev  <- .ra_events_reviewed(res, "Fixed", lat, character(0), "UTC")
        res[, flag := ev$false_reviewed]
        res <- res[ev$decision != "false"]
      }
    }
    list(res = res, set = set)
  }
  A <- load_one(run_a); B <- load_one(run_b)
  tz <- A$set$local_tz
  inputs <- read_rivermall_inputs(file.path(project_dir, "rivermall_inputs.xlsx"), tz = tz)
  rel <- if ("release_time" %in% names(inputs$tags)) inputs$tags[, .(tag_id, release_time)] else
    data.table(tag_id = character(0), release_time = as.POSIXct(character(0)))
  
  # Stations each fish reached (own ID; optionally only events not flagged)
  reach_of <- function(res) {
    r <- res[predated == FALSE & (!drop_flagged | !flag),
             .(river_km = river_km[1], first = min(event_start)), by = .(tag_id, release_site, station)]
    r <- rel[r, on = "tag_id"]
    r[, days := as.numeric(difftime(first, release_time, units = "days"))][]
  }
  ra <- reach_of(A$res); rb <- reach_of(B$res)
  
  # Per station: fish reached in each run
  st_one <- function(r, s) r[, .(fish = .N, median_days = round(median(days, na.rm = TRUE), 1)),
                             by = .(release_site, station, river_km)][, run := s]
  stations <- dcast(rbind(st_one(ra, "a"), st_one(rb, "b")), release_site + station + river_km ~ run,
                    value.var = c("fish", "median_days"), fill = NA)
  for (col in c("fish_a", "fish_b")) {
    if (!col %in% names(stations)) stations[, (col) := 0L]
    set(stations, which(is.na(stations[[col]])), col, 0L)
  }
  stations[, change := fish_b - fish_a]
  setorder(stations, release_site, river_km)
  
  # Per fish
  fish_one <- function(res, r) {
    f <- res[, .(events = .N, possibly_false = sum(flag), first = min(event_start), last = max(event_end)),
             by = tag_id]
    far <- r[, .(furthest = station[which.max(river_km)], furthest_km = max(river_km),
                 stations = list(station)), by = tag_id]
    far[f, on = "tag_id"]
  }
  fa <- fish_one(A$res, ra); fb <- fish_one(B$res, rb)
  fish <- merge(fa, fb, by = "tag_id", all = TRUE, suffixes = c("_a", "_b"))
  fish[, `:=`(only_in_a = mapply(function(x, y) paste(setdiff(x, y), collapse = ", "), stations_a, stations_b),
              only_in_b = mapply(function(x, y) paste(setdiff(y, x), collapse = ", "), stations_a, stations_b))]
  fish[, c("stations_a", "stations_b") := NULL]
  for (col in c("events_a", "events_b", "possibly_false_a", "possibly_false_b"))
    set(fish, which(is.na(fish[[col]])), col, 0L)
  fish[, `:=`(first_a = format(first_a, "%Y-%m-%d %H:%M", tz = tz), first_b = format(first_b, "%Y-%m-%d %H:%M", tz = tz),
              last_a  = format(last_a,  "%Y-%m-%d %H:%M", tz = tz), last_b  = format(last_b,  "%Y-%m-%d %H:%M", tz = tz))]
  fish[, n_station_diff := lengths(strsplit(only_in_a, ", ")) + lengths(strsplit(only_in_b, ", "))]
  fish[, differs := n_station_diff > 0 | events_a != events_b | possibly_false_a != possibly_false_b]
  fish <- fish[order(-n_station_diff, -abs(events_a - events_b), tag_id)]
  setcolorder(fish, c("tag_id", "differs", "n_station_diff", "only_in_a", "only_in_b",
                      "furthest_a", "furthest_km_a", "furthest_b", "furthest_km_b",
                      "events_a", "events_b", "possibly_false_a", "possibly_false_b",
                      "first_a", "first_b", "last_a", "last_b"))
  
  # Overview: counts and the settings that differ
  cnt <- function(res, r) c(uniqueN(res$tag_id), nrow(res), sum(res$flag), nrow(r))
  overview <- data.table(Item = c("Fish detected", "Events", "Events flagged possibly false",
                                  "Fish x station visits counted"),
                         a = cnt(A$res, ra), b = cnt(B$res, rb))
  overview[, a := as.character(a)][, b := as.character(b)]
  cols <- intersect(names(A$set), names(B$set))
  diff_cols <- cols[A$set[1, ..cols] != B$set[1, ..cols]]
  if (length(diff_cols) > 0) {
    overview <- rbind(overview, data.table(Item = paste("Setting:", diff_cols),
                                           a = unlist(A$set[1, ..diff_cols]), b = unlist(B$set[1, ..diff_cols])))
  }
  setnames(overview, c("a", "b"), c(run_a, run_b))
  list(overview = overview, fish = fish, stations = stations, run_a = run_a, run_b = run_b)
}

#' Write compare_runs() results as CSVs to <project_dir>/Output/compare/<run_a>_vs_<run_b>/
#' @return the paths written (invisibly)
write_compare_runs <- function(project_dir, run_a, run_b, use_reviewed = FALSE, drop_flagged = TRUE,
                               cmp = NULL) {
  if (is.null(cmp)) cmp <- compare_runs(project_dir, run_a, run_b, use_reviewed, drop_flagged)
  out <- file.path(project_dir, "Output", "compare", paste0(run_a, "_vs_", run_b))
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  files <- file.path(out, c("overview.csv", "stations.csv", "fish.csv"))
  fwrite(cmp$overview, files[1])
  fwrite(cmp$stations, files[2])
  fwrite(cmp$fish,     files[3])
  fwrite(data.table(run_a, run_b, use_reviewed, drop_flagged,
                    written_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")), file.path(out, "options.csv"))
  invisible(files)
}

# ---- Carry review decisions to another run (or a rebuilt run) ----

#' Read needs_recheck.csv: events whose carried decision was not clear (empty if none)
.ra_read_recheck <- function(run_dir) {
  f <- file.path(run_dir, "needs_recheck.csv")
  if (!file.exists(f)) return(data.table(tag_id = character(0), source = character(0),
                                         receiver_sn = character(0), event_start_utc = character(0),
                                         reason = character(0)))
  fread(f, colClasses = "character", na.strings = NULL)
}

#' Every event of a run (fixed + mobile) with start, end and its key
.ra_run_event_keys <- function(run) {
  cols <- c("tag_id", "receiver_sn", "event_start", "event_end")
  ev <- run$residency[, ..cols][, source := "Fixed"]
  if (!is.null(run$mobile)) ev <- rbind(ev, run$mobile[, ..cols][, source := "Mobile"])
  ev[, `:=`(receiver_sn = as.character(receiver_sn),
            event_start_utc = format(event_start, "%Y-%m-%d %H:%M:%S", tz = "UTC"))]
  ev[]
}

#' Copy review decisions from one run to another (e.g. High filter -> Med filter,
#' or an old build -> a rebuild in a new run folder). Nothing in from_run changes.
#' An event in to_run gets a decision when it overlaps in time decided events of
#' from_run on the same fish, receiver and source (fixed/mobile), and they all agree.
#' When they disagree it gets no decision and is listed in to_run/needs_recheck.csv.
#' Events already decided in to_run are left alone. Fates are copied for fish that
#' have no fish-level review in to_run yet ("reviewed" only if nothing needs re-checking).
#' @param project_dir         project folder
#' @param from_run, to_run    run folder names in <project_dir>/Output/
#' @return list(summary, carried, recheck, not_found), invisibly; also writes
#'         to_run/carry_log.csv (one row per copy)
carry_decisions <- function(project_dir, from_run, to_run) {
  if (from_run == to_run) stop("from_run and to_run must be different runs.")
  A <- .ra_load_run(project_dir, from_run); B <- .ra_load_run(project_dir, to_run)
  dir_a <- file.path(project_dir, "Output", from_run)
  dir_b <- file.path(project_dir, "Output", to_run)
  tz <- B$settings$local_tz
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")
  ea <- .ra_run_event_keys(A); eb <- .ra_run_event_keys(B)
  
  # Decisions of from_run, on its events (so their start AND end are known)
  la <- .ra_latest_decisions(.ra_read_decisions(dir_a))[type %in% c("event", "point")]
  da <- la[ea, on = .(tag_id, source, receiver_sn, event_start_utc), nomatch = 0]
  da <- da[!(type == "point" & decision != "set")]
  da <- da[!(type == "event" & decision == "")]
  # Events of to_run that are decided already: leave them alone
  lb <- .ra_latest_decisions(.ra_read_decisions(dir_b))
  done_b <- lb[type == "event" & decision != "", paste(tag_id, source, receiver_sn, event_start_utc)]
  
  # Overlaps in time, same fish + source + receiver
  setkey(da, tag_id, source, receiver_sn, event_start, event_end)
  ov <- foverlaps(eb, da, by.x = c("tag_id", "source", "receiver_sn", "event_start", "event_end"),
                  type = "any", nomatch = NULL)
  ov[, key_b := paste(tag_id, source, receiver_sn, i.event_start_utc)]
  
  # Event decisions: one clear answer -> carry; different answers -> re-check
  oe <- ov[type == "event" & !key_b %in% done_b]
  per_b <- oe[, .(n_dec = uniqueN(decision), decision = decision[1],
                  note = paste(unique(paste0(reviewer, if_else_blank(note))), collapse = "; ")),
              by = .(tag_id, source, receiver_sn, event_start = i.event_start, event_start_utc = i.event_start_utc,
                     key_b)]
  carried <- per_b[n_dec == 1]
  recheck <- per_b[n_dec > 1, .(tag_id, source, receiver_sn, event_start_utc,
                                reason = paste("decided differently in", from_run))]
  
  # Fate locations ("Use selected event as location"): the earliest overlapping event
  op <- ov[type == "point"][order(i.event_start)][, .SD[1], by = tag_id]
  
  # Decisions of from_run that match nothing in to_run (for the log)
  matched_a <- unique(ov[, paste(tag_id, source, receiver_sn, event_start_utc)])
  not_found <- da[!paste(tag_id, source, receiver_sn, event_start_utc) %in% matched_a,
                  .(tag_id, source, receiver_sn, event_start_utc, type, decision)]
  
  # ---- Write to to_run (append only) ----
  pt_rows <- if (nrow(op) == 0) NULL else
    op[, .(tag_id, source, receiver_sn, event_start_utc = i.event_start_utc,
           event_start_local = format(i.event_start, "%Y-%m-%d %H:%M", tz = tz),
           type = "point", decision = "set", note = paste("carried from", from_run),
           reviewer = paste("carried from", from_run), decided_at = now)]
  ev_rows <- if (nrow(carried) == 0) NULL else
    carried[, .(tag_id, source, receiver_sn, event_start_utc,
                event_start_local = format(event_start, "%Y-%m-%d %H:%M", tz = tz),
                type = "event", decision, note = paste0("carried from ", from_run, " (", note, ")"),
                reviewer = paste("carried from", from_run), decided_at = now)]
  rows <- rbind(ev_rows, pt_rows)
  if (!is.null(rows) && nrow(rows) > 0) {
    f <- file.path(dir_b, "review_decisions.csv")
    fwrite(rows[, .RA_DECISION_COLS, with = FALSE], f, append = file.exists(f))
  }
  if (nrow(recheck) > 0) {
    old <- .ra_read_recheck(dir_b)
    new <- recheck[, .(tag_id, source, receiver_sn, event_start_utc, reason)]
    fwrite(unique(rbind(old, new, fill = TRUE)), file.path(dir_b, "needs_recheck.csv"))
  }
  # Fates, for fish with no fish-level review in to_run yet
  fra <- .ra_read_fish_review(dir_a); frb <- .ra_read_fish_review(dir_b)
  n_fates <- 0L
  if (nrow(fra) > 0) {
    last_a <- fra[, .SD[.N], by = tag_id][tag_id %in% B$residency$tag_id & !tag_id %in% frb$tag_id]
    if (nrow(last_a) > 0) {
      bad <- unique(recheck$tag_id)
      newfr <- last_a[, .(tag_id,
                          reviewed = as.character(reviewed == "TRUE" & !tag_id %in% bad),
                          fate, fate_note = trimws(paste(trimws(gsub("\\[carried from [^]]*\\]", "", fate_note)),
                                                         paste0("[carried from ", from_run, "]"))),
                          reviewer = paste("carried from", from_run), updated_at = now)]
      all <- rbind(frb, newfr, use.names = TRUE, fill = TRUE)
      fwrite(all, file.path(dir_b, "fish_review.csv"))
      n_fates <- nrow(newfr)
    }
  }
  summary <- data.table(from_run, to_run, copied_at = now,
                        decisions_in_from = nrow(da[type == "event"]),
                        events_carried = nrow(carried), fate_locations_carried = nrow(op),
                        events_to_recheck = nrow(recheck), fates_carried = n_fates,
                        decisions_not_matched = nrow(not_found))
  lf <- file.path(dir_b, "carry_log.csv")
  fwrite(summary, lf, append = file.exists(lf))
  message(sprintf("Carried %d event decisions and %d fates from %s to %s; %d events need re-checking; %d decisions matched nothing.",
                  nrow(carried), n_fates, from_run, to_run, nrow(recheck), nrow(not_found)))
  invisible(list(summary = summary, carried = carried, recheck = recheck, not_found = not_found))
}

# paste helper: ": note" when there is a note, else nothing
if_else_blank <- function(x) ifelse(is.na(x) | x == "", "", paste0(": ", x))

#' Launch the review app for one project
#' @param project_dir  project folder, e.g. "Russian_River_Sonoma_2026"
#' @return a Shiny app (runs when printed, e.g. typed at the console)
review_app <- function(project_dir) {
  tags <- shiny::tags      
  
  # Runs = folders in Output/ that have a residency.rds
  runs <- basename(dirname(list.files(file.path(project_dir, "Output"), pattern = "^residency\\.rds$",
                                      recursive = TRUE, full.names = TRUE)))
  if (length(runs) == 0) stop("No runs with a residency.rds in ", file.path(project_dir, "Output"))
  
  # ---- UI/Interface ----
  ui <- fluidPage(
    theme = .RA_THEME,
    title = paste("Rivermall review –", project_dir),
    
    # Left / right arrow keys = previous / next event (ignored while typing in a box)
    tags$script(HTML("
      document.addEventListener('keydown', function(e) {
        var tag = e.target.tagName;
        if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT') return;
        if (e.key === 'ArrowLeft')  Shiny.setInputValue('key_prev_event', Date.now());
        if (e.key === 'ArrowRight') Shiny.setInputValue('key_next_event', Date.now());
      });")),
    # Highlight the current fish in the list, and fill the chip of the current decision
    tags$script(HTML("
      var raFish = null;
      function raMark() {
        document.querySelectorAll('.ra-fish').forEach(function(el) {
          var on = el.dataset.id === raFish;
          el.classList.toggle('ra-fish-on', on);
          if (on) el.scrollIntoView({block: 'nearest'});
        });
      }
      Shiny.addCustomMessageHandler('ra_fish', function(id) { raFish = id; raMark(); });
      $(document).on('shiny:value', function(e) { if (e.name === 'fish_list') setTimeout(raMark, 0); });
      Shiny.addCustomMessageHandler('ra_chips', function(id) {
        ['dec_real', 'dec_false', 'dec_unsure'].forEach(function(b) {
          var el = document.getElementById(b);
          if (el) el.classList.toggle('chip-on', b === id);
        });
      });")),
    
    # Header bar: project, run, reviewer, progress
    div(class = "ra-header",
        div(div(class = "ra-eyebrow", "Rivermall review"),
            div(class = "ra-title", project_dir)),
        selectInput("run", "Run", choices = runs, width = "220px"),
        textInput("reviewer", "Reviewer", value = Sys.getenv("USERNAME"), width = "170px"),
        div(class = "ra-progress", textOutput("progress", inline = TRUE))),
    
    # Which fish is shown (filled from the fish list; not shown itself)
    div(style = "display: none;", selectInput("fish", NULL, choices = NULL)),
    
    tabsetPanel(id = "tabs", type = "pills",
                tabPanel("Review", br(),
                         fluidRow(
                           column(3,
                                  # Filters for the fish list
                                  wellPanel(class = "ra-filters",
                                            div(class = "ra-card-title", "Show fish that\u2026"),
                                            checkboxInput("f_unrev",  "are not reviewed yet", value = TRUE),
                                            checkboxInput("f_open",   "have possibly false events not decided"),
                                            checkboxInput("f_unsure", "have an unsure decision (team review)"),
                                            checkboxInput("f_v3d",    "have a predation tag (V3D)"),
                                            checkboxInput("f_after",  "have own-ID events after a trigger"),
                                            checkboxInput("f_recheck", "need re-checking (copied decisions)")),
                                  # The fish list, with Previous / Next through it
                                  wellPanel(
                                    uiOutput("fish_list"),
                                    div(class = "btn-group w-100", role = "group",
                                        actionButton("prev", "\u2039 Previous"),
                                        actionButton("nxt",  "Next \u203A", class = "btn-primary"))),
                                  # This fish
                                  wellPanel(uiOutput("fish_info")),
                                  # How the plot looks
                                  wellPanel(
                                    checkboxInput("by_station", "Plot by station", value = TRUE),
                                    sliderInput("text_size", "Plot text size", min = 10, max = 32, value = 22, step = 1),
                                    helpText(HTML(paste(
                                      "<b>Key</b><br>",
                                      "&#10035; release &middot; &#9650; only event &middot; &#9679; first &middot;",
                                      "&middot; other &middot; &#9632; last<br>",
                                      "&#9660; on predation ID &middot;",
                                      "<span style='color:#F6222E'>&#9670;</span> mobile &middot; &#9711; possibly false<br>",
                                      "Station colours: see the dots in the events table.",
                                      "<br><b>Keys</b>: &larr; / &rarr; previous / next event"))))
                           ),
                           column(9,
                                  wellPanel(
                                    plotOutput("plot", height = "400px", click = "plot_click")),
                                  # The review, left to right in the order it is done
                                  fluidRow(
                                    # 1. False events
                                    column(4, wellPanel(class = "ra-step",
                                                        div(class = "ra-step-title", "1  Events"),
                                                        div(class = "ra-step-text", textOutput("selected_text")),
                                                        uiOutput("suggest_ui"),
                                                        div(class = "btn-group w-100", role = "group",
                                                            actionButton("ev_prev", "\u25C0 Previous"),
                                                            actionButton("ev_next", "Next \u25B6")),
                                                        textInput("note", NULL, placeholder = "Note (optional)", width = "100%"),
                                                        div(class = "ra-chips",
                                                            actionButton("dec_real",   "Real",   class = "chip"),
                                                            actionButton("dec_false",  "False",  class = "chip"),
                                                            actionButton("dec_unsure", "Unsure", class = "chip"))
                                    )),
                                    # 2. Predation tag check (read only)
                                    column(4, wellPanel(class = "ra-step",
                                                        div(class = "ra-step-title", "2  Predation tag check"),
                                                        div(class = "ra-step-text", uiOutput("pred_info"))
                                    )),
                                    # 3. Fate
                                    column(4, wellPanel(class = "ra-step",
                                                        div(class = "ra-step-title", "3  Fate"),
                                                        selectInput("fate", NULL, choices = .RA_FATES, width = "100%"),
                                                        div(class = "ra-step-text", uiOutput("fate_summary")),
                                                        div(class = "btn-group w-100", role = "group",
                                                            actionButton("set_point",   "Use selected event as location"),
                                                            actionButton("clear_point", "Reset")),
                                                        textAreaInput("fate_note", NULL, placeholder = "Notes", rows = 2, width = "100%"),
                                                        checkboxInput("fish_reviewed", "Fish reviewed", value = FALSE),
                                                        div(class = "btn-group w-100", role = "group",
                                                            actionButton("save_fish", "Save"),
                                                            actionButton("save_fish_next", "Reviewed + next \u203A", class = "btn-primary")),
                                                        helpText(textOutput("fish_last_change"))
                                    ))
                                  ),
                                  wellPanel(
                                    div(class = "ra-card-title", textOutput("events_title")),
                                    div(style = "overflow-x: auto;", tableOutput("events")))
                           )
                         )),
                tabPanel("Summary", br(),
                         fluidRow(
                           column(6, helpText("Worked out from the saved decisions (events marked false are left out).",
                                              "Updates when you open this tab or save something.")),
                           column(6, div(class = "ra-sum-actions",
                                         numericInput("pause_h", "Pause threshold (hours)", value = 24, min = 1, width = "200px"),
                                         div(class = "btn-group", role = "group",
                                             actionButton("write_summary", "Write summary CSVs"),
                                             actionButton("write_reviewed", "Write reviewed outputs", class = "btn-primary"))))
                         ),
                         uiOutput("sum_tiles"),
                         wellPanel(div(class = "ra-card-title", "What happened to the fish?"),
                                   uiOutput("sum_fatebars"),
                                   tableOutput("sum_fate"),
                                   uiOutput("sum_v3_predated")),
                         fluidRow(
                           column(6, wellPanel(class = "ra-eq",
                                               div(class = "ra-card-title", "Was it the fish or the tag?"),
                                               helpText("How each predation tag (V3D) behaved, judged against the fate you set."),
                                               tableOutput("sum_tag_perf"))),
                           column(6, wellPanel(class = "ra-eq",
                                               div(class = "ra-card-title", "How fast did survivors move?"),
                                               helpText("Fish with the fate \u201cAlive / moved on\u201d."),
                                               tableOutput("sum_migration")))
                         ),
                         wellPanel(div(class = "ra-sum-head",
                                       div(class = "ra-card-title", "How far did they get?"),
                                       uiOutput("reach_site_ui")),
                                   helpText("Fish that reached each station (own ID, before any predation), as a share of the fish released."),
                                   uiOutput("sum_reach")),
                         wellPanel(div(class = "ra-card-title", "Where did survivors pause?"),
                                   tableOutput("sum_pauses"))),
                tabPanel("Compare", br(),
                         div(style = "margin-bottom: 12px;",
                             helpText("Original = the run as built. Reviewed = events marked false left out and, for",
                                      "predated fish, nothing after the fate location. Updates as you review.")),
                         uiOutput("cmp_tiles"),
                         wellPanel(div(class = "ra-sum-head",
                                       div(class = "ra-card-title", "Did reviewing change how far fish got?"),
                                       uiOutput("cmp_site_ui")),
                                   uiOutput("cmp_reach")),
                         wellPanel(div(class = "ra-card-title", "Fish that changed most"),
                                   helpText("Click a fish to open it in Review."),
                                   uiOutput("cmp_fish")),
                         wellPanel(div(class = "ra-card-title", "Run vs run and build vs build"),
                                   helpText("Compare two runs of this project, e.g. High vs Med filter, or our build vs",
                                            "Dale's file. Stations count from own-ID events."),
                                   div(class = "ra-sum-actions", style = "justify-content: flex-start;",
                                       selectInput("cmp_run_a", "Run A", choices = runs, width = "240px"),
                                       selectInput("cmp_run_b", "Run B", choices = runs,
                                                   selected = if (length(runs) > 1) runs[2] else runs[1], width = "240px"),
                                       checkboxInput("cmp_drop_flagged", "Leave out possibly false events", value = TRUE),
                                       checkboxInput("cmp_reviewed", "Leave out events marked false in review", value = TRUE),
                                       div(class = "btn-group", role = "group",
                                           actionButton("write_compare", "Write comparison CSVs"),
                                           actionButton("carry_btn", "Copy review A \u2192 B"))),
                                   uiOutput("runs_body")))
    )
  )
  # ---- Server/What happens when things are clicked ----
  server <- function(input, output, session) {
    
    
    
    
    # The chosen run's data (re-read only when the run changes)
    run <- reactive({
      req(input$run)
      .ra_load_run(project_dir, input$run)
    })
    fish_ids <- reactive(sort(unique(run()$residency$tag_id)))
    
    # Fish not ticked "reviewed" yet (latest row in fish_review.csv), in list order
    unreviewed <- function() {
      fr   <- .ra_read_fish_review(run_dir())
      done <- fr[, .SD[.N], by = tag_id][reviewed == "TRUE", tag_id]
      setdiff(fish_ids(), done)
    }
    
    # New run -> refill the fish dropdown, starting at the first fish not reviewed yet
    observeEvent(fish_ids(), {
      todo <- unreviewed()
      updateSelectInput(session, "fish", choices = fish_ids(),
                        selected = if (length(todo) > 0) todo[1] else fish_ids()[1])
    })
    
    # ---- Fish list: status of every fish, filtered by the tick boxes ----
    recheck <- reactiveVal(NULL)                                   # needs_recheck.csv
    observeEvent(run(), recheck(.ra_read_recheck(run_dir())))
    fish_status <- reactive({
      req(decisions(), fish_review())
      .ra_fish_status(run(), decisions(), fish_review(), recheck())
    })
    fish_shown <- reactive({
      st <- fish_status()
      keep <- rep(TRUE, nrow(st))
      if (isTRUE(input$f_unrev))  keep <- keep & !st$reviewed
      if (isTRUE(input$f_open))   keep <- keep & st$n_open > 0
      if (isTRUE(input$f_unsure)) keep <- keep & st$n_unsure > 0
      if (isTRUE(input$f_v3d))    keep <- keep & st$v3d
      if (isTRUE(input$f_after))  keep <- keep & st$own_after
      if (isTRUE(input$f_recheck)) keep <- keep & st$n_recheck > 0
      st[keep]
    })
    output$fish_list <- renderUI({
      st <- fish_shown()
      rows <- lapply(seq_len(nrow(st)), function(i) {
        div(class = "ra-fish", `data-id` = st$tag_id[i],
            onclick = sprintf("Shiny.setInputValue('pick_fish', this.dataset.id, {priority: 'event'})"),
            span(st$tag_id[i]),
            span(class = "ra-badge", style = paste0("color:", st$colour[i]), st$label[i]))
      })
      tagList(div(class = "ra-card-title", sprintf("Fish (%d)", nrow(st))),
              if (nrow(st) == 0) helpText("No fish match the ticked boxes.") else div(class = "ra-fish-list", rows))
    })
    # Current fish highlighted in the list (and scrolled into view)
    observe(session$sendCustomMessage("ra_fish", input$fish))
    # Clicking a fish in the list goes through the leaving-fish check too
    observeEvent(input$pick_fish, go_to_fish(input$pick_fish))
    
    # ---- Leaving a fish: check for own-ID events after a TRUE predation trigger ----
    # Rows of fish_events() on the fish's own ID, after a trigger marked true,
    # with no decision yet (if the fish was eaten, these look invalid)
    own_after_trigger <- function() {
      if (input$fate != "Predated") return(integer(0))
      evd <- fish_events_dec()
      i   <- fate_row()
      if (is.na(i)) return(integer(0))
      which(!evd$predated & evd$event_start > evd$event_start[i] & evd$event_decision == "")
    }
    
    # Every Previous / Next / Next not reviewed / Reviewed + next goes through here
    pending_fish <- reactiveVal(NULL)                 # where to go once the pop-up is answered
    go_to_fish <- function(target) {
      rows <- own_after_trigger()
      if (length(rows) == 0 || identical(target, input$fish)) {
        updateSelectInput(session, "fish", selected = target); return()
      }
      pending_fish(target)
      showModal(modalDialog(
        title = "Own-ID events after predation",
        HTML(sprintf(paste("<b>%s</b> is set as Predated, but <b>%d own-ID event%s</b> after the",
                           "fate location %s no decision. If the fish was eaten, these look invalid."),
                     htmltools::htmlEscape(input$fish), length(rows),
                     if (length(rows) == 1) "" else "s", if (length(rows) == 1) "has" else "have")),
        footer = tagList(actionButton("modal_back",  "Go back to this fish"),
                         actionButton("modal_leave", "Leave them"),
                         actionButton("modal_false", "Mark all later own-ID events false",
                                      class = "btn-primary")),
        easyClose = FALSE))
    }
    observeEvent(input$modal_back, {
      removeModal(); pending_fish(NULL)
    })
    observeEvent(input$modal_leave, {
      removeModal(); updateSelectInput(session, "fish", selected = pending_fish()); pending_fish(NULL)
    })
    observeEvent(input$modal_false, {
      if (!nzchar(trimws(input$reviewer))) {
        showNotification("Enter your name under Reviewer first.", type = "warning"); return()
      }
      rows <- own_after_trigger()
      .ra_add_decisions(run_dir(), fish_events()[rows], input$fish, "event", "false",
                        note = "own ID after predation",
                        reviewer = trimws(input$reviewer), tz = run()$settings$local_tz)
      decisions(.ra_read_decisions(run_dir()))
      showNotification(sprintf("Saved: %d own-ID event(s) marked false.", length(rows)))
      removeModal(); updateSelectInput(session, "fish", selected = pending_fish()); pending_fish(NULL)
    })
    
    # Previous / Next: the fish before / after this one among the fish shown in the list
    step_fish <- function(by) {
      ids <- fish_ids()
      vis <- fish_shown()$tag_id
      cur <- match(input$fish, ids)
      pos <- match(vis, ids)
      target <- if (by > 0) vis[pos > cur][1] else rev(vis[pos < cur])[1]
      if (is.na(target)) {
        showNotification(if (by > 0) "No more fish in the list." else "This is the first fish in the list.")
        return()
      }
      go_to_fish(target)
    }
    observeEvent(input$prev, step_fish(-1))
    observeEvent(input$nxt,  step_fish(+1))
    
    # The plot for the chosen fish
    output$plot <- renderPlot({
      req(input$fish %in% fish_ids())
      r <- run()
      s <- r$settings
      # Decisions applied: real = no ring, false = taken out (drawn as a faded × below)
      d <- .ra_apply_decisions(r, input$fish, fish_events_dec())
      validate(need(nrow(d$residency) > 0,
                    "Every fixed-receiver event of this fish is marked false."))
      p <- plot_rivermall_fish(d$residency, input$fish, r$inputs$receivers,
                               tags        = r$inputs$tags,
                               releases    = r$inputs$releases,
                               local_tz    = s$local_tz,
                               study_start = if (is.na(s$study_start)) NULL else s$study_start,
                               study_end   = if (is.na(s$study_end))   NULL else s$study_end,
                               by_station  = input$by_station,
                               gap_s       = s$gap_s,
                               mobile      = d$mobile,
                               colours     = colours(),
                               extra_times = d$removed$event_start)
      if (nrow(d$removed) > 0) {
        p <- p + geom_point(data = d$removed, aes(river_km, event_start), inherit.aes = FALSE,
                            shape = 4, size = 4, stroke = 1.2, colour = "grey60")
      }
      
      # App version: no legends (the key is in the sidebar, station colours in the
      # table) so the plot can be smaller with bigger text
      sz <- input$text_size
      p  <- p + guides(shape = "none", fill = "none", colour = "none", size = "none") +
        theme(text = element_text(size = sz), axis.text = element_text(size = sz * 0.8),
              plot.subtitle = element_text(size = sz * 0.75))
      
      # Selected event(s): big blue ring on the point that was clicked
      sel <- fish_events()[selected()]
      if (nrow(sel) > 0) {
        sel <- sel[, .(river_km = river_km[1], event_start = min(event_start)), by = visit]
        p <- p + geom_point(data = sel, aes(river_km, event_start), inherit.aes = FALSE,
                            shape = 1, size = 9, stroke = 1.6, colour = "#0086a5")
      }
      p
    })
    
    # The chosen fish's events, under the plot
    fish_events <- reactive({
      req(input$fish %in% fish_ids())
      .ra_fish_events(run(), input$fish)
    })
    
    # ---- Decisions ----
    run_dir   <- reactive(file.path(project_dir, "Output", input$run))
    decisions <- reactiveVal()                                    # everything in review_decisions.csv
    observeEvent(run(), decisions(.ra_read_decisions(run_dir())))
    
    # The fish's events with their latest decisions attached (same rows/order as fish_events())
    fish_events_dec <- reactive({
      req(decisions())
      evd <- .ra_attach_decisions(fish_events(), .ra_latest_decisions(decisions()), input$fish)
      rc  <- recheck()
      evd[, recheck := FALSE]
      if (!is.null(rc) && nrow(rc) > 0) {
        evd[rc[tag_id == input$fish], on = .(source, receiver_sn, event_start_utc), recheck := TRUE]
      }
      sg <- .ra_suggest(evd)
      evd[, `:=`(suggest = sg$suggest, suggest_why = sg$why)]
      evd
    })
    
    # Suggestions: for the selected event(s), and "accept all" for this fish
    output$suggest_ui <- renderUI({
      evd  <- fish_events_dec()
      rows <- selected()[selected() <= nrow(evd)]
      here <- rows[evd$suggest[rows] != "" & evd$event_decision[rows] == ""]
      n_all <- sum(evd$suggest != "" & evd$event_decision == "")
      if (length(here) == 0 && n_all == 0) return(NULL)
      tagList(
        if (length(here) > 0)
          div(style = "background: rgba(35,190,204,.12); border-radius: 8px; padding: 8px 10px; margin-bottom: 8px; font-size: 14px",
              HTML(sprintf("Suggested: <b>%s</b> &ndash; %s", tools::toTitleCase(evd$suggest[here[1]]),
                           htmltools::htmlEscape(evd$suggest_why[here[1]]))),
              div(style = "margin-top: 6px", actionButton("accept_sugg", "Accept suggestion", class = "btn-sm"))),
        if (n_all > 0)
          actionButton("accept_all", sprintf("Accept all %d suggestion%s for this fish", n_all,
                                             if (n_all == 1) "" else "s"), width = "100%", class = "btn-sm")
      )
    })
    accept_suggestions <- function(rows) {
      if (!nzchar(trimws(input$reviewer))) {
        showNotification("Enter your name under Reviewer first.", type = "warning"); return()
      }
      evd  <- fish_events_dec()
      rows <- rows[evd$suggest[rows] != "" & evd$event_decision[rows] == ""]
      if (length(rows) == 0) return()
      for (s in unique(evd$suggest[rows])) {
        r <- rows[evd$suggest[rows] == s]
        for (i in r) {                                     # one row each, so each keeps its reason
          .ra_add_decisions(run_dir(), fish_events()[i], input$fish, "event", s,
                            note = paste("suggested:", evd$suggest_why[i]),
                            reviewer = trimws(input$reviewer), tz = run()$settings$local_tz)
        }
      }
      decisions(.ra_read_decisions(run_dir()))
      showNotification(sprintf("Saved: %d suggestion(s) accepted.", length(rows)))
    }
    observeEvent(input$accept_sugg, accept_suggestions(selected()))
    observeEvent(input$accept_all,  accept_suggestions(seq_len(nrow(fish_events_dec()))))
    
    # Save one decision for the selected event(s), then re-read the file
    save_event_decision <- function(decision) {
      rows <- selected()
      if (length(rows) == 0) {
        showNotification("Click an event on the plot first.", type = "warning"); return()
      }
      if (!nzchar(trimws(input$reviewer))) {
        showNotification("Enter your name under Reviewer first.", type = "warning"); return()
      }
      .ra_add_decisions(run_dir(), fish_events()[rows], input$fish, "event", decision,
                        note = input$note, reviewer = trimws(input$reviewer),
                        tz = run()$settings$local_tz)
      decisions(.ra_read_decisions(run_dir()))
      updateTextInput(session, "note", value = "")
      showNotification(sprintf("Saved: %d event(s) marked %s.", length(rows), decision))
    }
    observeEvent(input$dec_real,   save_event_decision("real"))
    observeEvent(input$dec_false,  save_event_decision("false"))
    observeEvent(input$dec_unsure, save_event_decision("unsure"))
    
    # ---- Fish panel: tag model, release, fate note, reviewed tick ----
    fish_review <- reactiveVal()                                   # everything in fish_review.csv
    observeEvent(run(), fish_review(.ra_read_fish_review(run_dir())))
    
    output$fish_title <- renderText(input$fish)
    output$fish_info <- renderUI({
      req(input$fish %in% fish_ids())
      tg <- run()$inputs$tags[tag_id == input$fish]
      rel_time <- if ("release_time" %in% names(tg) && !is.na(tg$release_time[1]))
        format(tg$release_time[1], " %b %d %H:%M", tz = run()$settings$local_tz) else ""
      model <- if ("tag_model" %in% names(tg) && !is.na(tg$tag_model[1])) tg$tag_model[1] else "–"
      tagList(div(class = "ra-card-title", input$fish),
              HTML(sprintf("<span class='ra-muted'>Tag model</span> %s<br><span class='ra-muted'>Release</span> %s%s",
                           htmltools::htmlEscape(model), htmltools::htmlEscape(tg$release_site[1]), rel_time)))
    })
    
    # New fish (or the file was re-read) -> fill the boxes with its latest saved values
    observeEvent(list(input$fish, fish_review()), {
      req(fish_review(), input$fish)
      last <- .ra_latest_fish_review(fish_review(), input$fish)
      updateTextAreaInput(session, "fate_note", value = if (is.null(last)) "" else last$fate_note)
      updateSelectInput(session, "fate", selected = if (is.null(last)) "" else last$fate)
      updateCheckboxInput(session, "fish_reviewed", value = !is.null(last) && last$reviewed == "TRUE")
    })
    output$fish_last_change <- renderText({
      req(fish_review(), input$fish)
      last <- .ra_latest_fish_review(fish_review(), input$fish)
      if (is.null(last)) "Not saved yet." else
        sprintf("Last saved: %s, %s UTC", last$reviewer, last$updated_at)
    })
    
    save_fish <- function(then_next = FALSE) {
      if (!nzchar(trimws(input$reviewer))) {
        showNotification("Enter your name under Reviewer first.", type = "warning"); return()
      }
      reviewed <- input$fish_reviewed || then_next     # Reviewed + next = this fish is reviewed
      .ra_add_fish_review(run_dir(), input$fish, reviewed, input$fate, input$fate_note,
                          trimws(input$reviewer))
      fish_review(.ra_read_fish_review(run_dir()))
      showNotification(sprintf("Saved %s (%s).", input$fish,
                               if (reviewed) "reviewed" else "not reviewed"))
      if (then_next) step_fish(+1)
    }
    observeEvent(input$save_fish,      save_fish())
    observeEvent(input$save_fish_next, save_fish(then_next = TRUE))
    
    # Progress: fish ticked reviewed (latest row each) out of all fish in the run
    output$progress <- renderText({
      st <- fish_status()
      sprintf("%d of %d fish reviewed (%d%%)", sum(st$reviewed), nrow(st),
              floor(100 * sum(st$reviewed) / nrow(st)))
    })
    
    # ---- Summary tab: recalculated when the tab is open and decisions change ----
    summary_data <- reactive({
      req(input$tabs %in% c("Summary", "Compare"), decisions(), fish_review())
      .ra_summary_data(run(), decisions(), fish_review())
    })
    summary_tables <- reactive(.ra_summary_tables(summary_data(), pause_h = input$pause_h))
    
    # Fate colours (as in the Rivermall dashboard)
    fate_cols <- c("Alive / moved on" = "#257de0", "Predated" = "#f47230",
                   "Dead - other/unknown cause" = "#6a4ce2", "Unknown" = "#7d8a8c", "Not set" = "#c9d4d4")
    
    # Headline numbers
    output$sum_tiles <- renderUI({
      f  <- summary_data()$fish
      tp <- f[predation_tag == TRUE & tag_outcome != ""]
      bad <- sum(tp$tag_outcome %in% c("Missed trigger (should have triggered)",
                                       "False trigger (triggered, should not have)"))
      tile <- function(value, label, colour = "#00393f")
        div(class = "ra-tile", style = paste0("border-top-color:", colour), tags$b(value), span(label))
      div(class = "ra-tiles",
          tile(sprintf("%d / %d", sum(f$reviewed), nrow(f)), "fish reviewed"),
          tile(sum(f$fate == "Alive / moved on"), "alive / moved on", fate_cols[["Alive / moved on"]]),
          tile(sum(f$fate == "Predated"), "predated", fate_cols[["Predated"]]),
          tile(sum(f$fate == "Dead - other/unknown cause"), "dead (other / unknown)", fate_cols[["Dead - other/unknown cause"]]),
          tile(sum(f$fate %in% c("Unknown", "Not set")), "unknown or not set", fate_cols[["Unknown"]]),
          tile(if (nrow(tp) == 0) "\u2013" else sprintf("%d of %d", bad, nrow(tp)), "predation tags malfunctioned"))
    })
    
    # One stacked bar of fates per release site, plus a legend
    output$sum_fatebars <- renderUI({
      f <- summary_data()$fish
      lev <- names(fate_cols)
      bars <- lapply(sort(unique(f$release_site)), function(site) {
        n <- f[release_site == site, .N, by = fate][match(lev, fate)][!is.na(N)]
        tot <- sum(n$N)
        div(class = "ra-fbar",
            div(class = "ra-fbar-lab", sprintf("%s (%d fish)", site, tot)),
            div(class = "ra-stack",
                lapply(seq_len(nrow(n)), function(i)
                  tags$i(style = sprintf("flex:%d;background:%s", n$N[i], fate_cols[[n$fate[i]]]),
                         title = sprintf("%s: %d", n$fate[i], n$N[i]), n$N[i]))))
      })
      tagList(div(class = "ra-leg", lapply(lev, function(l) span(tags$i(style = paste0("background:", fate_cols[[l]])), l))),
              bars)
    })
    
    output$sum_fate      <- renderTable(summary_tables()$fate)
    output$sum_tag_perf  <- renderTable(summary_tables()$tag_perf)
    output$sum_migration <- renderTable(summary_tables()$migration)
    output$sum_pauses    <- renderTable(summary_tables()$pauses, digits = 1)
    output$sum_v3_predated <- renderUI(helpText(sprintf(
      "V3 tags (no predation tag) judged predated: %d", summary_tables()$v3_predated)))
    
    # How far did they get: one release site at a time, with bars
    output$reach_site_ui <- renderUI({
      sites <- sort(unique(run()$residency$release_site))          # sites in this run
      radioButtons("reach_site", NULL, choices = sites, selected = sites[1], inline = TRUE)
    })
    output$sum_reach <- renderUI({
      req(input$reach_site)
      r <- summary_tables()$reach[release_site == input$reach_site]
      n_rel <- summary_data()$n_released[release_site == input$reach_site, N]
      if (nrow(r) == 0) return(helpText("No fish from this site reached a station yet."))
      rows <- lapply(seq_len(nrow(r)), function(i) {
        share <- r$`Fish reached`[i] / n_rel
        tags$tr(tags$td(r$station[i]), tags$td(sprintf("%.1f", r$river_km[i])),
                tags$td(class = "bar", tags$i(style = sprintf("width:%.1f%%", 100 * share))),
                tags$td(sprintf("%d (%.0f%%)", r$`Fish reached`[i], 100 * share)),
                tags$td(sprintf("%.1f", r$`Median days from release`[i])))
      })
      tags$table(class = "ra-reach",
                 tags$thead(tags$tr(tags$th("Station"), tags$th("km"), tags$th(""),
                                    tags$th(sprintf("Fish reached (of %d)", n_rel)),
                                    tags$th("Median days from release"))),
                 tags$tbody(rows))
    })
    
    # ---- Compare tab: original vs reviewed ----
    compare <- reactive({
      req(input$tabs == "Compare")
      .ra_compare_review(run(), decisions(), fish_review(), summary_data())
    })
    output$cmp_tiles <- renderUI({
      t <- compare()$totals
      tile <- function(value, label, colour = "#00393f")
        div(class = "ra-tile", style = paste0("border-top-color:", colour), tags$b(value), span(label))
      div(class = "ra-tiles",
          tile(t$marked_false, "events marked false (left out)"),
          tile(t$flags_resolved, "possibly false events decided"),
          tile(t$flags_open, "possibly false events still open", "#9a4a00"),
          tile(t$marked_unsure, "events marked unsure"),
          tile(compare()$n_fish_changed, "fish changed by the review", "#0086a5"))
    })
    output$cmp_site_ui <- renderUI({
      sites <- sort(unique(run()$residency$release_site))
      radioButtons("cmp_site", NULL, choices = sites, selected = sites[1], inline = TRUE)
    })
    output$cmp_reach <- renderUI({
      req(input$cmp_site)
      r <- compare()$reach[release_site == input$cmp_site]
      n_rel <- summary_data()$n_released[release_site == input$cmp_site, N]
      if (nrow(r) == 0) return(helpText("No fish from this site reached a station."))
      rows <- lapply(seq_len(nrow(r)), function(i) {
        d <- r$reviewed[i] - r$original[i]
        tags$tr(tags$td(r$station[i]), tags$td(sprintf("%.1f", r$river_km[i])),
                tags$td(class = "bar",
                        tags$i(class = "orig", style = sprintf("width:%.1f%%", 100 * r$original[i] / n_rel)),
                        tags$i(class = "revd", style = sprintf("width:%.1f%%", 100 * r$reviewed[i] / n_rel))),
                tags$td(r$original[i]), tags$td(r$reviewed[i]),
                tags$td(class = if (d < 0) "ra-down", if (d == 0) "\u2013" else sprintf("%+d", d)))
      })
      tagList(div(class = "ra-leg",
                  span(tags$i(style = "background:#c9d4d4"), "Original"),
                  span(tags$i(style = "background:#257de0"), "Reviewed")),
              tags$table(class = "ra-reach",
                         tags$thead(tags$tr(tags$th("Station"), tags$th("km"), tags$th(""),
                                            tags$th("Original"), tags$th("Reviewed"), tags$th("Change"))),
                         tags$tbody(rows)))
    })
    output$cmp_fish <- renderUI({
      f <- head(compare()$fish, 50)
      if (nrow(f) == 0) return(helpText("No fish changed yet."))
      rows <- lapply(seq_len(nrow(f)), function(i) {
        tags$tr(class = "ra-click", `data-id` = f$tag_id[i],
                onclick = "Shiny.setInputValue('cmp_pick', this.dataset.id, {priority: 'event'})",
                tags$td(tags$b(f$tag_id[i])), tags$td(f$fate[i]), tags$td(f$n_false[i]),
                tags$td(sprintf("%s (%.1f km)", f$orig_last[i], f$orig_km[i])),
                tags$td(if (is.na(f$rev_km[i])) "\u2013" else sprintf("%s (%.1f km)", f$rev_last[i], f$rev_km[i])),
                tags$td(class = if (f$n_lost[i] > 0) "ra-down", f$lost[i]))
      })
      tagList(tags$table(class = "ra-reach",
                         tags$thead(tags$tr(tags$th("Fish"), tags$th("Fate"), tags$th("Events marked false"),
                                            tags$th("Furthest station: original"), tags$th("Reviewed"),
                                            tags$th("Stations no longer reached"))),
                         tags$tbody(rows)),
              if (nrow(compare()$fish) > 50)
                helpText(sprintf("Showing the 50 most changed of %d fish.", nrow(compare()$fish))))
    })
    # ---- Compare: run vs run / build vs build ----
    runs_cmp <- reactive({
      req(input$tabs == "Compare", input$cmp_run_a, input$cmp_run_b)
      if (input$cmp_run_a == input$cmp_run_b) return(NULL)
      compare_runs(project_dir, input$cmp_run_a, input$cmp_run_b,
                   use_reviewed = isTRUE(input$cmp_reviewed), drop_flagged = isTRUE(input$cmp_drop_flagged))
    })
    output$runs_body <- renderUI({
      if (length(runs) < 2) {
        return(helpText(HTML("Only one run in <b>Output/</b> so far. Make a second run with your run script",
                             "(e.g. <code>data_set = \"Med_filter\"</code> and a new <code>run_name</code>), then reopen the app.")))
      }
      cm <- runs_cmp()
      if (is.null(cm)) return(helpText("Choose two different runs."))
      a <- cm$run_a; b <- cm$run_b
      # Overview
      ov <- cm$overview
      ov_tab <- tags$table(class = "ra-reach",
                           tags$thead(tags$tr(tags$th(""), tags$th(a), tags$th(b))),
                           tags$tbody(lapply(seq_len(nrow(ov)), function(i)
                             tags$tr(tags$td(ov$Item[i]), tags$td(ov[[a]][i]), tags$td(ov[[b]][i])))))
      # Stations, one release site at a time (the Compare tab's site buttons)
      st <- cm$stations
      if (!is.null(input$cmp_site) && input$cmp_site %in% st$release_site) st <- st[release_site == input$cmp_site]
      mx <- max(c(st$fish_a, st$fish_b, 1))
      st_rows <- lapply(seq_len(nrow(st)), function(i) {
        d <- st$change[i]
        tags$tr(tags$td(st$station[i]), tags$td(sprintf("%.1f", st$river_km[i])),
                tags$td(class = "bar",
                        tags$i(class = "run-a", style = sprintf("width:%.1f%%", 100 * st$fish_a[i] / mx)),
                        tags$i(class = "run-b", style = sprintf("width:%.1f%%", 100 * st$fish_b[i] / mx))),
                tags$td(st$fish_a[i]), tags$td(st$fish_b[i]),
                tags$td(class = if (d < 0) "ra-down" else if (d > 0) "ra-up", if (d == 0) "\u2013" else sprintf("%+d", d)))
      })
      # Fish that differ
      f <- cm$fish[differs == TRUE]
      fshow <- head(f, 50)
      f_rows <- lapply(seq_len(nrow(fshow)), function(i) {
        far <- function(s, k) if (is.na(k)) "\u2013" else sprintf("%s (%.1f km)", s, k)
        tags$tr(class = "ra-click", `data-id` = fshow$tag_id[i],
                onclick = "Shiny.setInputValue('cmp_pick', this.dataset.id, {priority: 'event'})",
                tags$td(tags$b(fshow$tag_id[i])),
                tags$td(sprintf("%d / %d", fshow$events_a[i], fshow$events_b[i])),
                tags$td(sprintf("%d / %d", fshow$possibly_false_a[i], fshow$possibly_false_b[i])),
                tags$td(far(fshow$furthest_a[i], fshow$furthest_km_a[i])),
                tags$td(far(fshow$furthest_b[i], fshow$furthest_km_b[i])),
                tags$td(class = if (nzchar(fshow$only_in_a[i])) "ra-down", fshow$only_in_a[i]),
                tags$td(class = if (nzchar(fshow$only_in_b[i])) "ra-up", fshow$only_in_b[i]))
      })
      tagList(
        div(class = "ra-sub", "Overview"), ov_tab,
        div(class = "ra-sub", "Fish reached each station"),
        div(class = "ra-leg", span(tags$i(style = "background:#00393f"), paste("A:", a)),
            span(tags$i(style = "background:#23becc"), paste("B:", b))),
        tags$table(class = "ra-reach",
                   tags$thead(tags$tr(tags$th("Station"), tags$th("km"), tags$th(""), tags$th("A"), tags$th("B"),
                                      tags$th("B \u2212 A"))),
                   tags$tbody(st_rows)),
        div(class = "ra-sub", sprintf("Fish that differ (%d)", nrow(f))),
        helpText("Click a fish to open it in Review (in the run chosen at the top)."),
        tags$table(class = "ra-reach",
                   tags$thead(tags$tr(tags$th("Fish"), tags$th("Events A / B"), tags$th("Possibly false A / B"),
                                      tags$th("Furthest A"), tags$th("Furthest B"),
                                      tags$th("Stations only in A"), tags$th("Stations only in B"))),
                   tags$tbody(f_rows)),
        if (nrow(f) > 50) helpText(sprintf("Showing 50 of %d; the CSVs have them all.", nrow(f))))
    })
    # Copy review decisions from Run A to Run B (asks first)
    observeEvent(input$carry_btn, {
      a <- input$cmp_run_a; b <- input$cmp_run_b
      if (a == b) { showNotification("Choose two different runs first.", type = "warning"); return() }
      showModal(modalDialog(
        title = "Copy review decisions",
        HTML(sprintf(paste("Copy the decisions and fates from <b>%s</b> to <b>%s</b>?<br><br>",
                           "An event in %s gets a decision when it overlaps decided events of %s on the same",
                           "fish and receiver and they agree. When they disagree it is marked <b>Re-check</b>.",
                           "Decisions already made in %s are kept, and nothing in %s changes."),
                     htmltools::htmlEscape(a), htmltools::htmlEscape(b), htmltools::htmlEscape(b),
                     htmltools::htmlEscape(a), htmltools::htmlEscape(b), htmltools::htmlEscape(a))),
        footer = tagList(modalButton("Cancel"), actionButton("carry_go", "Copy decisions", class = "btn-primary")),
        easyClose = TRUE))
    })
    observeEvent(input$carry_go, {
      removeModal()
      res <- carry_decisions(project_dir, input$cmp_run_a, input$cmp_run_b)
      s <- res$summary
      showNotification(sprintf("Copied %d decisions and %d fates to %s; %d events to re-check.",
                               s$events_carried, s$fates_carried, s$to_run, s$events_to_recheck), duration = 10)
      if (input$run == input$cmp_run_b) {                      # reviewing the run that changed: re-read
        decisions(.ra_read_decisions(run_dir())); fish_review(.ra_read_fish_review(run_dir()))
        recheck(.ra_read_recheck(run_dir()))
      }
    })
    
    observeEvent(input$write_compare, {
      cm <- runs_cmp()
      if (is.null(cm)) { showNotification("Choose two different runs first.", type = "warning"); return() }
      files <- write_compare_runs(project_dir, cm$run_a, cm$run_b, isTRUE(input$cmp_reviewed),
                                  isTRUE(input$cmp_drop_flagged), cmp = cm)
      showNotification(paste("Comparison written to", dirname(files[1])), duration = 8)
    })
    
    # Clicking a fish opens it in the Review tab (through the leaving-fish check)
    observeEvent(input$cmp_pick, {
      updateTabsetPanel(session, "tabs", selected = "Review")
      go_to_fish(input$cmp_pick)
    })
    
    observeEvent(input$write_summary, {
      st  <- summary_tables()
      out <- file.path(run_dir(), "summary")
      dir.create(out, showWarnings = FALSE)
      for (nm in c("progress", "fate", "tag_perf", "migration", "reach", "pauses")) {
        fwrite(st[[nm]], file.path(out, paste0(nm, ".csv")))
      }
      showNotification(paste("Summary CSVs written to", out))
    })
    observeEvent(input$write_reviewed, {
      files <- write_reviewed_outputs(project_dir, input$run, run = run())
      showNotification(paste("Reviewed outputs written to", dirname(files[1])), duration = 8)
    })
    
    # ---- Fate location and predation tag check ----
    point_row <- reactive(.ra_point_row(fish_events_dec(), decisions(), input$fish))
    fate_row  <- reactive(.ra_fate_point(fish_events_dec(), input$fate, point_row()))
    
    output$fate_summary <- renderUI({
      req(input$fish %in% fish_ids())
      i <- fate_row()
      if (is.na(i)) return(NULL)
      e <- fish_events_dec()[i]
      helpText(sprintf("At %s (%.1f km), %s%s.", e$station, e$river_km,
                       format(e$event_start, "%b %d %H:%M", tz = run()$settings$local_tz),
                       if (!is.na(point_row())) " (chosen)" else ""))
    })
    
    output$pred_info <- renderUI({
      req(input$fish %in% fish_ids())
      evd <- fish_events_dec()
      tg  <- run()$inputs$tags[tag_id == input$fish]
      v3d <- any(evd$predated) || ("pred_id" %in% names(tg) && !is.na(tg$pred_id[1]))
      if (!v3d) return(helpText("Not a predation tag."))
      pred  <- evd[predated == TRUE]
      n_f   <- sum(pred$event_decision == "false")
      first <- pred[event_decision != "false"][order(event_start)][1]
      outcome <- .ra_trigger_outcome(evd, input$fate, TRUE)
      HTML(paste0(
        if (nrow(pred) == 0) "No predation-ID detections." else
          sprintf("Predation-ID detections: <b>%d real</b>, %d marked false.", nrow(pred) - n_f, n_f),
        if (nrow(pred) > n_f) sprintf("<br>First real: <b>%s, %s</b>", htmltools::htmlEscape(first$station),
                                      format(first$event_start, "%b %d %H:%M", tz = run()$settings$local_tz)) else "",
        "<br><br>", if (outcome == "") "<i>Choose a fate to see how the tag did.</i>" else
          paste0("Tag: <b>", outcome, "</b>")))
    })
    
    # Use the selected event as the fate location (or go back to the automatic one)
    observeEvent(input$set_point, {
      rows <- selected()
      if (length(rows) == 0) { showNotification("Click an event on the plot first.", type = "warning"); return() }
      if (!input$fate %in% c("Predated", "Dead - other/unknown cause")) {
        showNotification("Choose Predated or Dead as the fate first.", type = "warning"); return()
      }
      if (!nzchar(trimws(input$reviewer))) {
        showNotification("Enter your name under Reviewer first.", type = "warning"); return()
      }
      ev <- fish_events()[rows][order(event_start)][1]                 # earliest selected event
      .ra_add_decisions(run_dir(), ev, input$fish, "point", "set",
                        reviewer = trimws(input$reviewer), tz = run()$settings$local_tz)
      decisions(.ra_read_decisions(run_dir()))
      showNotification("Fate location set.")
    })
    observeEvent(input$clear_point, {
      if (is.na(point_row())) { showNotification("The location is already automatic."); return() }
      .ra_add_decisions(run_dir(), fish_events()[1], input$fish, "point", "cleared",
                        reviewer = trimws(input$reviewer), tz = run()$settings$local_tz)
      decisions(.ra_read_decisions(run_dir()))
      showNotification("Fate location back to automatic.")
    })
    
    # Fill the chip of the selected event(s)' current decision (none if mixed or undecided)
    observe({
      evd  <- fish_events_dec()
      rows <- selected()
      rows <- rows[rows <= nrow(evd)]                 # ignore rows left over from the previous fish
      d <- unique(evd$event_decision[rows])
      session$sendCustomMessage("ra_chips",
                                if (length(d) == 1 && isTRUE(d != "")) paste0("dec_", d) else "")
    })
    
    # What is selected, in words
    output$selected_text <- renderText({
      rows <- selected()
      if (length(rows) == 0) return("Click a point on the plot to select its event(s).")
      ev <- fish_events()[rows]
      sprintf("Selected: %s, %s (%d receiver event%s)", ev$station[1],
              format(min(ev$event_start), "%b %d %H:%M", tz = run()$settings$local_tz),
              length(rows), if (length(rows) > 1) "s" else "")
    })
    
    # Selected rows of fish_events(): set by clicking the plot, cleared when the
    # fish or the plot level changes
    selected <- reactiveVal(integer(0))
    observeEvent(list(input$fish, input$by_station), selected(integer(0)))
    observeEvent(input$plot_click, {
      selected(.ra_clicked_rows(fish_events(), input$plot_click, input$by_station))
    })
    
    # Previous / next event: buttons or the left / right arrow keys
    step_event <- function(by) selected(.ra_step_rows(fish_events(), selected(), input$by_station, by))
    observeEvent(input$ev_prev,        step_event(-1))
    observeEvent(input$ev_next,        step_event(+1))
    observeEvent(input$key_prev_event, step_event(-1))
    observeEvent(input$key_next_event, step_event(+1))
    
    # Station colours as on the plot (mobile red taken out when there is mobile data)
    colours <- reactive(.rm_station_colours(run()$inputs$receivers,
                                            avoid = if (!is.null(run()$mobile)) "#F6222E"))
    
    output$events_title <- renderText({
      ev <- fish_events()
      sprintf("Events: %s   (%d events, %d possibly false)", input$fish, nrow(ev), sum(ev$false_event))
    })
    output$events <- renderTable(.ra_events_display(fish_events_dec(), run()$settings$local_tz,
                                                    selected(), colours(), fate_row = fate_row()),
                                 striped = FALSE, hover = TRUE, spacing = "s",
                                 sanitize.text.function = identity)
    
  }
  
  shinyApp(ui, server)
}
