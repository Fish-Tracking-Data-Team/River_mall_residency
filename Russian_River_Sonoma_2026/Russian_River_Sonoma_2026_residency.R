# ============================================================================
# Russian River - Sonoma County 2025 Data (analyzed in 2026)
# 998 V3-HR Tags 
# First Pass: 401 tags released at Dry River Creek (with HR files with filter High, Med + none)
# ----------------------------------------------------------------------------
# One script per project: set the CONFIG block, then run top to bottom to generate
# residency table (built from detections data OR read from residency file).
#
# Run from the Rivermall_Plots R project (paths are relative to it).
# ============================================================================

shared_functions <- "~/Fish Tracking/Fish-Tracking-Data-Team/TelemetryHelpeR/R/Functions.R"
source(shared_functions)
source("R/residency_functions.R")   

# ============================================================================
# CONFIG
# ============================================================================
project_dir      <- "Russian_River_Sonoma_2026"
local_tz         <- "America/Los_Angeles"
run_name         <- "High_filter_DryCreek"       # your name for this run = its folder in Output/
data_set         <- "High_filter"       # NULL = Data_Raw/ or name of receiver file locations

# ---- Residency ----
residency_source <- "build"             # "build" = from detections, 
                                        # "file" = output exists from Dale's software
release_sites    <- c("Dry Creek")      # NULL = all release sites; or e.g. c("Dry Creek", "Mill Creek")


# Used by both routes
min_detections   <- 2            # events with fewer detections are flagged false (kept, not removed)

# Used when residency_source = "build"
inputs_file      <- file.path(project_dir, "rivermall_inputs.xlsx")          # receivers / releases / tags
gap_s            <- 3600         # seconds a tag must be quiet before a new event starts there
dedup_s          <- 4            # same-receiver detections closer than this are duplicates
study_start      <- as.POSIXct("2025-04-15 12:00:00", tz = local_tz)  
study_end        <- as.POSIXct("2025-07-09 12:00:00", tz = local_tz)  
rebuild_residency <- FALSE       # TRUE = rebuild even if settings match (use when the data or inputs workbook changed)

# Used when residency_source = "file"
residency_file   <- list.files(project_dir, pattern = "^Out_Residency.*\\.csv$", full.names = TRUE)[1]
spec_file        <- list.files(project_dir, pattern = "^IN_.*Specs\\.xlsx$", full.names = TRUE)[1]

# ---- Plots ----
make_plots       <- TRUE
plot_tags        <- NULL             # NULL = every fish; or c("ID") for specific fish
plot_ranges      <- c("fish")        # zoomed to each "fish", and/or the whole "study" period
plot_levels      <- c("station")     # events per receiver, and/or merged per station
mobile_file      <- file.path(project_dir, "Data_Processed", "mobile_detections_rkm.rds")  # NULL = no mobile detections
mobile_colour    <- "#F6222E"     # red diamonds; taken out of the receiver colours

# ---- Paths (built from data_set and run_name – no need to edit) ----
raw_dir       <- if (is.null(data_set)) file.path(project_dir, "Data_Raw")       else file.path(project_dir, "Data_Raw", data_set)
proc_dir      <- if (is.null(data_set)) file.path(project_dir, "Data_Processed") else file.path(project_dir, "Data_Processed", data_set)
det_full_file <- file.path(proc_dir, "det.rds")        # FathomR output (huge)
det_slim_file <- file.path(proc_dir, "det_slim.rds")   # made once per data set, then reused
run_dir       <- file.path(project_dir, "Output", run_name)
plot_dir      <- file.path(run_dir, "Plots")
dir.create(proc_dir, showWarnings = FALSE, recursive = TRUE)   # e.g. Data_Processed/High_filter/

# ============================================================================
# STEP 1 – RESIDENCY TABLE
# ============================================================================
# Everything this run makes goes in its own folder: Output/<run_name>/
dir.create(run_dir, showWarnings = FALSE, recursive = TRUE)
rds_file      <- file.path(run_dir, "residency.rds")
settings_file <- file.path(run_dir, "settings.csv")

# The settings that decide what the residency table looks like. Saved with the
# table, and compared next time to decide whether the saved table can be reused.
fmt_time <- function(x) if (is.null(x)) "" else format(x, "%Y-%m-%d %H:%M:%S", tz = local_tz)
settings <- data.table(
  residency_source = residency_source,
  residency_file   = if (residency_source == "file") basename(residency_file) else "",
  release_sites    = if (is.null(release_sites)) "" else paste(sort(release_sites), collapse = "; "),
  data_set         = if (is.null(data_set)) "" else data_set,
  gap_s            = gap_s,
  min_detections   = min_detections,
  dedup_s          = dedup_s,
  study_start      = fmt_time(study_start),
  study_end        = fmt_time(study_end),
  local_tz         = local_tz
)
settings <- settings[, lapply(.SD, as.character)]   # compare everything as text

# Can we reuse the saved table?
reuse <- FALSE
if (!rebuild_residency && file.exists(rds_file) && file.exists(settings_file)) {
  saved <- fread(settings_file, colClasses = "character")
  saved[is.na(saved)] <- ""
  is_same <- function(col) col %in% names(saved) && saved[[col]] == settings[[col]]
  changed <- names(settings)[!vapply(names(settings), is_same, logical(1))]
  if (length(changed) == 0) {
    reuse <- TRUE
  } else {
    message("Settings changed since this run was saved (", paste(changed, collapse = ", "), ") – rebuilding.")
  }
}

# Inputs workbook: needed to build, and (if it exists) gives the file route the
# same station names/labels and the full receiver list for the plots
inputs <- if (file.exists(inputs_file)) read_rivermall_inputs(inputs_file, tz = local_tz) else NULL

if (reuse) {
  residency <- readRDS(rds_file)
  message("Loaded saved residency table for run '", run_name, "'.")
  
} else {
  if (residency_source == "build") {
    # Uses det_slim.rds if it exists, else det.rds, else parses the raw folder.
    det <- load_detections(raw_dir, det_full_file, det_slim_file, inputs$tags)
    
    # Keep only fish from the chosen release site(s). Done after loading so the
    # saved det_slim.rds always holds every tag.
    if (!is.null(release_sites)) {
      keep_tags <- inputs$tags[release_site %in% release_sites, tag_id]
      det <- det[tag_id %in% keep_tags]
      message("Keeping ", length(keep_tags), " tags from: ", paste(release_sites, collapse = ", "))
    }
    
    residency <- build_residency(det, inputs,
                                 gap_s          = gap_s,
                                 min_detections = min_detections,
                                 dedup_s        = dedup_s,
                                 study_start    = study_start,
                                 study_end      = study_end)
  } else if (residency_source == "file") {
    residency <- read_residency_external(residency_file, input_path = spec_file,
                                         min_detections = min_detections)
    
    # Use the workbook's station names and labels (matched by receiver serial)
    if (!is.null(inputs)) {
      residency[inputs$receivers, on = "receiver_sn",
                `:=`(station = i.station, station_label = i.station_label)]
      
      if (!is.null(release_sites)) residency <- residency[release_site %in% release_sites]  
    }
  } else {
    stop("residency_source must be 'build' or 'file'.")
  }
  
  # ---- Save: CSV for people (local times), RDS for R (UTC), and the settings ----
  out <- copy(residency)
  out[, `:=`(event_start = format(lubridate::with_tz(event_start, local_tz), "%Y-%m-%d %H:%M:%S"),
             event_end   = format(lubridate::with_tz(event_end,   local_tz), "%Y-%m-%d %H:%M:%S"))]
  fwrite(out, file.path(run_dir, "residency.csv"))
  saveRDS(residency, rds_file)
  fwrite(settings, settings_file)
  message("Saved ", nrow(residency), " events for ", uniqueN(residency$tag_id), " fish to ", run_dir)
}

# ============================================================================
# STEP 2 – RIVERMALL PLOTS (one PNG per fish, named by tag_id)
# ============================================================================
if (make_plots) {
  
  # All receivers for the bottom row of dots (build route); file route uses the
  # stations in the residency table. One colour lookup for every plot.
  receivers <- if (!is.null(inputs)) inputs$receivers else unique(residency[, .(station, river_km)])
  # Mobile events (from mobile_river_km.R), grouped the same way as the fixed receivers
  mobile <- NULL
  if (!is.null(mobile_file)) {
    mobile <- build_mobile_events(readRDS(mobile_file), gap_s = gap_s, min_detections = min_detections)
  }
  colours   <- .rm_station_colours(receivers, avoid = if (!is.null(mobile)) mobile_colour)
  tags      <- if (is.null(plot_tags)) sort(unique(residency$tag_id)) else plot_tags
  
  for (lvl in plot_levels) {
    for (yr in plot_ranges) {
      dir_out <- file.path(plot_dir, lvl, yr)    # Output/<run_name>/Plots/receiver/fish/ etc.
      dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)
      for (tg in tags) {
        p <- plot_rivermall_fish(residency, tg, receivers, colours,
                                 tags = inputs$tags, 
                                 releases = inputs$releases,
                                 local_tz    = local_tz,
                                 y_range     = yr,
                                 study_start = study_start,
                                 study_end   = study_end,
                                 by_station  = (lvl == "station"),
                                 gap_s       = gap_s,
                                 mobile      = mobile,
                                 mobile_colour = mobile_colour)
        save_plot(p, paste0(tg, ".png"), dir_out, width = 16.5, height = 17)
      }
      message("Saved ", length(tags), " plots to ", dir_out)
    }
  }
}
