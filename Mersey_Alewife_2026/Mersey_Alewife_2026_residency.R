# ============================================================================
# Mersey Alewife 2026
# 250 V3-HTI Tags - Residency Table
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
project_dir      <- "Mersey_Alewife_2026"
local_tz         <- "America/Halifax"
run_name         <- "No_det_filter"      # your name for this run = its folder in Output/
data_set         <- NULL                # NULL = Data_Raw/ itself; or "High_filter" etc.

# ---- Residency ----
residency_source <- "build"      # "build" = from detections, 
                                 # "file" = Out_Residency*.xlsx

# Used by both routes
min_detections   <- 2            # events with fewer detections are flagged false (kept, not removed)

# Used when residency_source = "build"
inputs_file      <- file.path(project_dir, "rivermall_inputs.xlsx")          # receivers / releases / tags
gap_s            <- 3600         # seconds a station must be quiet before a new event starts there
dedup_s          <- 0            # same-receiver detections closer than this are duplicates
study_start      <- as.POSIXct("2026-05-19 00:00:00", tz = local_tz)  # NULL = no limit
study_end        <- as.POSIXct("2026-07-14 08:30:00", tz = local_tz)
predation_tags   <- FALSE        # TRUE = tags carry a predation indicator (logic to be built)
rebuild_residency <- FALSE       # TRUE = rebuild even if settings match (use when the data or inputs workbook changed)

# Used when residency_source = "file"
residency_file   <- list.files(project_dir, pattern = "^Out_Residency.*\\.csv$", full.names = TRUE)[1]
spec_file        <- list.files(project_dir, pattern = "^IN_.*Specs\\.xlsx$", full.names = TRUE)[1]

# ---- Plots ----
make_plots       <- TRUE
plot_tags        <- NULL   # NULL = every fish; or e.g. c("2641-18", "3118-14")
plot_ranges      <- c("fish", "study")        # zoomed to each fish, and/or the whole study period
plot_levels      <- c("receiver")  # events per receiver, and/or merged per station

# ---- Paths (built from data_set and run_name – no need to edit) ----
raw_dir       <- if (is.null(data_set)) file.path(project_dir, "Data_Raw")       else file.path(project_dir, "Data_Raw", data_set)
proc_dir      <- if (is.null(data_set)) file.path(project_dir, "Data_Processed") else file.path(project_dir, "Data_Processed", data_set)
det_full_file <- file.path(proc_dir, "det.rds")        # FathomR output (huge)
det_slim_file <- file.path(proc_dir, "det_slim.rds")   # made once per data set, then reused
run_dir       <- file.path(project_dir, "Output", run_name)
plot_dir      <- file.path(run_dir, "Plots")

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
  colours   <- .rm_station_colours(receivers)
  tags      <- if (is.null(plot_tags)) sort(unique(residency$tag_id)) else plot_tags
  
  for (yr in plot_ranges) {
    dir_yr <- file.path(plot_dir, yr)            # Output/<run_name>/Plots/fish/ and /study/
    dir.create(dir_yr, showWarnings = FALSE, recursive = TRUE)
    for (tg in tags) {
      p <- plot_rivermall_fish(residency, tg, receivers, colours,
                               local_tz    = local_tz,
                               y_range     = yr,
                               study_start = study_start,
                               study_end   = study_end)
      save_plot(p, paste0(tg, ".png"), dir_yr, width = 16.5, height = 17)
    }
    message("Saved ", length(tags), " plots to ", dir_yr)
  }
}
