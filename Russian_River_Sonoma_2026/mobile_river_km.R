# ============================================================================
# Russian River Sonoma 2026 – river km for mobile detections
# ----------------------------------------------------------------------------
# Uses a river path drawn in Google Earth (river_path.kml, drawn from the
# release point = 0 km) to give every mobile detection a river km:
#   1. read the path, 2. turn it into a "ruler" (a point every 10 m with its
#   distance along the path), 3. snap each detection to the nearest ruler
#   point and take its river km.
# Output: a small table of mobile detections with river km, read by the
# run script to add mobile finds to the rivermall plots.
# ============================================================================

library(data.table)
library(readxl)

source("~/Fish Tracking/Fish-Tracking-Data-Team/TelemetryHelpeR/R/Functions.R") 
source("R/residency_functions.R")   

# ------------------------ Functions  ----------------------------

#' Read the first path (LineString) from a Google Earth .kml file.
#' @param kml_file  path to the .kml
#' @return table of longitude / latitude, in the order the path was drawn
read_kml_path <- function(kml_file) {
  txt    <- paste(readLines(kml_file, warn = FALSE), collapse = " ")
  coords <- regmatches(txt, regexpr("(?s)<LineString>.*?<coordinates>(.*?)</coordinates>", txt, perl = TRUE))
  if (length(coords) == 0) stop("No <LineString> path found in ", kml_file, call. = FALSE)
  coords <- sub("(?s).*<coordinates>(.*?)</coordinates>.*", "\\1", coords, perl = TRUE)
  pts    <- strsplit(trimws(coords), "\\s+")[[1]]           # "lon,lat,alt" "lon,lat,alt" ...
  xyz    <- do.call(rbind, strsplit(pts, ","))
  data.table(longitude = as.numeric(xyz[, 1]), latitude = as.numeric(xyz[, 2]))
}

#' Turn a path into a river-km "ruler": a point every step_m metres along it,
#' with its distance from the first point (0 km).
#' @param path    table of latitude / longitude (from read_kml_path)
#' @param step_m  spacing of ruler points in metres
#' @return table of latitude, longitude, river_km
make_river_ruler <- function(path, step_m = 10) {
  # length of each straight piece between the points you clicked
  seg_m <- haversine(head(path$latitude, -1), head(path$longitude, -1),
                     path$latitude[-1],       path$longitude[-1])
  ruler <- rbindlist(lapply(seq_along(seg_m), function(i) {
    n <- max(1, ceiling(seg_m[i] / step_m))               # how many pieces this segment needs
    f <- (seq_len(n) - 1) / n                             # 0, 1/n, 2/n ... along the segment
    data.table(latitude  = path$latitude[i]  + f * (path$latitude[i + 1]  - path$latitude[i]),
               longitude = path$longitude[i] + f * (path$longitude[i + 1] - path$longitude[i]),
               along_m   = sum(seg_m[seq_len(i - 1)]) + f * seg_m[i])
  }))
  # add the very last point of the path
  ruler <- rbind(ruler, data.table(latitude  = tail(path$latitude, 1),
                                   longitude = tail(path$longitude, 1),
                                   along_m   = sum(seg_m)))
  ruler[, river_km := along_m / 1000]
  ruler[, along_m := NULL][]
}

#' For each point, the river km of the nearest ruler point and how far away it is.
#' @param lat, lon  vectors of latitude / longitude to snap
#' @param ruler     from make_river_ruler()
#' @return table of river_km and dist_to_path_m (one row per point)
snap_to_ruler <- function(lat, lon, ruler) {
  res <- lapply(seq_along(lat), function(i) {
    d <- haversine(lat[i], lon[i], ruler$latitude, ruler$longitude)
    k <- which.min(d)
    c(ruler$river_km[k], d[k])
  })
  res <- do.call(rbind, res)
  data.table(river_km = round(res[, 1], 3), dist_to_path_m = round(res[, 2], 1))
}

# ============================================================================
# Run
# ============================================================================

# ---- CONFIG ----
project_dir     <- "Russian_River_Sonoma_2026"
local_tz        <- "America/Los_Angeles"
path_file       <- file.path(project_dir, "river_path.kml")
inputs_file     <- file.path(project_dir, "rivermall_inputs.xlsx")
mobile_file     <- file.path(project_dir, "2025-12-22__ReceiverAndReleaseInformationAndMobileTracking_Innovasea_USE_V1.xlsx")
mobile_sheet    <- "MobileDetections"
max_gps_diff_s  <- 60     # GPS fix more than this many seconds from the detection = position not trusted
max_path_dist_m <- 250    # detection further than this from the river path = river km not trusted
out_file        <- file.path(project_dir, "Data_Processed", "mobile_detections_rkm.rds")
log_file        <- file.path(project_dir, "Data_Processed", "mobile_detections_log.txt")

# Every message from here to the end of step 5 prints to the screen AND is
# saved to log_file 
log_lines <- c(paste("Mobile detections | Created:", format(Sys.time(), "%Y-%m-%d %H:%M")), "")
withCallingHandlers({
  
  # ---- 1. River path -> ruler ----
  path  <- read_kml_path(path_file)
  ruler <- make_river_ruler(path)
  message("River path: ", nrow(path), " points, ", round(max(ruler$river_km), 1), " km")
  
  # ---- 2. Read the mobile detections ----
  # Times in the sheet are local; read_excel labels them UTC, so force_tz()
  # says "these clock times are local", then we store them as UTC like everything else.
  mob <- as.data.table(read_excel(mobile_file, sheet = mobile_sheet, guess_max = 20000))
  mob <- mob[, .(track       = as.character(Track),
                 pass        = Pass,
                 receiver_sn = as.character(SerialNumber),
                 hr_id       = as.character(TagID),
                 time        = with_tz(force_tz(DetectDateTime_Local, local_tz), "UTC"),
                 gps_diff_s  = Diff_Final,                  # seconds between detection and GPS fix
                 latitude    = Point_Y,
                 longitude   = Point_X)]
  message("Read ", nrow(mob), " mobile detections")
  
  # ---- 3. Match each detection to a fish ----
  # Same rule as the fixed receivers: own ID = predated FALSE, predation ID = TRUE.
  tags   <- read_rivermall_inputs(inputs_file, tz = local_tz)$tags
  lookup <- rbind(tags[, .(hr_id, tag_id, release_site, predated = FALSE)],
                  tags[!is.na(pred_id), .(hr_id = pred_id, tag_id, release_site, predated = TRUE)])
  mob <- lookup[mob, on = "hr_id"]
  
  not_found <- mob[is.na(tag_id), unique(hr_id)]
  if (length(not_found) > 0) message("Not a study tag (dropped): ", paste(not_found, collapse = ", "))
  mob <- mob[!is.na(tag_id)]
  mob[, hr_id := NULL]
  
  # ---- 4. River km for each detection, flag doubtful positions ----
  mob <- cbind(mob, snap_to_ruler(mob$latitude, mob$longitude, ruler))
  
  # position_flag: NA = fine; otherwise why the position / river km may be wrong
  mob[, position_flag := fcase(
    abs(gps_diff_s) > max_gps_diff_s & dist_to_path_m > max_path_dist_m, "GPS time + far from path",
    abs(gps_diff_s) > max_gps_diff_s,                                    "GPS time",
    dist_to_path_m > max_path_dist_m,                                    "Far from path",
    default = NA_character_)]
  
  # One message per fish / receiver / pass / issue
  flagged <- mob[!is.na(position_flag),
                 .(from   = format(min(time), "%b %d %H:%M", tz = local_tz),
                   to     = format(max(time), "%H:%M",       tz = local_tz),
                   n      = .N,
                   gps_s  = max(abs(gps_diff_s)),
                   dist_m = max(dist_to_path_m)),
                 by = .(tag_id, receiver_sn, track, pass, position_flag)]
  if (nrow(flagged) == 0) message("No doubtful positions")
  for (i in seq_len(nrow(flagged))) {
    f <- flagged[i]
    message(sprintf("%s | %s | Track %s pass %s | %s-%s | %d detection(s) | %s (GPS up to %s s off, up to %s m from path)",
                    f$tag_id, f$receiver_sn, f$track, f$pass, f$from, f$to, f$n,
                    f$position_flag, f$gps_s, f$dist_m))
  }
  
  # ---- 5. Save ----
  setorder(mob, tag_id, time)
  dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
  saveRDS(mob, out_file)
  message("Saved ", nrow(mob), " mobile detections (", uniqueN(mob$tag_id), " fish; ",
          sum(mob$predated), " on predation IDs; ", sum(!is.na(mob$position_flag)), " positions flagged). ",
          "Furthest from the river path: ", max(mob$dist_to_path_m), " m")
  
}, message = function(m) log_lines <<- c(log_lines, sub("\n$", "", conditionMessage(m))))

writeLines(log_lines, log_file)