library(readxl)
library(lubridate)

path = "Mersey_Alewife_2026/Out_Residency_FORM1_1_Rcvr_-All Releases_05-19-2026 00 00 00_07-14-2026 08 30 00.xlsx"
header_row = 15

# Reads a residency Excel file and returns just the data rows.
read_residency <- function(path, header_row, tz = "America/Halifax") {
  
  
  # Read the whole sheet with no column names.
  # col_types = "text" reads every cell as text so nothing gets mangled.
  raw <- read_excel(path, col_names = FALSE, col_types = "text",
                    .name_repair = "minimal")  # stops a long "New names" message
  
  # Grab the column names from the header row
  headers <- as.character(raw[header_row, ])
  
  # Keep only the data rows (the ones with <99> in column A)
  dat <- raw[raw[[1]] == "<99>", ]
  
  # Put the column names on, and fix any odd names (spaces, brackets, etc.)
  names(dat) <- make.names(headers, unique = TRUE)
  
  # Everything is text right now, so let R work out which columns are numbers
  dat <- type.convert(dat, as.is = TRUE)
  
  # InTime and OutTime are Excel date numbers - turn them into real dates/times
  dat$InTime  <- as.POSIXct(dat$InTime  * 86400, origin = "1899-12-30", tz = "UTC")
  dat$OutTime <- as.POSIXct(dat$OutTime * 86400, origin = "1899-12-30", tz = "UTC")
  
  # Relabel the times with the file's time zone, without changing the clock time
  dat$InTime  <- force_tz(dat$InTime,  tz)
  dat$OutTime <- force_tz(dat$OutTime, tz)
  
  return(dat)
}

res <- read_residency()

rcvr_dist <- unique(res[, c("RcvrSN", "StructureLbl", "Distance.km.")])