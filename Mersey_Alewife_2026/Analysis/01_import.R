library(tidyverse)
library(FathomR)

# ---- Fathom files: parsed with parse_fathom_files() -------------------
import_fathom_dets <- function(vdat_path = "Mersey_Alewife_2026/Data_Raw", rec_type = "det") {
  
  parse_fathom_files(directory_path = vdat_path,
                     output = "env",
                     rec_type = rec_type)
  
  det <- det |> arrange(Time)
  
  return(det)
}

import_fathom_dets()

det <- det |> arrange(Time)

saveRDS(det, "Mersey_Alewife_2026/Data_Processed/det.rds")



