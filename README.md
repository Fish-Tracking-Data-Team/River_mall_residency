# River_mall_residency

Build residency tables and **rivermall plots** (river km against time, one plot per fish)
from acoustic telemetry detections, and review them in an interactive Shiny app.

## What's in here

| Path | What it is |
|---|---|
| `R/residency_functions.R` | Building residency events, reading the inputs workbook, mobile detections, `plot_rivermall_fish()` |
| `R/review_app.R` | The review app: mark events real/false/unsure, fates, predation tag check, suggestions, Summary and Compare tabs, reviewed outputs |
| `<Project>/` | One folder per study, with its run script (e.g. `<Project>_residency.R`). Data and outputs stay local (see below). |

Shared helper functions come from **TelemetryHelpeR**
(`Fish-Tracking-Data-Team/TelemetryHelpeR`), sourced from
`~/Fish Tracking/Fish-Tracking-Data-Team/TelemetryHelpeR/R/Functions.R`.

## Setup

R packages: `data.table`, `ggplot2`, `readxl`, `shiny`, `bslib`, `htmltools`.
Raw receiver files are read with **FathomR** (in-house).

Open `River_mall_residency.Rproj` so paths are relative to this folder.

## Make a run

1. In the project's run script, set the run settings (`run_name`, `data_set`, gaps, study dates, etc.).
2. Run the script. It writes `<Project>/Output/<run_name>/`: `residency.rds`, `settings.csv` and the plots.

## Review a run

```r
source("~/Fish Tracking/Fish-Tracking-Data-Team/TelemetryHelpeR/R/Functions.R")
source("R/residency_functions.R")
source("R/review_app.R")
review_app("<Project>")
```

- Decisions are saved in the run folder (`review_decisions.csv`, `fish_review.csv`) as an
  append-only log. The residency table itself is never changed.
- **Summary** tab: fates, tag performance, reach, migration time. **Write reviewed outputs**
  writes `Output/<run>/reviewed/` (`residency_reviewed.csv`, `fish_reviewed.csv`, ...).
- **Compare** tab: original vs reviewed, run vs run, build vs build; **Copy review A → B**
  carries decisions to another run (unclear ones are marked *Re-check*).
- Suggested decisions (rules in `.RA_SUGGEST`) are only suggestions until accepted.

## Data policy

Customer data is **never committed**: `Output/`, `Data_Raw/`, `Data_Processed/`,
`Receiver_Files/`, spreadsheets, CSV/RDS, KML and videos are in `.gitignore`.
Keep API keys in `~/.Renviron`, never in scripts.