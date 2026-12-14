# EconAnalysis

Economic analysis of US West Coast CPS fisheries (Pacific sardine, Northern anchovy, Market squid, Pacific mackerel, etc.).

## Papers

- **`Papers/Landings/`**: Landings paper (CJFAS). How species availability and regulations affect landings of CPS species.
- **`Papers/Participation/`**: Participation paper (Ecological Economics). Nested logit / DCM for vessel location and target-species decisions using PacFIN data across vessel clusters c4–c7. See [Papers/Participation/README.md](Papers/Participation/README.md).
- **`Papers/FuturePredictions/`**: Paper in progress. Links species distribution models, participation and landings models to project the harvest of a fleet segment under climate change.

## Shared

- **`Shared/`**: Resources shared across papers: `Data/`, `Functions/`, `MMSI/`, `Documents/`, `GameTheory/`, `Figures/`.

## Archive

- **`Archive/`**: Old or auxiliary code: `AtlantisEcon/`, `Other_code/`, `EconProject.mmp`.

## Confidential data

This repository is public. Confidential data (PacFIN fish tickets, state logbooks, and any file with real vessel identifiers) must never be committed. Keep those files on local disk and list them in `.gitignore`. Use anonymized vessel IDs in any output that is committed.

## Portable paths with `here()`

All R scripts in `Papers/Participation/code/R/estimation/main/` use the [`here`](https://here.r-lib.org/) package, anchored at `EconAnalysis.Rproj` (the repository root). This makes the scripts portable across machines: there is no need to edit `setwd("D:/...")` when switching computers.

Standard pattern at the top of each script:

```r
library(here)
part_dir      <- here::here("Papers", "Participation")
data_dir      <- file.path(part_dir, "data")
sdm_dir       <- file.path(part_dir, "code", "SDMs")
apollo_dir    <- file.path(part_dir, "Results", "apollo")
pred_dir      <- file.path(part_dir, "Results", "predictions")
r_output_dir  <- file.path(part_dir, "Results", "r_output")
shared_dir    <- here::here("Shared")  # scenarios / shared data only
setwd(part_dir)
```

**Requirement:** open R through `EconAnalysis.Rproj` (or keep the working directory inside the repository) so that `here()` finds the root.

## Reorganization (2026-04-22)

The flat layout (~25 folders at the root) was migrated to `Papers/` + `Shared/` + `Archive/`. The `Participation/` folder in particular was reorganized and old files were removed (717 MB → 97 MB in `r_output/`). See the paper's README for details.
