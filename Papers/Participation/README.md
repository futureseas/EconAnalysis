# Participation paper (Ecological Economics)

Nested logit / DCM for vessel participation and target-species decisions using PacFIN data across vessel clusters c4–c7.

## Main results

The main driver (out-of-sample tests and the base for several estimations) is:

**`code/R/estimation/main/nl_driver_allclusters.R`**

It feeds or estimates:

- `nl_structure_c{4..7}.R` (nested logit structure by cluster; plain lists, no paths)
- `nl_best_mean_avail_per_alternative*.R` (variants: 30 days, last day, structural breaks for closure/MHW, no unemployment, unique)
- `nl_elasticities*.R`, `nl_null.R`, `logit_tree.R`
- `scenario_heatwave*.R`, `scenario_dynamic_*.R` (scenarios)
- `n_logit_c4_RR.R`, `n_logit_c4_lastday_RR.R` (Apollo models for c4, R&R)

> **Note:** `n_logit_all_RR.R` (0 bytes) has no recoverable content in git: it was always committed empty. It is not the important script; the actual driver is `nl_driver_allclusters.R`.

## Portable paths with `here()` (2026-04-22)

All scripts in `code/R/estimation/main/` use `library(here)`, anchored at `EconAnalysis.Rproj` (the repository root). **There are no more hardcoded paths such as `setwd("D:/GitHub/...")`**: the scripts run the same on any machine as long as they are opened through the `.Rproj`.

Standard pattern that each script sets up at the top:

```r
library(here)
part_dir      <- here::here("Papers", "Participation")
data_dir      <- file.path(part_dir, "data")
sdm_dir       <- file.path(part_dir, "code", "SDMs")
apollo_dir    <- file.path(part_dir, "Results", "apollo")
pred_dir      <- file.path(part_dir, "Results", "predictions")
r_output_dir  <- file.path(part_dir, "Results", "r_output")
shared_dir    <- here::here("Shared")   # dynamic scenarios and heatwave_delta_pp only
setwd(part_dir)
```

### Where files are expected

| Variable | Contents |
|---|---|
| `data_dir` | `CPUE_index.rds`, `.dta` datasets, `BlockAreas/`, `Unemployment/` |
| `sdm_dir` | `sdm_{msqd,psdn,nanc,jmck,cmck,phrg,albc}.rds` |
| `apollo_dir` | `apollo_{beta,fixed,probabilities}{,_null}_{c4..c7}.rds` |
| `pred_dir` | `res_c{4..7}.rds`, `oos_table.RDS`, `prediction_{NANC,PSDN}.rds` |
| `r_output_dir` | Apollo outputs (`outputDirectory` in `apollo_control`): `NL_participation_model_*`, `scenarios/`, `corr_heatmaps/`, `desc_stats/` |
| `shared_dir/Data/Ports/port_areas.csv` | Port coordinates (for dynamic scenarios) |

**Scripts outside `main/`** (`data_prep/`, `descriptive/`, `scenarios/`, `checks/`, `SDMs/`, `Stata/`, `Clustering/`, `Location/`) still use old paths. Apply the same `here()` pattern if they need to be run.

### Confidential files (local only, not in git)

These files contain real vessel identifiers and are listed in `.gitignore`. They must be obtained separately and placed at these paths:

- `data/rdo_Stata_c4_full.dta`: main Stata dataset (64 MB)
- `Results/r_output/monthly_participation_pred.csv`
- `code/Clustering/PAM_Vessel_Groups.csv`: vessel-to-cluster assignment

## Folder layout

```
Participation/
├── code/
│   ├── R/
│   │   ├── estimation/
│   │   │   ├── main/          — R&R scripts (published results, with here())
│   │   │   └── old/           — earlier versions (n_logit_c{4..7}, _30days, _lastday, dcm_estimation, etc.)
│   │   ├── data_prep/         — dcm_data, participation_database, calculate_currents/wind, etc.
│   │   ├── descriptive/       — annual_participation, map_participation, vessel_part_figure
│   │   ├── scenarios/         — future_predictions, simulated_shares_figure
│   │   └── checks/            — check_WAclosure, check_closures, check_comments, check_dominant
│   ├── Stata/                 — .do files (nlogit_estimations_cluster{4..7}, predict_changes_*, etc.)
│   ├── SDMs/                  — SDM R scripts by species (PSDN, NANC, MSQD, etc.)
│   ├── Clustering/            — PAM clustering of vessels
│   └── Location/              — dcm_location, dcm_kernel_density
│
├── data/                      — inputs
│   ├── BlockAreas/            — fishing area shapefiles
│   ├── Unemployment/          — BLS series
│   ├── rdo_Stata_c4_full.dta  — main Stata dataset (64 MB; local only, see above)
│   ├── dbp_month.dta, predicted.dta, simulated{1,3}.dta
│   └── CPUE_index.rds
│
├── Results/
│   ├── apollo/                — apollo_{beta,fixed,probabilities}_{c4..c7}.rds (24 files)
│   ├── stata_nlogit/
│   │   ├── base/              — basemodel variants
│   │   ├── c4/ c5/ c6/ c7/    — .ster by cluster
│   │   └── _old/              — experimental .ster without cluster (_vN, _B*, _F*, _MRA*, etc.)
│   ├── predictions/           — prediction_{NANC,PSDN}.rds, res_c{4..7}.rds, oos_table.RDS
│   ├── r_output/              — Apollo output (NL_participation_model_*, scenarios/, corr_heatmaps/, desc_stats/)
│   ├── Tables/                — .rtf of preliminary regressions + catch_model.docx + price_model.docx
│   └── Logs/                  — contrmap.log, preliminary.log
│
├── manuscript/                — Switching_Behavior_Summary.docx
└── _archive/                  — Mixed_logit (test), NestedLogit_v1 (old attempts)
```

## Cleanup (2026-04-22)

- Deleted 1,783 `*_OLD*` files from `R/output/` (717 MB → 97 MB).
- Deleted the `R/n_logit_c4_files/` folder (HTML saved from a browser, not needed).
- Deleted duplicates of `basemodel.ster` and `Switching_Behavior_Summary.docx` at the root (the copies in `Results/` were kept).
- Renamed: `descriptive_results .R` (with a space) → `descriptive_results.R`; `n_logit_c4 R_R.R` → `n_logit_c4_RR.R`; etc.
- **Refactor to `here()`**: 18 scripts in `main/` migrated from `setwd("D:/...")` to portable paths.
