# Which clusters land bait in PacFIN, and how much?
#
# Meeting note: "Bait not well represented in PacFIN. See if C4 uses bait."
# Live bait sold to the recreational fleet is mostly reported in CDFW live-bait
# logbooks, not on fish tickets, so PacFIN gives only a lower bound. This script
# measures the ticketed part: landings with PRODUCT_USE_CODE == "B" (bait),
# by cluster, species and period. Same data and coding as Table S6 of the
# clustering paper (Papers/Participation/code/Clustering/cluster_results.R).
#
# Usage: Rscript bait_by_cluster.R [path/to/PacFIN_month.csv]

suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

cand <- c(commandArgs(TRUE),
          "G:/Mi Unidad/Data/PacFIN data/PacFIN_month.csv",
          "G:/My Drive/Data/PacFIN data/PacFIN_month.csv",
          "C:/Data/PacFIN data/PacFIN_month.csv")
f <- cand[file.exists(cand)][1]
if (is.na(f)) stop("PacFIN_month.csv not found. Tried:\n", paste(cand, collapse = "\n"))
cat("Reading", f, "\n")

pm <- read.csv(f) %>%
  filter(!is.na(group_all)) %>%
  mutate(bait = PRODUCT_USE_CODE %in% "B",
         rev = AFI_EXVESSEL_REVENUE.sum,
         t = LANDED_WEIGHT_MTONS.sum)

periods <- list(`2005-2014 (clustering)` = 2005:2014,
                `2013-2017 (DCM)` = 2013:2017,
                `2000-2019 (landings)` = 2000:2019)

# 1. Share of revenue and tons landed as bait, and vessels with any bait landing
by_cluster <- bind_rows(lapply(names(periods), function(p) {
  pm %>% filter(LANDING_YEAR %in% periods[[p]]) %>%
    group_by(cluster = group_all) %>%
    summarise(period = p,
              vessels = n_distinct(VESSEL_NUM),
              vessels_with_bait = n_distinct(VESSEL_NUM[bait]),
              pct_rev_bait = 100 * sum(rev[bait], na.rm = TRUE) / sum(rev, na.rm = TRUE),
              pct_t_bait = 100 * sum(t[bait], na.rm = TRUE) / sum(t, na.rm = TRUE),
              .groups = "drop")
}))
cat("\n== Bait share by cluster ==\n")
print(as.data.frame(by_cluster %>% arrange(period, cluster)), digits = 3, row.names = FALSE)

# 2. Which species are landed as bait, by cluster (2000-2019, tons)
by_species <- pm %>% filter(LANDING_YEAR %in% 2000:2019, bait) %>%
  group_by(cluster = group_all, species = PACFIN_SPECIES_CODE) %>%
  summarise(t_bait = sum(t, na.rm = TRUE), .groups = "drop") %>%
  left_join(pm %>% filter(LANDING_YEAR %in% 2000:2019) %>%
              group_by(cluster = group_all, species = PACFIN_SPECIES_CODE) %>%
              summarise(t_all = sum(t, na.rm = TRUE), .groups = "drop"),
            by = c("cluster", "species")) %>%
  mutate(pct_of_species = 100 * t_bait / t_all) %>%
  group_by(cluster) %>% slice_max(t_bait, n = 5) %>% ungroup()
cat("\n== Top species landed as bait (2000-2019) ==\n")
print(as.data.frame(by_species), digits = 3, row.names = FALSE)

# 3. Cluster 4 detail: bait by port area and year
if (any(pm$group_all == 4 & pm$bait)) {
  c4 <- pm %>% filter(group_all == 4, bait, LANDING_YEAR %in% 2000:2019) %>%
    group_by(PORT_AREA_CODE, PACFIN_SPECIES_CODE) %>%
    summarise(t_bait = sum(t, na.rm = TRUE), years = n_distinct(LANDING_YEAR),
              vessels = n_distinct(VESSEL_NUM), .groups = "drop") %>%
    arrange(desc(t_bait))
  cat("\n== Cluster 4 bait landings by port area and species (2000-2019) ==\n")
  print(as.data.frame(c4), digits = 3, row.names = FALSE)
} else cat("\nCluster 4 has no landings coded as bait.\n")
