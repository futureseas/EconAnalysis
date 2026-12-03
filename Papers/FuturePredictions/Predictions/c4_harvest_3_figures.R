###############################################################################
# Southern CCS industrial squid specialist segment (cluster 4)
# Step 3: figures for the short note, from the CSVs written by step 2
###############################################################################

rm(list = ls())
suppressMessages(library(tidyverse))

OUT <- "C:/GitHub/EconAnalysis/Papers/FuturePredictions/Predictions/output_c4"

species_lab <- c(MSQD = "Market squid", NANC = "Northern anchovy", PSDN = "Pacific sardine",
                 CMCK = "Chub mackerel", YTNA = "Yellowfin tuna", BTNA = "Bluefin tuna")
port_lab <- c(LAA = "Los\nAngeles", MNA = "Monterey", SBA = "Santa\nBarbara",
              SFA = "San\nFrancisco", MRA = "Morro\nBay")
run_lab <- c(HIST = "Current (2000-19)", GFDL = "GFDL 2070-90",
             IPSL = "IPSL 2070-90", HADL = "HADL 2070-90")

ink <- "#0b0b0b"; ink2 <- "#52514e"; grid <- "#e6e5e0"
th <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(color = grid, linewidth = 0.3),
        axis.text = element_text(color = ink2), axis.title = element_text(color = ink2),
        strip.text = element_text(face = "bold", color = ink, hjust = 0),
        legend.position = "top", legend.title = element_blank())
run_cols <- c(HIST = "#8a8984", GFDL = "#2a78d6", IPSL = "#eb6834", HADL = "#1baf7a")

# Figure 1: observed vs predicted (rule C) annual landings
rule_cols <- c("Observed" = ink, "Predicted (rule C)" = "#2a78d6")
val <- read_csv(file.path(OUT, "validation_annual_c4.csv"), show_col_types = FALSE)
fv <- val %>% select(SPECIES, year, Observed = obs_tons, `Predicted (rule C)` = H_C) %>%
  pivot_longer(-c(SPECIES, year)) %>%
  mutate(name = factor(name, levels = names(rule_cols)), v = value / 1000,
         SPECIES = factor(species_lab[SPECIES], levels = species_lab))
g1 <- ggplot(fv, aes(year, v, color = name)) +
  annotate("rect", xmin = 2012.5, xmax = 2017.5, ymin = -Inf, ymax = Inf, fill = "#f1f0ec") +
  annotate("text", x = 2015, y = Inf, label = "DCM sample", vjust = 1.5, size = 2.6, color = ink2) +
  geom_line(aes(linewidth = name == "Observed")) + geom_point(size = 1.2) +
  scale_linewidth_manual(values = c(`TRUE` = 1, `FALSE` = 0.6), guide = "none") +
  scale_color_manual(values = rule_cols) +
  facet_wrap(~SPECIES, scales = "free_y", ncol = 2) +
  labs(x = NULL, y = "Landings (thousand t / yr)") + th
ggsave(file.path(OUT, "fig1_validation.png"), g1, width = 7, height = 3, dpi = 200, bg = "white")

# Figure 2: expected fishing days by target species
pd <- read_csv(file.path(OUT, "proj_days_by_species_c4.csv"), show_col_types = FALSE) %>%
  mutate(run = factor(run, levels = names(run_cols)),
         SPECIES = factor(species_lab[SPECIES], levels = species_lab))
g2 <- ggplot(pd, aes(SPECIES, days, fill = run)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.72, color = "white", linewidth = 0.4) +
  scale_fill_manual(values = run_cols, labels = run_lab) +
  labs(x = NULL, y = "Expected fishing days / yr") + th
ggsave(file.path(OUT, "fig2_days.png"), g2, width = 7, height = 2.8, dpi = 200, bg = "white")

# Figure 3: projected harvest by port and species (rule C)
pp <- read_csv(file.path(OUT, "proj_harvest_by_port_c4.csv"), show_col_types = FALSE) %>%
  mutate(run = factor(run, levels = names(run_cols)), v = H_C / 1000,
         PORT = port_lab[PORT],
         SPECIES = factor(species_lab[SPECIES], levels = species_lab))
# one panel per species, panel width proportional to its number of ports
panel <- function(sp, ylab) {
  ggplot(filter(pp, SPECIES == sp), aes(PORT, v, fill = run)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.72, color = "white", linewidth = 0.4) +
    scale_fill_manual(values = run_cols, labels = run_lab) +
    labs(x = NULL, y = ylab, subtitle = sp) + th +
    theme(plot.subtitle = element_text(face = "bold", color = ink))
}
sps <- levels(droplevels(pp$SPECIES))
n_ports <- sapply(sps, function(s) n_distinct(pp$PORT[pp$SPECIES == s]))
g3 <- patchwork::wrap_plots(lapply(seq_along(sps), function(i)
  panel(sps[i], if (i == 1) "Harvest (thousand t / yr)" else NULL)),
  nrow = 1, widths = n_ports, guides = "collect") &
  theme(legend.position = "bottom")
ggsave(file.path(OUT, "fig3_harvest_port.png"), g3, width = 7.5, height = 3, dpi = 200, bg = "white")

cat("Step 3 finished\n")
