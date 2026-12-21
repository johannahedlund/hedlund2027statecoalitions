# ============================================
# NUMBERS FOR THE MODULARITY RESULTS (Fig. 3)
# ============================================
# Reads modularity_null_by_year.csv (from GFG_modularity_null.R) and prints
# every number used in the modularity paragraph of the Results:
#   1. Overview per network: years covered, states, density, excess Q,
#      years where observed Q beats the null (p < 0.05)
#   2. Full hazard network: density year by year around 1994 (UNFCCC check)
#   3. Excess Q per period (same periods and values as modularity_null_by_period.csv)
#   4. Years above the null per period
# Also saves the tables as CSV files.
#
# Reads from and writes to the output-data folder set below.
# ============================================

library(tidyverse)

# ---------- OUTPUT FOLDERS ----------
# Relative to the working directory (the folder that holds iea_climate_decisions.csv,
# i.e. 03_Data). Change these two lines if your folders move.
data_out <- "Hedlund_NS_output_data"     # all CSV outputs
fig_out  <- "Hedlund_NS_figures_vs1"     # all figures
dir.create(data_out, showWarnings = FALSE)
dir.create(fig_out,  showWarnings = FALSE)

null_by_year <- read_csv(file.path(data_out, "modularity_null_by_year.csv"), show_col_types = FALSE)

network_order <- c("PTA_food", "PTA_food_full",
                   "IEA_food_full", "IEA_food_nonuniversal",
                   "IEA_climate_full", "IEA_climate_nonuniversal")

# Same periods as GFG_divergence_main.R and GFG_modularity_null.R
period_levels <- c("1990-1999", "2000-2007", "2008-2015", "2016-2022")
assign_period <- function(year) {
  case_when(year < 2000 ~ period_levels[1],
            year < 2008 ~ period_levels[2],
            year < 2016 ~ period_levels[3],
            TRUE        ~ period_levels[4])
}

null_by_year <- null_by_year %>%
  filter(network %in% network_order) %>%
  mutate(network = factor(network, levels = network_order),
         period  = factor(assign_period(year), levels = period_levels),
         signif  = p_emp < 0.05)

# ============================================
# 1. OVERVIEW PER NETWORK (all years analysed)
# ============================================
overview <- null_by_year %>%
  group_by(network) %>%
  summarise(
    first_year       = min(year),
    last_year        = max(year),
    n_years          = n(),
    states_first     = n_countries[year == min(year)],
    states_last      = n_countries[year == max(year)],
    states_min       = min(n_countries),
    states_max       = max(n_countries),
    density_min      = round(min(density), 2),
    density_max      = round(max(density), 2),
    Q_excess_min     = round(min(Q_excess), 2),
    Q_excess_max     = round(max(Q_excess), 2),
    years_above_null = sum(signif),
    .groups = "drop"
  ) %>%
  mutate(years_above_null_text = paste(years_above_null, "of", n_years, "years"))

cat("\n=== 1. Overview per network (all years analysed) ===\n")
print(overview, n = Inf, width = Inf)

# ============================================
# 2. FULL HAZARD NETWORK: DENSITY YEAR BY YEAR
# ============================================
# Checks whether the network starts in 1994 and when density gets close to 1.
hazard_full <- null_by_year %>%
  filter(network == "IEA_climate_full") %>%
  transmute(year, n_countries, density = round(density, 3),
            Q_excess = round(Q_excess, 3), above_null = signif)

cat("\n=== 2. Full hazard IEA network, year by year ===\n")
print(hazard_full, n = Inf)

dense_years <- hazard_full %>% filter(density >= 0.95) %>% pull(year)
if (length(dense_years) == 0) {
  cat("\nNo year with density >= 0.95 -- check the table above.\n")
} else {
  first_dense_year <- min(dense_years)
  cat(sprintf("\nFirst year with density >= 0.95: %s\n", first_dense_year))
  cat(sprintf("Density range from that year on: %.2f-%.2f\n",
              min(hazard_full$density[hazard_full$year >= first_dense_year]),
              max(hazard_full$density[hazard_full$year >= first_dense_year])))
}

# ============================================
# 3. EXCESS Q PER PERIOD (mean of yearly values)
# ============================================
by_period <- null_by_year %>%
  group_by(network, period) %>%
  summarise(years            = n(),
            mean_states      = round(mean(n_countries)),
            mean_density     = round(mean(density), 2),
            Q_excess         = round(mean(Q_excess), 2),
            years_above_null = sum(signif),
            .groups = "drop")

cat("\n=== 3. Mean excess Q per period ===\n")
by_period %>%
  select(network, period, Q_excess) %>%
  pivot_wider(names_from = period, values_from = Q_excess) %>%
  print(width = Inf)

# ============================================
# 4. YEARS ABOVE THE NULL PER PERIOD
# ============================================
cat("\n=== 4. Years where observed Q beats 95% of the randomized networks ===\n")
by_period %>%
  mutate(text = paste0(years_above_null, "/", years)) %>%
  select(network, period, text) %>%
  pivot_wider(names_from = period, values_from = text) %>%
  print(width = Inf)

# ============================================
# SAVE
# ============================================
write_csv(overview,    file.path(data_out, "modularity_numbers_overview.csv"))
write_csv(hazard_full, file.path(data_out, "modularity_numbers_hazard_full_by_year.csv"))
write_csv(by_period,   file.path(data_out, "modularity_numbers_by_period.csv"))
cat("\n✓ Saved modularity_numbers_overview.csv, modularity_numbers_hazard_full_by_year.csv",
    "and modularity_numbers_by_period.csv\n")
