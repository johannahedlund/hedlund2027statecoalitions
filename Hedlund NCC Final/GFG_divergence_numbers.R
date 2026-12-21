# ============================================
# NUMBERS FOR THE DIVERGENCE RESULTS (Fig. 4)
# ============================================
# Reads the outputs of GFG_divergence_main.R and prints every number used in
# the divergence paragraph of the Results:
#   1. Overview per comparison: years shown in Fig. 4, states compared,
#      divergence range, last year
#   2. Divergence per period, mean and 95% interval across Louvain runs
#   3. Change 2016-2022 vs 2008-2015 (decline test)
#   4. Largest year-to-year jumps (to date steps such as 2014)
#   5. Robustness: period means under the two other specifications (Fig. S2)
#
# Main specification: without near-universal treaties, states in both networks
# (run tag "nonuniversal_3net_pair"). Only years with at least 20 states in
# common are used, as in Fig. 4.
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

main_tag <- "nonuniversal_3net_pair"
robustness_tags <- c("nonuniversal_3net_all", "full_3net_all",
                     "nonuniversal_3net_pair_noend",    # IEA memberships never end (if run)
                     "nonuniversal_3net_pair_allpta")   # all PTAs, not only food PTAs (if run)

comparison_order <- c("PTA_food vs IEA_food",
                      "PTA_food vs IEA_climate",
                      "IEA_food vs IEA_climate")

read_tag <- function(prefix, tag) {
  f <- file.path(data_out, paste0(prefix, tag, ".csv"))
  if (!file.exists(f)) { cat("  (file not found:", f, ")\n"); return(NULL) }
  read_csv(f, show_col_types = FALSE) %>%
    mutate(comparison = factor(comparison, levels = comparison_order))
}

year_main <- read_tag("divergence_year_summary_", main_tag) %>%
  filter(reliable, year >= 1990)            # the years shown in Fig. 4

# ============================================
# 1. OVERVIEW PER COMPARISON (years shown in Fig. 4)
# ============================================
overview <- year_main %>%
  group_by(comparison) %>%
  summarise(
    first_year     = min(year),
    last_year      = max(year),
    states_min     = min(n_common),
    states_max     = max(n_common),
    states_last    = n_common[year == max(year)],
    div_min        = round(min(mean_divergence), 2),
    div_max        = round(max(mean_divergence), 2),
    div_last       = round(mean_divergence[year == max(year)], 2),
    div_last_lo95  = round(lo_95[year == max(year)], 2),
    div_last_hi95  = round(hi_95[year == max(year)], 2),
    .groups = "drop"
  )

cat("\n=== 1. Overview per comparison (years shown in Fig. 4) ===\n")
cat("states = number of states in both networks, on which divergence is computed\n")
print(overview, n = Inf, width = Inf)

# ============================================
# 2. DIVERGENCE PER PERIOD
# ============================================
period_main <- read_tag("divergence_period_summary_", main_tag)

cat("\n=== 2. Divergence per period: mean [95% interval across Louvain runs] ===\n")
cat("Note: includes all years with data in each period, also years with fewer\n")
cat("than 20 states in common (mostly in the 1990s); see the next table for Fig. 4 years only.\n")
period_main %>%
  filter(!str_detect(period, "Before")) %>%
  mutate(text = sprintf("%.2f [%.2f-%.2f], %d states",
                        mean_divergence, lo_95, hi_95, round(mean_n_common))) %>%
  select(comparison, period, text) %>%
  pivot_wider(names_from = period, values_from = text) %>%
  print(width = Inf)

# Period means using ONLY the years shown in Fig. 4 (>= 20 states in common)
cat("\n--- Same, using only years with >= 20 states in common (as in Fig. 4) ---\n")
year_main %>%
  mutate(period = case_when(year < 2000 ~ "1990-1999", year < 2008 ~ "2000-2007",
                            year < 2016 ~ "2008-2015", TRUE ~ "2016-2022")) %>%
  group_by(comparison, period) %>%
  summarise(text = sprintf("%.2f (%d yrs)", mean(mean_divergence), n()), .groups = "drop") %>%
  pivot_wider(names_from = period, values_from = text) %>%
  print(width = Inf)

# ============================================
# 3. CHANGE 2016-2022 vs 2008-2015
# ============================================
decline <- read_tag("divergence_decline_test_", main_tag)
cat("\n=== 3. Change in divergence, 2016-2022 minus 2008-2015 ===\n")
cat("Interval excluding 0 -> the change holds across Louvain runs\n")
decline %>%
  mutate(across(c(mean_change, lo_95, hi_95), ~ round(.x, 3))) %>%
  print(width = Inf)

# ============================================
# 4. LARGEST YEAR-TO-YEAR JUMPS
# ============================================
cat("\n=== 4. Largest year-to-year changes per comparison ===\n")
year_main %>%
  arrange(comparison, year) %>%
  group_by(comparison) %>%
  mutate(change = mean_divergence - lag(mean_divergence),
         states_change = n_common - lag(n_common)) %>%
  filter(!is.na(change)) %>%
  slice_max(abs(change), n = 3) %>%
  transmute(comparison, year, divergence = round(mean_divergence, 2),
            change = round(change, 2), n_common, states_change) %>%
  print(n = Inf, width = Inf)

# ============================================
# 5. ROBUSTNESS (Fig. S2)
# ============================================
cat("\n=== 5. Robustness: mean divergence per period under each specification ===\n")
rob <- map_dfr(c(main_tag, robustness_tags), function(tag) {
  d <- read_tag("divergence_period_summary_", tag)
  if (is.null(d)) return(NULL)
  d %>% mutate(spec = tag)
})
rob %>%
  filter(!str_detect(period, "Before")) %>%
  mutate(value = round(mean_divergence, 2)) %>%
  select(spec, comparison, period, value) %>%
  pivot_wider(names_from = period, values_from = value) %>%
  arrange(comparison, spec) %>%
  print(n = Inf, width = Inf)

# ============================================
# SAVE
# ============================================
write_csv(overview, file.path(data_out, "divergence_numbers_overview.csv"))
cat("\n✓ Saved divergence_numbers_overview.csv\n")
