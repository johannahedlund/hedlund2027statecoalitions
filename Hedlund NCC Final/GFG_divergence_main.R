# ============================================
# REPEATED LOUVAIN RUNS: STABILITY OF STRUCTURAL DIVERGENCE (1 - ARI)
# ============================================
# Louvain community detection is stochastic: each run can give slightly
# different communities, and therefore a slightly different ARI. This script
# repeats the full analysis n_runs times with different seeds and reports
# the mean divergence with a 95% interval across runs, per year and per
# period. It also tests whether the decline in divergence after 2016 holds
# across runs.
#
# Requires: panel_data from GFG_preprocessingdatabase_main.R
# Standalone: compute_communities_for_year() is copied here unchanged
# from GFG_divergence.R.
#
# Written to extend to three networks in Phase 3: add IEA_climate to the
# `networks` list below and everything else follows.
# ============================================

library(igraph)
library(aricode)
library(tidyverse)

# ---------- OUTPUT FOLDERS ----------
# Relative to the working directory (the folder that holds iea_climate_decisions.csv,
# i.e. 03_Data). Change these two lines if your folders move.
data_out <- "Hedlund_NS_output_data"     # all CSV outputs
fig_out  <- "Hedlund_NS_figures_vs1"     # all figures
dir.create(data_out, showWarnings = FALSE)
dir.create(fig_out,  showWarnings = FALSE)

# ============================================
# SETTINGS
# ============================================

n_runs     <- 50     # number of Louvain repetitions
seed_base  <- 1000   # run r uses seed seed_base + r (reproducible)
min_common <- 20     # years with fewer countries in common are flagged as low reliability
common_set <- getOption("gfg.common_set", "pair") # set by GFG_run_all.R; "pair" = countries present in the two networks compared
                     #          -> MAIN analysis (decision 22 Oct 2026): PTA-food vs
                     #             IEA-food uses all countries in both networks
                     # "all"  = countries present in ALL three networks that year
                     #          -> robustness / supplement (limited by the small
                     #             non-universal climate network)

# IEA layer -- applies the SAME rule to BOTH IEA networks (decision 22 Oct 2026):
#   "nonuniversal" = without near-universal treaties (>= 100 parties)
#                    -> MAIN divergence analysis (RQ2: do coalitions align?)
#   "full"         = all treaties, incl. UNFCCC, Kyoto + Doha, Paris, UNCCD,
#                    Stockholm, Rotterdam, etc.
#                    -> RQ1 modularity (do coalitions form?) and supplement
# Trade: "nonuniversal" = food PTAs only; "full" = food PTAs plus the GATT/WTO,
# the near-universal trade agreement (FIX 11, 20 Nov 2026).
iea_layer       <- getOption("gfg.iea_layer", "nonuniversal")   # set by GFG_run_all.R
include_climate <- TRUE            # FALSE = two-network analysis (PTA_food vs IEA_food)

iea_networks <- switch(iea_layer,
  full = list(
    IEA_food    = list(flag = "IsFoodRelated_iea",        weight = "n_iea_agreements"),
    IEA_climate = list(flag = "IsClimateRelated_iea",     weight = "n_iea_climate_agreements")
  ),
  nonuniversal = list(
    IEA_food    = list(flag = "IsFoodNoUniversal_iea",    weight = "n_iea_food_nouniversal_agreements"),
    IEA_climate = list(flag = "IsClimateNoUniversal_iea", weight = "n_iea_climate_nouniversal_agreements")
  )
)

pta_network <- switch(iea_layer,
  full         = list(flag = "IsTradeFull",         weight = "n_trade_full_agreements"),
  nonuniversal = list(flag = "IsFoodRelated_trend", weight = "n_pta_agreements")
)

networks <- list(
  PTA_food = pta_network,
  IEA_food = iea_networks$IEA_food
)
if (include_climate) networks$IEA_climate <- iea_networks$IEA_climate

cat(sprintf("Networks: %s | IEA layer: %s | common set: %s\n",
            paste(names(networks), collapse = ", "), iea_layer, common_set))

comparisons <- combn(names(networks), 2, simplify = FALSE)

# Period boundaries follow junctures in food and climate governance (decision
# 23 Oct 2026): Rio conventions (1992) and WTO (1995); the 2007-08 food price
# crisis; the Paris Agreement and SDGs (2015). Before 1990 = indicative only.
period_levels <- c("Before 1990 (indicative)",
                   "1990-1999 (post-Cold War, Rio, WTO)",
                   "2000-2007 (to the food price crisis)",
                   "2008-2015 (food price crisis to Paris)",
                   "2016-2022 (post-Paris)")

assign_period <- function(year) {
  case_when(
    year <  1990 ~ period_levels[1],
    year <  2000 ~ period_levels[2],
    year <  2008 ~ period_levels[3],
    year <  2016 ~ period_levels[4],
    TRUE         ~ period_levels[5]
  )
}

# ============================================
# COMMUNITY DETECTION (unchanged from GFG_divergence.R)
# ============================================

compute_communities_for_year <- function(data_year, relationship_column, weight_column) {

  edges <- data_year %>%
    filter(!is.na(!!sym(relationship_column)) & !!sym(relationship_column) == TRUE) %>%
    select(country1, country2, weight = !!sym(weight_column)) %>%
    distinct()

  year_val <- unique(data_year$Year)

  if (nrow(edges) == 0) {
    return(data.frame(country = character(), community = integer(),
                      year = integer(), modularity = numeric()))
  }

  g <- graph_from_data_frame(edges, directed = FALSE)
  if (vcount(g) == 0) {
    return(data.frame(country = character(), community = integer(),
                      year = integer(), modularity = numeric()))
  }

  communities <- cluster_louvain(g)

  data.frame(
    country    = V(g)$name,
    community  = as.integer(membership(communities)),
    year       = year_val,
    # NEW: modularity Q of the partition (strength of community structure;
    # roughly, Q < 0.3 = weak structure). Same value for all countries in a year.
    modularity = modularity(communities)
  )
}

# ============================================
# ONE FULL RUN: communities for all networks and years, then ARI
# ============================================

panel_by_year <- panel_data %>% group_by(Year) %>% group_split()

run_once <- function(run_id) {

  set.seed(seed_base + run_id)

  # Communities for every network, every year
  comms <- lapply(networks, function(nw) {
    lapply(panel_by_year, compute_communities_for_year,
           relationship_column = nw$flag,
           weight_column       = nw$weight) %>%
      bind_rows()
  })

  years <- sort(unique(unlist(lapply(comms, function(d) d$year))))

  # NEW: modularity and size per network-year
  q <- map_dfr(names(comms), function(nm) {
    comms[[nm]] %>%
      group_by(year) %>%
      summarise(modularity    = first(modularity),
                n_countries   = n(),
                n_communities = n_distinct(community),
                .groups = "drop") %>%
      mutate(network = nm, run = run_id)
  })

  ari <- map_dfr(years, function(y) {

    members    <- lapply(comms, function(d) d[d$year == y, ])
    common_all <- Reduce(intersect, lapply(members, function(d) d$country))

    map_dfr(comparisons, function(cmp) {

      a <- members[[cmp[1]]]
      b <- members[[cmp[2]]]
      common <- if (common_set == "all") common_all else intersect(a$country, b$country)
      label  <- paste(cmp, collapse = " vs ")

      if (length(common) < 2) {
        return(tibble(run = run_id, year = y, comparison = label,
                      ari = NA_real_, n_common = length(common)))
      }

      a <- a[match(common, a$country), ]
      b <- b[match(common, b$country), ]

      tibble(run = run_id, year = y, comparison = label,
             ari = ARI(a$community, b$community),
             n_common = length(common))
    })
  })

  list(ari = ari, q = q)
}

# ============================================
# RUN
# ============================================

cat(sprintf("Running %d Louvain repetitions...\n", n_runs))

results <- map(seq_len(n_runs), function(r) {
  if (r %% 10 == 0) cat(sprintf("  run %d of %d\n", r, n_runs))
  run_once(r)
})

q_runs <- map_dfr(results, "q") %>%
  mutate(period = factor(assign_period(year), levels = period_levels))

ari_runs <- map_dfr(results, "ari") %>%
  mutate(
    divergence = 1 - ari,
    period     = factor(assign_period(year), levels = period_levels),
    reliable   = n_common >= min_common
  )

cat("✓ Done\n")

# ============================================
# SUMMARY 1: PER YEAR (mean and 95% interval across runs)
# ============================================

year_summary <- ari_runs %>%
  filter(!is.na(divergence)) %>%
  group_by(comparison, year) %>%
  summarise(
    mean_divergence = mean(divergence),
    lo_95           = quantile(divergence, 0.025),
    hi_95           = quantile(divergence, 0.975),
    n_common        = first(n_common),   # same in every run
    reliable        = first(reliable),
    .groups = "drop"
  )

# ============================================
# SUMMARY 2: PER PERIOD (replaces Table 2)
# Each run's period mean is computed first; the interval is across runs.
# ============================================

period_runs <- ari_runs %>%
  filter(!is.na(divergence)) %>%
  group_by(comparison, period, run) %>%
  summarise(
    divergence = mean(divergence),
    n_common   = mean(n_common),
    .groups = "drop"
  )

period_summary <- period_runs %>%
  group_by(comparison, period) %>%
  summarise(
    mean_divergence = mean(divergence),
    lo_95           = quantile(divergence, 0.025),
    hi_95           = quantile(divergence, 0.975),
    mean_n_common   = first(n_common),
    .groups = "drop"
  ) %>%
  arrange(comparison, period)

cat("\n=== Divergence by period (mean and 95% interval across runs) ===\n")
print(period_summary, n = Inf, width = Inf)

# ============================================
# SUMMARY 3: DOES DIVERGENCE CHANGE AFTER 2016? (supplement)
# Change = 2016-2022 minus 2008-2015, computed within each run.
# If the interval excludes 0, the change holds across Louvain solutions.
# ============================================

decline_test <- period_runs %>%
  filter(period %in% period_levels[4:5]) %>%
  select(comparison, run, period, divergence) %>%
  mutate(period = if_else(period == period_levels[5], "late", "early")) %>%
  pivot_wider(names_from = period, values_from = divergence) %>%
  mutate(change = late - early) %>%
  group_by(comparison) %>%
  summarise(
    mean_change        = mean(change),
    lo_95              = quantile(change, 0.025),
    hi_95              = quantile(change, 0.975),
    share_runs_decline = mean(change < 0),
    .groups = "drop"
  )

cat("\n=== Change in divergence: 2016-2022 vs 2008-2015 ===\n")
print(decline_test)
cat("\nInterpretation: hi_95 < 0 -> decline is robust to Louvain randomness.\n")
cat("               interval spanning 0 -> decline may be noise.\n")
cat("Note: the interval reflects algorithm randomness only, not year-to-year variation.\n")

# ============================================
# SUMMARY 4 (NEW): STRENGTH OF COMMUNITY STRUCTURE (MODULARITY Q)
# Divergence (1 - ARI) is only meaningful if both networks HAVE community
# structure. Low Q (roughly < 0.3) means communities are weak, and Louvain
# partitions are close to arbitrary -- then high divergence is partly an
# artefact, and the substantive finding is "no coalitions", not "different
# coalitions".
# ============================================

modularity_summary <- q_runs %>%
  group_by(network, period, run) %>%
  summarise(modularity    = mean(modularity),
            n_countries   = mean(n_countries),
            n_communities = mean(n_communities),
            .groups = "drop") %>%
  group_by(network, period) %>%
  summarise(
    mean_Q            = mean(modularity),
    lo_95             = quantile(modularity, 0.025),
    hi_95             = quantile(modularity, 0.975),
    mean_n_countries  = first(n_countries),
    mean_communities  = mean(n_communities),
    .groups = "drop"
  ) %>%
  arrange(network, period)

cat("\n=== Modularity (Q) by network and period ===\n")
print(modularity_summary, n = Inf, width = Inf)

# ============================================
# PLOT: divergence over time with 95% band (reliable years only)
# ============================================

p_div_runs <- year_summary %>%
  filter(reliable) %>%
  ggplot(aes(x = year, y = mean_divergence, colour = comparison, fill = comparison)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50", linewidth = 0.5) +
  geom_ribbon(aes(ymin = lo_95, ymax = hi_95), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(1950, 2020, by = 10)) +
  scale_y_continuous(limits = c(0, 1.1), breaks = seq(0, 1, 0.2)) +
  labs(
    title    = "Structural divergence between networks",
    subtitle = sprintf("Mean of %d Louvain runs with 95%% interval; years with at least %d countries in common",
                       n_runs, min_common),
    x = "Year", y = "Structural divergence (1 − ARI)",
    colour = NULL, fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

print(p_div_runs)

# ============================================
# SAVE
# ============================================

# File names carry the settings, so runs with different settings don't overwrite each other
run_tag <- paste0(iea_layer, "_", if (include_climate) "3net" else "2net", "_", common_set,
                  # robustness check: IEA memberships never end (set in preprocessing)
                  if (!getOption("gfg.iea_end_membership", TRUE)) "_noend" else "",
                  # robustness check: all PTAs, not only food PTAs (set in preprocessing)
                  if (getOption("gfg.pta_selection", "food") == "all") "_allpta" else "")

write_csv(ari_runs,       file.path(data_out, paste0("divergence_runs_all_",       run_tag, ".csv")))
write_csv(year_summary,   file.path(data_out, paste0("divergence_year_summary_",   run_tag, ".csv")))
write_csv(period_summary, file.path(data_out, paste0("divergence_period_summary_", run_tag, ".csv")))
write_csv(decline_test,   file.path(data_out, paste0("divergence_decline_test_",   run_tag, ".csv")))
write_csv(modularity_summary, file.path(data_out, paste0("modularity_period_summary_", run_tag, ".csv")))

if (exists("save_plot")) {
  save_plot(p_div_runs, paste0("divergence_over_time_", run_tag))
} else {
  ggsave(file.path(fig_out, paste0("divergence_over_time_", run_tag, ".png")), p_div_runs, width = 10, height = 6, dpi = 300)
}

cat("\n✓ Repeated-run divergence analysis complete!\n")
