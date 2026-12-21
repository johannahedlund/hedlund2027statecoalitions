# ============================================
# NULL-MODEL TEST OF MODULARITY: IS COMMUNITY STRUCTURE STRONGER THAN CHANCE?
# ============================================
# For each network and year, compares the observed modularity Q (Louvain)
# with Q in randomised versions of the same network.
#
# Null model: degree-preserving rewiring (each country keeps its number of
# ties; who it is tied to is randomised), after which the observed edge
# weights are randomly reassigned to the rewired ties. So the null network has
# the same number of countries, ties per country and weight distribution, but
# no systematic grouping.
#
# Reading the output:
#   Q_obs clearly above the null 95% upper bound (p_emp < 0.05, high z):
#     community structure is genuine, even if Q is low in absolute terms.
#   Q_obs within the null range: the network's "communities" are what any
#     network with these degrees would show -- no real coalitions.
#   Near-complete networks (density close to 1) can barely be rewired; there
#     Q_obs ~ Q_null ~ 0 simply confirms that there is no structure.
#
# Requires: panel_data from GFG_preprocessingdatabase_main.R
# Runtime: a few minutes with the default settings.
# ============================================

library(igraph)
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

n_null        <- 50          # randomised networks per network-year
n_obs_runs    <- 10          # Louvain runs averaged for the observed Q
seed          <- 2026
years_to_test <- 1990:2022   # e.g. seq(1990, 2022, by = 2) to halve the runtime
min_nodes     <- 20          # skip network-years with fewer countries

# All five networks (PTA-food is the same in both IEA layers)
networks_all <- list(
  PTA_food                 = c(flag = "IsFoodRelated_trend",      weight = "n_pta_agreements"),
  PTA_food_full            = c(flag = "IsTradeFull",              weight = "n_trade_full_agreements"),  # FIX 11: + GATT/WTO
  IEA_food_full            = c(flag = "IsFoodRelated_iea",        weight = "n_iea_agreements"),
  IEA_food_nonuniversal    = c(flag = "IsFoodNoUniversal_iea",    weight = "n_iea_food_nouniversal_agreements"),
  IEA_climate_full         = c(flag = "IsClimateRelated_iea",     weight = "n_iea_climate_agreements"),
  IEA_climate_nonuniversal = c(flag = "IsClimateNoUniversal_iea", weight = "n_iea_climate_nouniversal_agreements")
)

# Same periods as GFG_divergence_main.R (decision 23 Oct 2026)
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
# HELPERS
# ============================================

build_graph <- function(data_year, flag, weight) {
  edges <- data_year %>%
    filter(.data[[flag]] %in% TRUE) %>%
    transmute(country1, country2, weight = .data[[weight]]) %>%
    distinct()
  if (nrow(edges) == 0) return(NULL)
  graph_from_data_frame(edges, directed = FALSE)
}

louvain_Q <- function(g) modularity(cluster_louvain(g))

null_Q <- function(g) {
  g_r <- rewire(g, keeping_degseq(niter = 10 * ecount(g)))
  E(g_r)$weight <- sample(E(g)$weight)   # randomly reassign observed weights
  louvain_Q(g_r)
}

# ============================================
# RUN
# ============================================

set.seed(seed)

panel_by_year <- panel_data %>%
  filter(Year %in% years_to_test) %>%
  group_by(Year) %>%
  group_split()

t0 <- Sys.time()

null_results <- map_dfr(names(networks_all), function(nm) {
  nw <- networks_all[[nm]]
  cat(sprintf("Network: %s\n", nm))

  map_dfr(panel_by_year, function(d) {
    g <- build_graph(d, nw[["flag"]], nw[["weight"]])
    if (is.null(g) || vcount(g) < min_nodes) return(NULL)

    q_obs  <- mean(replicate(n_obs_runs, louvain_Q(g)))
    q_null <- replicate(n_null, null_Q(g))
    sd_null <- sd(q_null)

    tibble(
      network     = nm,
      year        = unique(d$Year),
      n_countries = vcount(g),
      n_ties      = ecount(g),
      density     = edge_density(g),
      Q_obs       = q_obs,
      Q_null_mean = mean(q_null),
      Q_null_hi95 = unname(quantile(q_null, 0.95)),
      Q_excess    = q_obs - mean(q_null),
      z           = if (sd_null > 0) (q_obs - mean(q_null)) / sd_null else NA_real_,
      p_emp       = mean(q_null >= q_obs)    # share of null networks at least as modular
    )
  })
})

cat(sprintf("\n✓ Done in %.1f minutes\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))

# ============================================
# SUMMARY BY NETWORK AND PERIOD
# ============================================

null_summary <- null_results %>%
  mutate(period = factor(assign_period(year), levels = period_levels)) %>%
  group_by(network, period) %>%
  summarise(
    years              = n(),
    mean_countries     = mean(n_countries),
    mean_density       = mean(density),
    Q_obs              = mean(Q_obs),
    Q_null             = mean(Q_null_mean),
    Q_excess           = mean(Q_excess),
    median_z           = median(z, na.rm = TRUE),
    share_years_signif = mean(p_emp < 0.05),
    .groups = "drop"
  ) %>%
  arrange(network, period)

cat("\n=== Observed vs null modularity, by network and period ===\n")
print(null_summary, n = Inf, width = Inf)
cat("\nshare_years_signif = share of years where observed Q exceeds 95% of null networks\n")

# ============================================
# PLOT: observed Q against the null range
# ============================================

p_null <- null_results %>%
  ggplot(aes(x = year)) +
  geom_ribbon(aes(ymin = 0, ymax = Q_null_hi95), fill = "grey70", alpha = 0.5) +
  geom_line(aes(y = Q_null_mean), colour = "grey40", linetype = "dashed") +
  geom_line(aes(y = Q_obs), colour = "#2166AC", linewidth = 1) +
  facet_wrap(~ network, ncol = 1) +
  labs(
    title    = "Observed modularity versus degree-preserving null model",
    subtitle = sprintf("Blue = observed Q (mean of %d Louvain runs); dashed = null mean; grey = up to null 95th percentile (%d randomisations)",
                       n_obs_runs, n_null),
    x = "Year", y = "Modularity (Q)"
  ) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank())

print(p_null)

# ============================================
# SAVE
# ============================================

write_csv(null_results, file.path(data_out, "modularity_null_by_year.csv"))
write_csv(null_summary, file.path(data_out, "modularity_null_by_period.csv"))

if (exists("save_plot")) {
  save_plot(p_null, "modularity_null_model", height = 12)
} else {
  ggsave(file.path(fig_out, "modularity_null_model.png"), p_null, width = 9, height = 12, dpi = 300)
}

cat("\n✓ Null-model analysis complete!\n")
