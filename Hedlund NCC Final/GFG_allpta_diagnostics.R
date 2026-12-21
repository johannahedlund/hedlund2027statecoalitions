# ============================================
# DIAGNOSTICS: FOOD PTAs vs ALL PTAs  (27 Nov 2026)
# ============================================
# Helps decide which trade network is the main one. Uses the outputs of the
# 25 Nov run of GFG_run_all.R; only part 2 computes something new.
#
#   1. Divergence year by year, food PTAs vs all PTAs (Fig. 4 style),
#      with the divergence between the two IEA networks as a grey reference
#   2. Null model for the all-PTAs network (same settings as GFG_modularity_null.R),
#      next to the food-PTA results from modularity_null_by_year.csv
#   3. Coalitions in 2022: which states are grouped together in each network
#
# Outputs (prefix "Diag_", nothing from the main analysis is overwritten):
#   Hedlund_NS_output_data/Diag_modularity_null_by_year_allpta.csv
#   Hedlund_NS_output_data/Diag_coalitions_2022.csv
#   Hedlund_NS_figures_vs1/Diag_divergence_food_vs_all_PTAs.pdf/.png
#   Hedlund_NS_figures_vs1/Diag_modularity_food_vs_all_PTAs.pdf/.png
#
# Run in 03_Data (set the working directory there). Runtime: about 5-10 minutes
# (part 2). Everything printed also goes to Diag_log_<date>.txt in the output folder.
# ============================================

library(tidyverse)
library(igraph)
library(patchwork)

data_out <- "Hedlund_NS_output_data"
fig_out  <- "Hedlund_NS_figures_vs1"

log_con <- file(file.path(data_out, paste0("Diag_log_", format(Sys.Date()), ".txt")), open = "wt")
sink(log_con, split = TRUE)
# If the script stops with an error, type sink() in the console to end the logging.

ari_fun <- if (requireNamespace("aricode", quietly = TRUE)) aricode::ARI else mclust::adjustedRandIndex

col_trade <- c("Food PTAs (main)" = "#E69F00", "All PTAs" = "#0072B2")
theme_diag <- theme_minimal(base_size = 7) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        strip.text = element_text(face = "bold", hjust = 0))

save_both <- function(p, name, w, h) {
  ggsave(file.path(fig_out, paste0(name, ".pdf")), p, width = w, height = h, units = "mm")
  ggsave(file.path(fig_out, paste0(name, ".png")), p, width = w, height = h, units = "mm",
         dpi = 300, bg = "white")
  cat("Saved", name, "\n")
}

# ============================================
# 1. DIVERGENCE YEAR BY YEAR
# ============================================
cat("\n=== 1. Divergence, food PTAs vs all PTAs (years with >= 20 states in common) ===\n")

read_year <- function(tag) {
  read_csv(file.path(data_out, paste0("divergence_year_summary_", tag, ".csv")),
           show_col_types = FALSE) %>%
    filter(reliable, year >= 1990)
}
main   <- read_year("nonuniversal_3net_pair")
allpta <- read_year("nonuniversal_3net_pair_allpta")

trade_comp <- c("PTA_food vs IEA_food"    = "Trade vs food-production IEAs",
                "PTA_food vs IEA_climate" = "Trade vs climate-hazard IEAs")

div_trade <- bind_rows(main   %>% mutate(trade = "Food PTAs (main)"),
                       allpta %>% mutate(trade = "All PTAs")) %>%
  filter(comparison %in% names(trade_comp)) %>%
  mutate(panel = factor(trade_comp[comparison], levels = trade_comp),
         trade = factor(trade, levels = names(col_trade)))

# Reference: divergence between the two IEA networks (main run), drawn in both panels
iea_ref <- main %>%
  filter(comparison == "IEA_food vs IEA_climate") %>%
  select(year, mean_divergence) %>%
  tidyr::crossing(panel = factor(trade_comp, levels = trade_comp))

p_div <- ggplot(div_trade, aes(year, mean_divergence)) +
  geom_line(data = iea_ref, colour = "grey55", linetype = "22", linewidth = 0.4) +
  geom_ribbon(aes(ymin = lo_95, ymax = hi_95, fill = trade), alpha = 0.2, colour = NA) +
  geom_line(aes(colour = trade), linewidth = 0.5) +
  facet_wrap(~ panel, nrow = 1) +
  scale_colour_manual(values = col_trade, name = NULL) +
  scale_fill_manual(values = col_trade, name = NULL) +
  scale_y_continuous(limits = c(0, 1.05), breaks = seq(0, 1, 0.2)) +
  labs(x = NULL, y = "Divergence (1 - ARI)",
       caption = "Grey dashed line: food-production vs climate-hazard IEAs (same in both runs).") +
  theme_diag

save_both(p_div, "Diag_divergence_food_vs_all_PTAs", 183, 80)

# Numbers behind the figure
div_trade %>%
  mutate(period = case_when(year < 2000 ~ "1990-1999", year < 2008 ~ "2000-2007",
                            year < 2016 ~ "2008-2015", TRUE ~ "2016-2022")) %>%
  group_by(panel, trade, period) %>%
  summarise(text = sprintf("%.2f (%d yrs, %d-%d states)", mean(mean_divergence), n(),
                           min(n_common), max(n_common)), .groups = "drop") %>%
  pivot_wider(names_from = period, values_from = text) %>%
  print(width = Inf)

cat("\nFood-production vs climate-hazard IEAs (reference), same years:\n")
main %>% filter(comparison == "IEA_food vs IEA_climate") %>%
  mutate(period = case_when(year < 2000 ~ "1990-1999", year < 2008 ~ "2000-2007",
                            year < 2016 ~ "2008-2015", TRUE ~ "2016-2022")) %>%
  group_by(period) %>% summarise(divergence = round(mean(mean_divergence), 2), years = n()) %>%
  print()

# ============================================
# 2. NULL MODEL FOR THE ALL-PTAs NETWORK
# ============================================
cat("\n=== 2. Null model, all PTAs (same settings as GFG_modularity_null.R) ===\n")

n_null <- 50; n_obs_runs <- 10; min_nodes <- 20
set.seed(2026)

build_graph <- function(d, flag, weight) {
  edges <- d %>% filter(.data[[flag]] %in% TRUE) %>%
    transmute(country1, country2, weight = .data[[weight]]) %>% distinct()
  if (nrow(edges) == 0) return(NULL)
  graph_from_data_frame(edges, directed = FALSE)
}
louvain_Q <- function(g) modularity(cluster_louvain(g))
null_Q <- function(g) {
  g_r <- rewire(g, keeping_degseq(niter = 10 * ecount(g)))
  E(g_r)$weight <- sample(E(g)$weight)
  louvain_Q(g_r)
}

panel_all <- readRDS(file.path(data_out, "panel_data_allpta.rds"))

t0 <- Sys.time()
null_allpta <- map_dfr(1990:2022, function(y) {
  g <- build_graph(filter(panel_all, Year == y), "IsFoodRelated_trend", "n_pta_agreements")
  if (is.null(g) || vcount(g) < min_nodes) return(NULL)
  q_obs  <- mean(replicate(n_obs_runs, louvain_Q(g)))
  q_null <- replicate(n_null, null_Q(g))
  if (y %% 5 == 0) cat("  year", y, "\n")
  tibble(network = "PTA_all", year = y, n_countries = vcount(g), density = edge_density(g),
         n_communities = length(unique(membership(cluster_louvain(g)))),
         Q_obs = q_obs, Q_null_mean = mean(q_null), Q_excess = q_obs - mean(q_null),
         p_emp = mean(q_null >= q_obs))
})
cat(sprintf("Done in %.1f minutes\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
write_csv(null_allpta, file.path(data_out, "Diag_modularity_null_by_year_allpta.csv"))

null_food <- read_csv(file.path(data_out, "modularity_null_by_year.csv"), show_col_types = FALSE) %>%
  filter(network == "PTA_food")

null_both <- bind_rows(
  null_food   %>% transmute(trade = "Food PTAs (main)", year, n_countries, density, Q_obs, Q_excess, p_emp),
  null_allpta %>% transmute(trade = "All PTAs",         year, n_countries, density, Q_obs, Q_excess, p_emp)) %>%
  mutate(trade = factor(trade, levels = names(col_trade)),
         period = case_when(year < 2000 ~ "1990-1999", year < 2008 ~ "2000-2007",
                            year < 2016 ~ "2008-2015", TRUE ~ "2016-2022"))

cat("\nPer period: states, density, observed Q, excess Q, years above the null\n")
null_both %>%
  group_by(trade, period) %>%
  summarise(states = round(mean(n_countries)), density = round(mean(density), 2),
            Q_obs = round(mean(Q_obs), 2), Q_excess = round(mean(Q_excess), 2),
            above_null = sprintf("%d/%d", sum(p_emp < 0.05), n()), .groups = "drop") %>%
  print(n = Inf, width = Inf)

cat("\nAll PTAs: number of Louvain communities per year (one run)\n")
print(null_allpta %>% select(year, n_countries, n_communities), n = Inf)

p_null <- ggplot(null_both, aes(year, Q_excess, colour = trade)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
  geom_line(linewidth = 0.5) +
  geom_point(aes(shape = p_emp < 0.05), size = 1) +
  scale_colour_manual(values = col_trade, name = NULL) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1),
                     labels = c(`TRUE` = "Above null (p < 0.05)", `FALSE` = "Not above null"),
                     name = NULL) +
  labs(x = NULL, y = "Excess modularity (observed - null)") +
  theme_diag

save_both(p_null, "Diag_modularity_food_vs_all_PTAs", 120, 80)

# ============================================
# 3. COALITIONS IN 2022
# ============================================
cat("\n=== 3. Coalitions in 2022 (one Louvain run per network; labels are arbitrary) ===\n")

panel_main <- readRDS(file.path(data_out, "panel_data_main.rds"))
nets_2022 <- list(
  food_PTAs   = list(panel_main, "IsFoodRelated_trend",      "n_pta_agreements"),
  all_PTAs    = list(panel_all,  "IsFoodRelated_trend",      "n_pta_agreements"),
  food_IEAs   = list(panel_main, "IsFoodNoUniversal_iea",    "n_iea_food_nouniversal_agreements"),
  climate_IEAs= list(panel_main, "IsClimateNoUniversal_iea", "n_iea_climate_nouniversal_agreements"))

set.seed(2022)
coal <- imap(nets_2022, function(x, nm) {
  g <- build_graph(filter(x[[1]], Year == 2022), x[[2]], x[[3]])
  m <- membership(cluster_louvain(g))
  tibble(iso3c = names(m), !!nm := as.integer(m))
}) %>% reduce(full_join, by = "iso3c")

if (requireNamespace("countrycode", quietly = TRUE)) {
  coal <- coal %>% mutate(country = countrycode::countrycode(
    iso3c, "iso3c", "country.name", warn = FALSE,
    custom_match = c(EU = "European Union", XKX = "Kosovo"))) %>%
    relocate(country, .after = iso3c)
} else coal$country <- coal$iso3c
write_csv(coal %>% arrange(all_PTAs, food_PTAs), file.path(data_out, "Diag_coalitions_2022.csv"))

show_coalitions <- function(col) {
  cat(sprintf("\n--- %s: coalitions in 2022 ---\n", col))
  coal %>% filter(!is.na(.data[[col]])) %>%
    group_by(coalition = .data[[col]]) %>%
    summarise(states = n(),
              members = paste(head(sort(country), 12), collapse = ", "), .groups = "drop") %>%
    arrange(desc(states)) %>%
    mutate(members = paste0(members, if_else(states > 12, ", ...", ""))) %>%
    { for (i in seq_len(nrow(.))) cat(sprintf("%d (%d states): %s\n", .$coalition[i], .$states[i], .$members[i])) }
}
walk(c("food_PTAs", "all_PTAs", "food_IEAs", "climate_IEAs"), show_coalitions)

cat("\n--- Food-PTA coalitions (rows) vs all-PTA coalitions (columns), states in both ---\n")
print(table(food_PTAs = coal$food_PTAs, all_PTAs = coal$all_PTAs))

cat("\n--- ARI in 2022 (states in both networks; one run, indicative) ---\n")
pairs <- list(c("food_PTAs", "all_PTAs"), c("food_PTAs", "food_IEAs"), c("all_PTAs", "food_IEAs"),
              c("food_PTAs", "climate_IEAs"), c("all_PTAs", "climate_IEAs"), c("food_IEAs", "climate_IEAs"))
walk(pairs, function(p) {
  d <- coal %>% filter(!is.na(.data[[p[1]]]), !is.na(.data[[p[2]]]))
  cat(sprintf("%-12s vs %-12s: %3d states, ARI %.2f (divergence %.2f), coalitions %d vs %d\n",
              p[1], p[2], nrow(d), ari_fun(d[[p[1]]], d[[p[2]]]), 1 - ari_fun(d[[p[1]]], d[[p[2]]]),
              n_distinct(d[[p[1]]]), n_distinct(d[[p[2]]])))
})

cat("\n✓ Diagnostics done. Send Diag_log_<date>.txt and the two Diag_ figures.\n")
sink()
close(log_con)
