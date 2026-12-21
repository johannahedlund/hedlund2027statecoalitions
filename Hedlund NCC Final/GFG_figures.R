# ============================================
# FIGURES FOR THE PAPER  (Nature journals format)
# ============================================
# Builds the main and supplementary figures from the saved outputs, so no
# analysis is re-run here.
#
# Formatted to the Nature research figure guide (Nature Sustainability,
# Nature Climate Change, Nature Food):
#   - widths: 89 mm (single column), 120/136 mm (1.5 columns), 183 mm (double);
#     maximum height 170 mm
#   - sans-serif font (Arial/Helvetica); ALL text 7 pt; panel labels 8 pt bold
#     lower-case (a, b, c)
#   - no titles inside figures (the title goes in the figure legend)
#   - black text, colour-blind-safe colours (Okabe-Ito palette, as recommended
#     in the guide), no red/green pairs; keys inside the figure
#   - main figures as editable vector PDF with embedded fonts (cairo_pdf);
#     Extended Data / supplementary figures also as 300 dpi JPEG
#   - a PNG preview of every figure, for checking only (not for submission)
#
# Requires:
#   - panel_data in memory (from GFG_preprocessingdatabase_main.R)  -> Fig 2
#   - modularity_null_by_year.csv            (GFG_modularity_null.R)  -> Fig 3, Fig S1
#   - divergence_year_summary_*.csv          (GFG_divergence_main.R)  -> Fig 4, Fig S2
#       nonuniversal_3net_pair  (main)
#       nonuniversal_3net_all   (robustness)
#       full_3net_all           (full networks)
# ============================================

library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(stringr)
library(ggplot2)
library(patchwork)

# ---------- OUTPUT FOLDERS ----------
# Relative to the working directory (the folder that holds iea_climate_decisions.csv,
# i.e. 03_Data). Change these two lines if your folders move.
data_out <- "Hedlund_NS_output_data"     # all CSV outputs
fig_out  <- "Hedlund_NS_figures_vs1"     # all figures
dir.create(data_out, showWarnings = FALSE)
dir.create(fig_out,  showWarnings = FALSE)
out_dir <- fig_out

# panel_data: handed over by GFG_run_all.R; when this script is run on its own,
# read the copy that GFG_run_all.R saved (main rule, IEA memberships end).
if (!exists("panel_data")) {
  panel_file <- file.path(data_out, "panel_data_main.rds")
  if (!file.exists(panel_file))
    stop("panel_data not found. Run GFG_run_all.R first, or set the working directory to 03_Data.")
  panel_data <- readRDS(panel_file)
  cat(sprintf("Read %s (%d rows)\n", panel_file, nrow(panel_data)))
}

# Figure widths (mm), per the Nature figure guide
w_single <- 89
w_onehalf <- 120
w_double <- 183
h_max    <- 170

# ============================================
# SHARED STYLE
# ============================================

# Font: Arial if available on this computer, otherwise the default sans-serif
font_family <- "Arial"
if (requireNamespace("systemfonts", quietly = TRUE) &&
    !"Arial" %in% systemfonts::system_fonts()$family) {
  font_family <- "sans"
}

pt <- ggplot2::.pt   # converts points to ggplot's text size units (mm)

# Colours: Okabe-Ito palette (recommended in the Nature figure guide), checked
# for colour-blind separation. Networks and comparisons use different colours,
# so a colour never means two things. Line type separates the network layers.
col_network <- c(PTA_food    = "#0072B2",   # blue
                 IEA_food    = "#D55E00",   # vermillion
                 IEA_climate = "#009E73")   # bluish green
# NETWORK NAMES: one place for all figures. The same names are used in the
# conceptual figure (GFG_figure_concept.R) and should be used in the text.
# Figs. 2, 3 and S1 show both layers; for trade, "All agreements" includes the
# GATT/WTO, which is not a PTA, so the network is named "Food trade agreements"
# there. Fig. 4 shows only food PTAs (lab_comp below keeps "Food PTAs").
lab_network <- c(PTA_food    = "Food trade agreements",
                 IEA_food    = "Food-production IEAs",
                 IEA_climate = "Climate-hazard IEAs")

layer_levels <- c("All agreements", "Without near-universal treaties")
lty_layer    <- c("All agreements" = "solid",
                  "Without near-universal treaties" = "22")

col_comp <- c("PTA_food vs IEA_food"    = "#CC79A7",   # reddish purple
              "PTA_food vs IEA_climate" = "#E69F00",   # orange
              "IEA_food vs IEA_climate" = "#56B4E9")   # sky blue
lab_comp <- c("PTA_food vs IEA_food"    = "Food PTAs vs food-production IEAs",
              "PTA_food vs IEA_climate" = "Food PTAs vs climate-hazard IEAs",
              "IEA_food vs IEA_climate" = "Food-production IEAs vs climate-hazard IEAs")
# Two-line versions for direct labels at the line ends
lab_comp_wrapped <- c("PTA_food vs IEA_food"    = "Food PTAs vs\nfood-production IEAs",
                      "PTA_food vs IEA_climate" = "Food PTAs vs\nclimate-hazard IEAs",
                      "IEA_food vs IEA_climate" = "Food-production IEAs vs\nclimate-hazard IEAs")

lw_data <- 0.5    # data lines (~1 pt)
lw_axis <- 0.25   # axes and reference lines (~0.5 pt)

theme_nature <- theme_classic(base_size = 7, base_family = font_family) +
  theme(
    text               = element_text(colour = "black", size = 7),
    axis.text          = element_text(colour = "black", size = 7),
    axis.title         = element_text(colour = "black", size = 7),
    axis.line          = element_line(colour = "black", linewidth = lw_axis),
    axis.ticks         = element_line(colour = "black", linewidth = lw_axis),
    axis.ticks.length  = unit(1, "mm"),
    panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.2),
    legend.position    = "bottom",
    legend.title       = element_blank(),
    legend.text        = element_text(size = 7),
    legend.key.width   = unit(6, "mm"),
    legend.key.height  = unit(3, "mm"),
    legend.margin      = margin(0, 0, 0, 0),
    legend.spacing.y   = unit(0, "mm"),
    strip.background   = element_blank(),
    strip.text         = element_text(face = "bold", size = 7, hjust = 0),
    plot.tag           = element_text(face = "bold", size = 8),
    plot.margin        = margin(2, 4, 2, 2)
  )

# Main figures: vector PDF with embedded fonts. Supplementary/Extended Data:
# also JPEG at 300 dpi. Every figure gets a PNG preview for checking.
save_fig <- function(p, name, width_mm, height_mm, raster_for_submission = FALSE) {
  stopifnot(height_mm <= h_max)
  ggsave(file.path(out_dir, paste0(name, ".pdf")), p,
         width = width_mm, height = height_mm, units = "mm", device = cairo_pdf)
  if (raster_for_submission) {
    ggsave(file.path(out_dir, paste0(name, ".jpg")), p,
           width = width_mm, height = height_mm, units = "mm", dpi = 300, bg = "white")
  }
  ggsave(file.path(out_dir, paste0(name, "_preview.png")), p,
         width = width_mm, height = height_mm, units = "mm", dpi = 300, bg = "white")
  cat(sprintf("Saved %s (%d x %d mm)\n", name, width_mm, height_mm))
}

# Period boundaries (same as GFG_divergence_main.R)
period_breaks <- c(1999.5, 2007.5, 2015.5)
period_labels <- tibble(
  x     = c(1994.5, 2003.5, 2011.5, 2019),
  label = c("1990-1999", "2000-2007", "2008-2015", "2016-2022")
)

# ============================================
# FIG 2: SIZE OF THE NETWORKS OVER TIME  (double column)
# Legend (suggestion): Size of the three cooperation networks, 1950-2022.
# a, Number of states. b, Number of tied pairs of states (logarithmic scale).
# Solid lines: all agreements; dashed lines: without near-universal treaties
# (100 or more parties).
# ============================================

net_defs <- tribble(
  ~network,      ~layer,                            ~flag,
  "PTA_food",    "All agreements",                  "IsTradeFull",            # FIX 11: + GATT/WTO
  "PTA_food",    "Without near-universal treaties", "IsFoodRelated_trend",
  "IEA_food",    "All agreements",                  "IsFoodRelated_iea",
  "IEA_food",    "Without near-universal treaties", "IsFoodNoUniversal_iea",
  "IEA_climate", "All agreements",                  "IsClimateRelated_iea",
  "IEA_climate", "Without near-universal treaties", "IsClimateNoUniversal_iea"
)

size_by_year <- pmap_dfr(net_defs, function(network, layer, flag) {
  panel_data %>%
    filter(.data[[flag]] %in% TRUE) %>%
    group_by(Year) %>%
    summarise(states = n_distinct(c(country1, country2)),
              pairs  = n(), .groups = "drop") %>%
    mutate(network = network, layer = layer)
}) %>%
  filter(Year >= 1950) %>%
  mutate(network = factor(network, levels = names(col_network)),
         layer   = factor(layer, levels = layer_levels))

# Exact numbers behind Fig. 2 (for reporting in the text).
#   states         = states party to at least one agreement of this type that year
#   pairs          = pairs of states that share at least one such agreement
#   possible_pairs = pairs there could be among those states, n * (n - 1) / 2
#   density        = pairs / possible_pairs (1 = every state tied to every other)
size_table <- size_by_year %>%
  mutate(possible_pairs = states * (states - 1) / 2,
         density        = round(pairs / possible_pairs, 3)) %>%
  arrange(network, layer, Year)

write_csv(size_table, file.path(data_out, "Fig2_network_size_numbers.csv"))

cat("\n=== Network size in selected years (full table in Fig2_network_size_numbers.csv) ===\n")
size_table %>%
  filter(Year %in% c(1950, 1970, 1990, 2000, 2010, 2020, 2022)) %>%
  select(network, layer, Year, states, pairs, possible_pairs, density) %>%
  print(n = Inf, width = Inf)

base_lines <- function(d, yvar) {
  ggplot(d, aes(Year, .data[[yvar]], colour = network, linetype = layer)) +
    geom_line(linewidth = lw_data) +
    scale_colour_manual(values = col_network, labels = lab_network) +
    scale_linetype_manual(values = lty_layer) +
    scale_x_continuous(breaks = seq(1950, 2020, 10), expand = expansion(mult = c(0.01, 0.02))) +
    theme_nature
}

p1a <- base_lines(size_by_year, "states") +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Number of states")

p1b <- base_lines(size_by_year, "pairs") +
  scale_y_log10(labels = scales::label_comma()) +
  labs(x = NULL, y = "Number of tied pairs of states")

fig1 <- (p1a | p1b) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "a") &
  guides(colour = guide_legend(order = 1, nrow = 1),
         linetype = guide_legend(order = 2, nrow = 1)) &
  theme(legend.position = "bottom", legend.box = "vertical",
        plot.tag = element_text(face = "bold", size = 8, family = font_family))

save_fig(fig1, "Fig2_network_size", w_double, 75)

# ============================================
# FIG 3 (RQ1): DO COALITIONS FORM?  (1.5 columns)
# Legend (suggestion): Excess modularity of each network, 1990-2022: observed
# modularity (Louvain algorithm, mean of 10 runs) minus the mean modularity of
# 50 degree-preserving randomizations. Values above zero indicate community
# structure beyond what the number of ties per state would produce. Solid lines:
# all agreements; dashed lines: without near-universal treaties.
# ============================================

null_by_year <- read_csv(file.path(data_out, "modularity_null_by_year.csv"), show_col_types = FALSE) %>%
  mutate(
    base  = case_when(str_starts(network, "PTA")      ~ "PTA_food",
                      str_starts(network, "IEA_food") ~ "IEA_food",
                      TRUE                            ~ "IEA_climate"),
    base  = factor(base, levels = names(col_network)),
    # FIX 11: "PTA_food" (PTAs only) is the trade network WITHOUT near-universal
    # agreements; "PTA_food_full" adds the GATT/WTO
    layer = factor(if_else(str_detect(network, "nonuniversal") | network == "PTA_food",
                           layer_levels[2], layer_levels[1]),
                   levels = layer_levels)
  )

fig2 <- ggplot(null_by_year, aes(year, Q_excess, colour = base, linetype = layer)) +
  geom_hline(yintercept = 0, colour = "black", linewidth = lw_axis) +
  geom_line(linewidth = lw_data) +
  scale_colour_manual(values = col_network, labels = lab_network) +
  scale_linetype_manual(values = lty_layer) +
  scale_x_continuous(breaks = seq(1990, 2020, 10)) +
  guides(colour = guide_legend(order = 1, ncol = 1),
         linetype = guide_legend(order = 2, ncol = 1)) +
  labs(x = NULL, y = "Excess modularity (observed - null Q)") +
  theme_nature +
  theme(legend.box = "horizontal")

save_fig(fig2, "Fig3_excess_modularity", w_onehalf, 85)

# ============================================
# FIG 4 (RQ2): DO COALITIONS ALIGN?  (double column; main analysis)
# Legend (suggestion): Structural divergence (1 - ARI) between the community
# structures of each pair of networks, 1990-2022, without near-universal
# treaties. Each comparison uses all states present in both networks. Lines:
# mean of 50 Louvain runs; shaded bands: 95% interval across runs. 0 = identical
# coalitions; 1 = no more overlap than chance. Years with fewer than 20 states
# in common are omitted. Dotted lines mark the periods used in the text.
# ============================================

read_div <- function(tag) {
  read_csv(file.path(data_out, paste0("divergence_year_summary_", tag, ".csv")), show_col_types = FALSE) %>%
    filter(reliable, year >= 1990) %>%
    mutate(comparison = factor(comparison, levels = names(col_comp)))
}

# Place line-end labels: start from the highest line, keep each label below
# `top` (so it clears the dashed line at 1) and at least `gap` below the one
# above it, so two-line labels never overlap.
spread <- function(y, gap, top = 0.94) {
  o <- order(y, decreasing = TRUE); ys <- y[o]
  ys[1] <- min(ys[1], top)
  for (i in seq_along(ys)[-1]) ys[i] <- min(ys[i], ys[i - 1] - gap)
  y[o] <- ys; y
}

div_plot <- function(d, direct_labels = TRUE, period_text = TRUE, label_pt = 7) {
  p <- ggplot(d, aes(year, mean_divergence, colour = comparison, fill = comparison)) +
    geom_vline(xintercept = period_breaks, colour = "grey60", linewidth = lw_axis, linetype = "dotted") +
    geom_hline(yintercept = 1, colour = "black", linewidth = lw_axis, linetype = "dashed") +
    annotate("text", x = 1990, y = 1.03, label = "No more overlap than chance",
             hjust = 0, vjust = 0, size = 7 / pt, family = font_family, colour = "black") +
    geom_ribbon(aes(ymin = lo_95, ymax = hi_95), alpha = 0.25, colour = NA) +
    geom_line(linewidth = lw_data) +
    scale_colour_manual(values = col_comp, labels = lab_comp) +
    scale_fill_manual(values = col_comp, labels = lab_comp) +
    scale_y_continuous(limits = c(0, 1.12), breaks = seq(0, 1, 0.2),
                       expand = expansion(mult = c(0, 0))) +
    labs(x = NULL, y = "Structural divergence (1 - ARI)") +
    theme_nature

  if (period_text) {
    p <- p + geom_text(data = period_labels, aes(x = x, y = 0.04, label = label),
                       inherit.aes = FALSE, size = 7 / pt, family = font_family, colour = "black")
  }

  if (direct_labels) {
    ends <- d %>% group_by(comparison) %>% filter(year == max(year)) %>% ungroup() %>%
      mutate(label_y = spread(mean_divergence, gap = 0.1))
    p <- p +
      geom_text(data = ends, aes(x = year + 0.6, y = label_y,
                                 label = lab_comp_wrapped[as.character(comparison)]),
                hjust = 0, size = label_pt / pt, lineheight = 0.9, family = font_family,
                colour = "black", show.legend = FALSE) +
      scale_x_continuous(breaks = seq(1990, 2020, 5), limits = c(1990, 2034),
                         expand = expansion(mult = c(0.01, 0)))
  } else {
    p <- p + scale_x_continuous(breaks = seq(1990, 2020, 5))
  }
  p
}

# 1.5 columns (136 mm) and taller, so the text reads larger relative to the
# plot. Key under the plot (one comparison per row, as the labels are long).
fig3 <- div_plot(read_div("nonuniversal_3net_pair"), direct_labels = FALSE) +
  guides(colour = guide_legend(ncol = 1), fill = guide_legend(ncol = 1))

save_fig(fig3, "Fig4_divergence_main", 136, 100)

# ============================================
# FIG S1: OBSERVED MODULARITY AGAINST THE NULL RANGE  (double column)
# Legend (suggestion): Observed modularity (coloured line) and the modularity
# of 50 degree-preserving randomizations (grey band: 0 to the 95th percentile;
# dashed line: null mean), by network (columns) and layer (rows), 1990-2022.
# For trade, "all agreements" includes the GATT/WTO, the near-universal
# trade agreement; "without near-universal treaties" is food PTAs only.
# ============================================

null_grid <- null_by_year %>%      # FIX 11: trade now has both layers
  mutate(net_label = factor(lab_network[as.character(base)], levels = lab_network))

figS1 <- ggplot(null_grid, aes(year)) +
  geom_ribbon(aes(ymin = 0, ymax = Q_null_hi95), fill = "grey85") +
  geom_line(aes(y = Q_null_mean), colour = "grey40", linetype = "dashed", linewidth = lw_axis) +
  geom_line(aes(y = Q_obs, colour = base), linewidth = lw_data, show.legend = FALSE) +
  scale_colour_manual(values = col_network) +
  facet_grid(layer ~ net_label, labeller = label_wrap_gen(width = 24)) +
  scale_x_continuous(breaks = seq(1990, 2020, 10)) +
  labs(x = NULL, y = "Modularity (Q)") +
  theme_nature +
  theme(strip.text.y = element_text(angle = 0, hjust = 0, size = 7),
        panel.spacing = unit(4, "mm"))

save_fig(figS1, "FigS1_modularity_null", w_double, 95, raster_for_submission = TRUE)

# ============================================
# FIG S2: ROBUSTNESS OF DIVERGENCE  (double column)
# Legend (suggestion): Structural divergence under the main specification and
# two robustness checks. a, Main analysis: without near-universal treaties,
# states present in both networks. b, Without near-universal treaties, only
# states present in all three networks. c, All agreements, including
# near-universal treaties, states present in all three networks. Lines and
# bands as in Fig. 4.
# ============================================

pS2 <- list(
  read_div("nonuniversal_3net_pair"),
  read_div("nonuniversal_3net_all"),
  read_div("full_3net_all")
) %>%
  map(~ div_plot(.x, direct_labels = FALSE, period_text = FALSE))

figS2 <- (pS2[[1]] / pS2[[2]] / pS2[[3]]) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "a") &
  guides(colour = guide_legend(nrow = 1), fill = guide_legend(nrow = 1)) &
  theme(legend.position = "bottom",
        plot.tag = element_text(face = "bold", size = 8, family = font_family))

save_fig(figS2, "FigS2_divergence_robustness", w_double, 165, raster_for_submission = TRUE)

cat("\n✓ All figures saved in", normalizePath(out_dir), "\n")
cat("  Submit the .pdf files (main) and .pdf/.jpg (supplementary); *_preview.png are for checking only.\n")
