# ============================================
# MAPS OF STATE COALITIONS  (11 Dec 2026)
# ============================================
# One world map per network (without near-universal agreements), each state
# coloured by the coalition it belongs to. Coalitions are matched across the
# three networks: the same letter and colour means "the coalition in this
# network that overlaps most with that coalition in the food PTA network".
# A state with the same colour in all three panels is grouped with the same
# partners in all three; colour changes between panels are divergence.
#
# How the coalitions are chosen: Louvain is run 50 times per network and year
# (seeds 1001-1050, as in GFG_divergence_main.R), and the run with the highest
# modularity is mapped. The divergence results average over all 50 runs, so the
# map shows one representative partition, not the only possible one.
#
# Matching across networks: for each network, its coalitions are paired with
# the food-PTA coalitions in order of largest overlap (states in both
# networks); unmatched coalitions get new letters.
#
# Needs: igraph, sf, rnaturalearth, rnaturalearthdata. Run in 03_Data.
# Output: Hedlund_NS_figures_vs1/FigS3_coalition_maps_<year>.pdf/.png
#         Hedlund_NS_output_data/coalitions_mapped_<year>.csv
# ============================================

library(tidyverse)
library(igraph)
library(sf)

data_out <- "Hedlund_NS_output_data"
fig_out  <- "Hedlund_NS_figures_vs1"

map_years <- c(2022)          # e.g. c(2000, 2022) for one figure per year
seeds     <- 1001:1050
min_size  <- 3                # coalitions smaller than this are drawn as "small coalitions"

networks <- list(
  "Food PTAs"            = c(flag = "IsFoodRelated_trend",      weight = "n_pta_agreements"),
  "Food-production IEAs" = c(flag = "IsFoodNoUniversal_iea",    weight = "n_iea_food_nouniversal_agreements"),
  "Climate-hazard IEAs"  = c(flag = "IsClimateNoUniversal_iea", weight = "n_iea_climate_nouniversal_agreements")
)
reference <- "Food PTAs"

panel_data <- if (exists("panel_data")) panel_data else
  readRDS(file.path(data_out, "panel_data_main.rds"))

# Colour-blind-safe palette (Okabe-Ito plus Tol's muted colours)
# Order chosen so that no two similar hues (e.g. two greens or two blues) sit
# next to each other in the legend.
pal <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#CC79A7", "#D55E00",
         "#8C510A", "#542788", "#999933", "#882255", "#0072B2", "#332288",
         "#117733", "#DDCC77")

# ---------- helpers ----------
build_graph <- function(d, flag, weight) {
  edges <- d %>% filter(.data[[flag]] %in% TRUE) %>%
    transmute(country1, country2, weight = .data[[weight]]) %>% distinct()
  if (nrow(edges) == 0) return(NULL)
  graph_from_data_frame(edges, directed = FALSE)
}

best_partition <- function(g) {
  runs <- lapply(seeds, function(s) { set.seed(s); cluster_louvain(g) })
  best <- runs[[which.max(sapply(runs, modularity))]]
  tibble(iso = names(membership(best)), community = as.integer(membership(best)),
         Q = modularity(best))
}

# Pair the coalitions of `x` with those of `ref` by largest overlap (greedy)
match_to_reference <- function(x, ref) {
  ov <- inner_join(x, ref, by = "iso", suffix = c("", "_ref")) %>%
    count(community, label_ref = label, name = "overlap") %>% arrange(desc(overlap))
  lab <- c(); used <- c()
  for (i in seq_len(nrow(ov))) {
    cm <- as.character(ov$community[i])
    if (!cm %in% names(lab) && !ov$label_ref[i] %in% used) {
      lab[cm] <- ov$label_ref[i]; used <- c(used, ov$label_ref[i])
    }
  }
  x %>% mutate(label = unname(lab[as.character(community)]))
}

world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") %>%
  mutate(iso = recode(adm0_a3, KOS = "XKX", SDS = "SSD", PSX = "PSE", SAH = "ESH",
                      GRL = "DNK",      # Greenland drawn with Denmark (not a party itself)
                      PRI = "USA")) %>% # Puerto Rico drawn with the United States
  filter(adm0_a3 != "ATA") %>%
  select(iso)

# ---------- one figure per year ----------
for (yr in map_years) {
  d <- filter(panel_data, Year == yr)

  parts <- imap(networks, function(nw, nm) {
    g <- build_graph(d, nw[["flag"]], nw[["weight"]])
    best_partition(g) %>% mutate(network = nm)
  })

  # Reference network: letters by coalition size
  ref <- parts[[reference]] %>%
    add_count(community, name = "size") %>%
    mutate(label = LETTERS[dense_rank(-size * 1000 + community)]) %>%
    select(-size)
  next_letter <- n_distinct(ref$label)

  labelled <- list(ref)
  for (nm in setdiff(names(networks), reference)) {
    x <- match_to_reference(parts[[nm]], ref)
    unmatched <- sort(unique(x$community[is.na(x$label)]))
    if (length(unmatched)) {
      new <- LETTERS[next_letter + seq_along(unmatched)]
      x$label[is.na(x$label)] <- new[match(x$community[is.na(x$label)], unmatched)]
      next_letter <- next_letter + length(unmatched)
    }
    labelled[[nm]] <- x
  }

  coal <- bind_rows(labelled) %>%
    group_by(network, label) %>% mutate(size = n()) %>% ungroup() %>%
    mutate(label = if_else(size < min_size, "Small coalitions", label))
  write_csv(coal %>% select(network, iso, coalition = label, size, Q),
            file.path(data_out, paste0("coalitions_mapped_", yr, ".csv")))

  cat(sprintf("\n=== %d: coalitions per network (best of %d Louvain runs) ===\n", yr, length(seeds)))
  coal %>% distinct(network, label, size, Q) %>% arrange(network, label) %>%
    group_by(network) %>%
    summarise(Q = round(first(Q), 2), coalitions = paste0(label, " (", size, ")", collapse = ", ")) %>%
    print(width = Inf)

  # Map data: every country in every panel; grey if not in that network
  map_long <- do.call(rbind, lapply(names(networks), function(nm) {
    w <- world; w$network <- nm; w
  })) %>%
    left_join(coal %>% select(network, iso, label), by = c("network", "iso")) %>%
    mutate(network = factor(network, levels = names(networks)),
           label = replace_na(label, "Not in network"))

  letters_used <- sort(setdiff(unique(map_long$label), c("Not in network", "Small coalitions")))
  fill_vals <- c(setNames(rep(pal, length.out = length(letters_used)), letters_used),
                 "Small coalitions" = "grey45", "Not in network" = "grey90")
  map_long$label <- factor(map_long$label, levels = names(fill_vals))

  p <- ggplot(map_long) +
    geom_sf(aes(fill = label), colour = "white", linewidth = 0.05) +
    facet_wrap(~ network, ncol = 1) +
    scale_fill_manual(values = fill_vals, name = "Coalition", drop = TRUE) +
    coord_sf(crs = "+proj=robin", expand = FALSE) +
    theme_void(base_size = 7) +
    theme(strip.text = element_text(face = "bold", hjust = 0, size = 7),
          legend.position = "right", legend.key.size = unit(3, "mm"))

  f <- file.path(fig_out, paste0("FigS3_coalition_maps_", yr))
  ggsave(paste0(f, ".pdf"), p, width = 120, height = 170, units = "mm")
  ggsave(paste0(f, ".png"), p, width = 120, height = 170, units = "mm", dpi = 300, bg = "white")
  cat("Saved", basename(f), "(.pdf, .png)\n")
  cat("Nodes not drawn (too small for the map or not countries):",
      paste(setdiff(unique(coal$iso), world$iso), collapse = ", "), "\n")
}
