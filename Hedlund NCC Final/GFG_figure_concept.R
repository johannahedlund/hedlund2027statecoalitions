# ============================================
# CONCEPTUAL FIGURE: TRANSBOUNDARY CLIMATE RISK CHAIN AND COOPERATION
# (Nature journals format, double column)
# ============================================
# a, The transboundary climate risk chain (IPCC AR6 terms): a climate hazard
#    strikes food production in one country and causes a local impact (a
#    production shortfall), whose size depends on the vulnerability of
#    production; food trade (transmission pathway) carries it to importing
#    countries as a transboundary impact. The transboundary impact is not
#    matched to an agreement type.
# b, The type of international cooperation matched to each component, and
#    the two research questions (labels only). The small networks are
#    illustrative: the same eight states, placed identically, grouped into
#    different coalitions.
#
# Draws on a canvas measured in millimetres, so positions are exact at print
# size. Uses the same colours, font and save settings as GFG_figures.R.
#
# Legend (suggestion):
# Fig. 1 | Transboundary climate risk and the cooperation that addresses it.
# a, A climate hazard causes a local impact on food production, whose size
# depends on the vulnerability of production, shaped by its environmental
# conditions. Food trade is the transmission pathway through which the
# shortfall becomes a transboundary impact in importing countries. The chain is
# simplified: hazards can also strike importing countries directly.
# b, Each of the first three components is matched to one type of international
# agreement, giving three cooperation networks; the transboundary impact is not
# matched to an agreement type. RQ1 asks whether each network forms distinct
# coalitions of states; RQ2 asks whether those coalitions involve the same
# states. The networks shown are illustrative: each node is the same state, in
# the same position, in all three networks; the networks differ in their ties
# and in which states form each coalition (filled and open circles).
# ============================================

library(ggplot2)
library(dplyr)
library(tibble)

# Output folder, relative to the working directory (03_Data); change if it moves
out_dir <- "Hedlund_NS_figures_vs1"
dir.create(out_dir, showWarnings = FALSE)

font_family <- "Arial"
if (requireNamespace("systemfonts", quietly = TRUE) &&
    !"Arial" %in% systemfonts::system_fonts()$family) {
  font_family <- "sans"
}
pt <- ggplot2::.pt

col_network <- c(PTA_food    = "#0072B2",
                 IEA_food    = "#D55E00",
                 IEA_climate = "#009E73")
col_impact  <- "grey45"   # transboundary impact: part of the chain, not matched to an agreement type

W <- 183; H <- 112          # canvas (mm)
txt  <- 7 / pt              # body text, 7 pt (same as all other figures)
head <- 7 / pt              # headings, 7 pt
lw   <- 0.25                # thin lines (~0.5 pt)

# ---------- helpers ----------
box <- function(x0, x1, y0, y1, col, alpha = 0.12, lwd = 0.4) {
  list(
    annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1,
             fill = "white", colour = NA),
    annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1,
             fill = col, alpha = alpha, colour = NA),
    annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1,
             fill = NA, colour = col, linewidth = lwd)
  )
}
label <- function(x, y, text, size = txt, face = "plain", hjust = 0.5, vjust = 0.5, colour = "black") {
  annotate("text", x = x, y = y, label = text, size = size, fontface = face,
           hjust = hjust, vjust = vjust, lineheight = 0.95,
           family = font_family, colour = colour)
}
arrow_seg <- function(x, y, xend, yend, col = "black", lwd = 0.4, type = "closed") {
  annotate("segment", x = x, y = y, xend = xend, yend = yend, colour = col,
           linewidth = lwd, arrow = arrow(length = unit(1.6, "mm"), type = type))
}

# ---------- column positions (four components) ----------
bw   <- 36                                  # box width
xs   <- c(4, 50, 96, 143)                   # left edges (four components)
xc   <- xs + bw / 2                         # centres
border_x <- xc[3]                           # border runs through the trade box

# ============================================
# PANEL a: THE RISK CHAIN
# ============================================
ya0 <- 66; ya1 <- 88                        # component boxes

p <- ggplot() +
  coord_fixed(xlim = c(0, W), ylim = c(0, H), expand = FALSE) +
  theme_void(base_family = font_family) +
  theme(plot.margin = margin(0, 0, 0, 0)) +
  
  # panel tags
  label(1, H - 2, "a", size = 8 / pt, face = "bold", hjust = 0, vjust = 1) +
  label(1, 57,    "b", size = 8 / pt, face = "bold", hjust = 0, vjust = 1) +
  
  # country zones
  annotate("rect", xmin = 2, xmax = border_x - 1, ymin = 62, ymax = 101,
           fill = "grey96", colour = NA) +
  annotate("rect", xmin = border_x + 1, xmax = W - 2, ymin = 62, ymax = 101,
           fill = "grey96", colour = NA) +
  # border drawn in pieces so it never runs through text
  annotate("segment", x = border_x, xend = border_x, y = 94.5, yend = 103,
           colour = "grey40", linewidth = lw, linetype = "22") +
  label(border_x, 105, "National border", colour = "grey20") +
  label(4, 98.5, "Producing (exporting) country", face = "bold", hjust = 0) +
  label(W - 4, 98.5, "Importing countries", face = "bold", hjust = 1) +
  
  # component headings
  label(xc[1], 92, "Hazard",               face = "bold") +
  label(xc[2], 92, "Local impact",         face = "bold") +
  label(xc[3], 92, "Transmission pathway", face = "bold") +
  label(xc[4], 92, "Transboundary impact",  face = "bold") +
  
  # component boxes
  box(xs[1], xs[1] + bw, ya0, ya1, col_network["IEA_climate"]) +
  box(xs[2], xs[2] + bw, ya0, ya1, col_network["IEA_food"]) +
  box(xs[3], xs[3] + bw, ya0, ya1, col_network["PTA_food"]) +
  box(xs[4], xs[4] + bw, ya0, ya1, col_impact) +
  
  label(xc[1], (ya0 + ya1) / 2,
        "Climate hazards\ndrought, flood, storm,\nheatwave, slow-onset\nchange") +
  label(xc[2], (ya0 + ya1) / 2,
        "Food production shortfall;\nits size depends on the\nvulnerability of production\n(soils, water, fish stocks)") +
  label(xc[3], (ya0 + ya1) / 2,
        "Food trade\ncarries the shortfall\nacross borders") +
  label(xc[4], (ya0 + ya1) / 2,
        "Reduced supply and\nhigher prices in\nimporting countries") +
  
  # arrows along the chain
  arrow_seg(xs[1] + bw + 1, 77, xs[2] - 1, 77) +
  arrow_seg(xs[2] + bw + 1, 77, xs[3] - 1, 77) +
  arrow_seg(xs[3] + bw + 1, 77, xs[4] - 1, 77)

# ============================================
# PANEL b: MATCHED COOPERATION AND RESEARCH QUESTIONS
# ============================================
yb0 <- 35; yb1 <- 52                        # agreement boxes

p <- p +
  # dotted links from component to agreement type
  annotate("segment", x = xc[1:3], xend = xc[1:3], y = ya0 - 1, yend = yb1 + 1,
           colour = "grey40", linewidth = lw, linetype = "dotted") +
  annotate("label", x = xs[1], y = 56, label = "International cooperation addressing each component",
           fontface = "bold", hjust = 0, size = txt, family = font_family,
           fill = "white", label.size = 0, label.padding = unit(0.6, "mm")) +
  
  box(xs[1], xs[1] + bw, yb0, yb1, col_network["IEA_climate"], alpha = 0.25) +
  box(xs[2], xs[2] + bw, yb0, yb1, col_network["IEA_food"],    alpha = 0.25) +
  box(xs[3], xs[3] + bw, yb0, yb1, col_network["PTA_food"],    alpha = 0.25) +
  
  label(xc[1], 48.5, "Climate-hazard IEAs", face = "bold") +
  label(xc[1], 41, "climate regime, natural-\ndisaster and desertification\nagreements") +
  label(xc[2], 48.5, "Food-production IEAs", face = "bold") +
  label(xc[2], 41, "agriculture, fisheries,\npesticide and fertilizer\nagreements") +
  label(xc[3], 48.5, "Food PTAs", face = "bold") +
  label(xc[3], 41, "preferential trade\nagreements covering\nfood products")

# ---------- illustrative networks: same 8 states, different coalitions ----------
nodes <- tibble(
  id = 1:8,
  dx = c(-11, -4, 4, 11, -11, -4, 4, 11),
  dy = c(  6,  9, 9,  6,  -3, -6, -6, -3)
)
# coalition membership (1 = filled, 2 = open) in each network
memb <- list(
  IEA_climate = c(1, 1, 2, 2, 1, 1, 2, 2),
  IEA_food    = c(1, 2, 2, 1, 1, 2, 2, 1),
  PTA_food    = c(1, 1, 1, 1, 2, 2, 2, 2)
)
net_y <- 22   # centre height of the mini networks

# Each network has two coalitions, but its ties differ, so the networks also
# differ in shape: climate-hazard IEAs have one tie between the coalitions,
# food-production IEAs two, and food PTAs one, plus an extra tie within each
# coalition.
extra <- list(IEA_climate = list(within = "none", bridges = 1),
              IEA_food    = list(within = "none", bridges = 2),
              PTA_food    = list(within = "one",  bridges = 1))

make_edges <- function(m, within = "none", bridges = 1) {
  ring <- function(ids) {
    cx <- mean(nodes$dx[ids]); cy <- mean(nodes$dy[ids])
    o  <- ids[order(atan2(nodes$dy[ids] - cy, nodes$dx[ids] - cx))]
    e  <- cbind(o, c(o[-1], o[1]))
    if (within == "all") e <- rbind(e, c(o[1], o[3]), c(o[2], o[4]))
    if (within == "one") e <- rbind(e, c(o[1], o[3]))
    e
  }
  a <- which(m == 1); b <- which(m == 2)
  d <- outer(a, b, function(i, j) (nodes$dx[i] - nodes$dx[j])^2 + (nodes$dy[i] - nodes$dy[j])^2)
  ord <- order(d)[seq_len(bridges)]                      # the closest pair(s)
  k <- arrayInd(ord, dim(d))
  rbind(ring(a), ring(b), cbind(a[k[, 1]], b[k[, 2]]))
}

for (i in 1:3) {
  nm <- names(memb)[i]
  cx <- xc[i]
  m  <- memb[[nm]]
  e  <- make_edges(m, extra[[nm]]$within, extra[[nm]]$bridges)
  ed <- tibble(x = cx + nodes$dx[e[, 1]], y = net_y + nodes$dy[e[, 1]],
               xend = cx + nodes$dx[e[, 2]], yend = net_y + nodes$dy[e[, 2]])
  nd <- nodes %>% mutate(x = cx + dx, y = net_y + dy, filled = m == 1)
  p <- p +
    annotate("segment", x = ed$x, y = ed$y, xend = ed$xend, yend = ed$yend,
             colour = col_network[nm], linewidth = 0.35, alpha = 0.8) +
    annotate("point", x = nd$x, y = nd$y, shape = 21, size = 2.2, stroke = 0.4,
             colour = "black", fill = ifelse(nd$filled, "grey25", "white"))
}

p <- p +
  label(xc[1], 10.5, "Climate-hazard IEA network") +
  label(xc[2], 10.5, "Food-production IEA network") +
  label(xc[3], 10.5, "Food PTA network") +
  
  # RQ1 brackets under each network
  annotate("segment", x = xs[1:3] + 2, xend = xs[1:3] + bw - 2, y = 7, yend = 7,
           colour = "black", linewidth = lw) +
  label(xc[1], 4, "RQ1: distinct coalitions?") +
  label(xc[2], 4, "RQ1: distinct coalitions?") +
  label(xc[3], 4, "RQ1: distinct coalitions?") +
  
  # RQ2 comparison arrows between networks
  annotate("segment", x = xs[1] + bw + 1, xend = xs[2] - 1, y = net_y + 2, yend = net_y + 2,
           colour = "black", linewidth = lw,
           arrow = arrow(length = unit(1.2, "mm"), ends = "both", type = "closed")) +
  annotate("segment", x = xs[2] + bw + 1, xend = xs[3] - 1, y = net_y + 2, yend = net_y + 2,
           colour = "black", linewidth = lw,
           arrow = arrow(length = unit(1.2, "mm"), ends = "both", type = "closed")) +
  label((xs[1] + bw + xs[2]) / 2, net_y + 5, "RQ2") +
  label((xs[2] + bw + xs[3]) / 2, net_y + 5, "RQ2") +
  
  # key for coalition symbols
  # key, placed just right of the food-trade network
  annotate("point", x = xs[3] + bw + 4, y = c(net_y + 3, net_y - 1), shape = 21, size = 2.2,
           stroke = 0.4, colour = "black", fill = c("grey25", "white")) +
  label(xs[3] + bw + 7, net_y + 3, "Coalition 1", hjust = 0) +
  label(xs[3] + bw + 7, net_y - 1, "Coalition 2", hjust = 0)

ggsave(file.path(out_dir, "Fig1_concept_TCR.pdf"), p,
       width = W, height = H, units = "mm", device = cairo_pdf)
ggsave(file.path(out_dir, "Fig1_concept_TCR_preview.png"), p,
       width = W, height = H, units = "mm", dpi = 300, bg = "white")
cat("Saved Fig1_concept_TCR (", W, "x", H, "mm)\n")