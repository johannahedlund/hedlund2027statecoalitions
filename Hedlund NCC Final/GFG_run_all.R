# ============================================
# RUN THE WHOLE ANALYSIS IN ONE GO
# ============================================
# Runs every script in the right order with the right settings, and saves all
# outputs to the two folders below. Run this file instead of the individual
# scripts; open those only to change the analysis itself.
#
# Order:
#   1. Preprocessing (main rule: IEA memberships end at withdrawal/termination)
#   2. Modularity null model                          -> Fig. 3, Fig. S1
#   3. Divergence, three specifications               -> Fig. 4, Fig. S2
#   4. Figures (Figs. 1-4, S1, S2)
#   5. Robustness (preprocessing + divergence, main specification):
#      5a. IEA memberships never end                          "_noend"
#      5b. All PTAs instead of food PTAs                      "_allpta"
#   6. Numbers for the text (modularity and divergence)
#
# To run ONLY the robustness checks (e.g. after adding one), set run_main <- FALSE:
# steps 1-4 are skipped and the main outputs from the last full run are kept.
#
# Everything printed is also written to a log file in the output-data folder
# (run_all_log_<date>.txt), so you can send that one file instead of copying
# from the console.
#
# Runtime: the null model and the divergence runs take most of the time
# (roughly 15-45 minutes in total, depending on the computer).
# ============================================

# ---------- SETTINGS (the only place to change them) ----------
project_dir <- "C:/Users/JohannaHedlund/OneDrive - SEI/02_Active_Projects/01_100593_FormasFood/03_Data/"
script_dir <- "C:/Users/JohannaHedlund/OneDrive - SEI/02_Active_Projects/01_100593_FormasFood/04_Code/261125/"

data_out <- "Hedlund_NS_output_data"     # all CSV outputs (relative to project_dir)
fig_out  <- "Hedlund_NS_figures_vs1"     # all figures

run_main       <- TRUE   # steps 1-4; set FALSE to rerun only the robustness checks
run_robustness <- TRUE   # step 5; set FALSE to skip it

# Divergence specifications: main analysis first, then the two robustness checks
divergence_specs <- list(
  list(iea_layer = "nonuniversal", common_set = "pair"),   # main analysis, Fig. 4
  list(iea_layer = "nonuniversal", common_set = "all"),    # Fig. S2b
  list(iea_layer = "full",         common_set = "all")     # Fig. S2c
)

# ---------- SET-UP ----------
setwd(project_dir)
dir.create(data_out, showWarnings = FALSE)
dir.create(fig_out,  showWarnings = FALSE)

log_file <- file.path(data_out, paste0("run_all_log_", format(Sys.Date()), ".txt"))
log_con  <- file(log_file, open = "wt")
sink(log_con, split = TRUE)                       # console AND log file
# If the run stops with an error, type sink() in the console to end the logging.

step <- function(title) {
  cat("\n\n############################################################\n")
  cat(sprintf("# %s   [%s]\n", title, format(Sys.time(), "%H:%M:%S")))
  cat("############################################################\n")
}

# Each script runs in its own environment, so the preprocessing script's
# rm(list = ls()) cannot clear anything here. panel_data is handed on explicitly.
run_script <- function(file, panel = NULL) {
  env <- new.env(parent = globalenv())
  if (!is.null(panel)) assign("panel_data", panel, envir = env)
  source(file.path(script_dir, file), local = env, echo = FALSE)
  invisible(env)
}

run_preprocessing <- function(end_membership, pta_selection = "food") {
  options(gfg.iea_end_membership = end_membership, gfg.pta_selection = pta_selection)
  env <- run_script("GFG_preprocessingdatabase_main.R")
  setwd(project_dir)                              # the script sets it too; keep it fixed
  env$panel_data
}

run_divergence <- function(panel, iea_layer, common_set) {
  options(gfg.iea_layer = iea_layer, gfg.common_set = common_set)
  cat(sprintf("\n>>> Divergence: iea_layer = %s, common_set = %s, IEA memberships %s, %s\n",
              iea_layer, common_set,
              if (getOption("gfg.iea_end_membership")) "end" else "never end (_noend)",
              if (getOption("gfg.pta_selection", "food") == "all") "ALL PTAs (_allpta)" else "food PTAs"))
  run_script("GFG_divergence_main.R", panel)
}

t_start <- Sys.time()

# ============================================
# 1. PREPROCESSING (main rule)
# ============================================
if (run_main) {
step("1. Preprocessing (IEA memberships end at withdrawal or termination)")
panel_main <- run_preprocessing(end_membership = TRUE)
saveRDS(panel_main, file.path(data_out, "panel_data_main.rds"))
cat(sprintf("Saved panel_data_main.rds (%d rows)\n", nrow(panel_main)))

# ============================================
# 2. MODULARITY NULL MODEL
# ============================================
step("2. Modularity null model")
run_script("GFG_modularity_null.R", panel_main)

# ============================================
# 3. DIVERGENCE, THREE SPECIFICATIONS
# ============================================
for (spec in divergence_specs) {
  step(sprintf("3. Divergence (%s, %s)", spec$iea_layer, spec$common_set))
  run_divergence(panel_main, spec$iea_layer, spec$common_set)
}

# ============================================
# 4. FIGURES
# ============================================
step("4. Figures")
run_script("GFG_figures.R", panel_main)
run_script("GFG_figure_concept.R")
}  # end if (run_main)

# ============================================
# 5. ROBUSTNESS CHECKS (main specification: nonuniversal, pair)
# ============================================
if (run_robustness) {
  # 5a. IEA memberships never end
  step("5a. Robustness: preprocessing with IEA memberships that never end")
  panel_rob <- run_preprocessing(end_membership = FALSE)
  saveRDS(panel_rob, file.path(data_out, "panel_data_noend.rds"))
  step("5a. Robustness: divergence (nonuniversal, pair, _noend)")
  run_divergence(panel_rob, "nonuniversal", "pair")

  # 5b. All PTAs instead of food PTAs
  step("5b. Robustness: preprocessing with ALL PTAs")
  panel_rob <- run_preprocessing(end_membership = TRUE, pta_selection = "all")
  saveRDS(panel_rob, file.path(data_out, "panel_data_allpta.rds"))
  step("5b. Robustness: divergence (nonuniversal, pair, _allpta)")
  run_divergence(panel_rob, "nonuniversal", "pair")
  rm(panel_rob)
}
options(gfg.iea_end_membership = TRUE, gfg.pta_selection = "food",   # back to the main settings
        gfg.iea_layer = "nonuniversal", gfg.common_set = "pair")

# ============================================
# 6. NUMBERS FOR THE TEXT
# ============================================
step("6a. Numbers: modularity")
run_script("GFG_modularity_numbers.R")
step("6b. Numbers: divergence (incl. robustness)")
run_script("GFG_divergence_numbers.R")

# ============================================
# CHECK THAT EVERY EXPECTED OUTPUT IS NEW
# ============================================
step("Check of outputs")
expected <- c(
  if (run_main) c(
    file.path(data_out, "modularity_null_by_year.csv"),
    file.path(data_out, paste0("divergence_year_summary_",
                               c("nonuniversal_3net_pair", "nonuniversal_3net_all", "full_3net_all"),
                               ".csv")),
    file.path(data_out, "Fig2_network_size_numbers.csv"),
    file.path(fig_out, c("Fig1_concept_TCR.pdf", "Fig2_network_size.pdf", "Fig3_excess_modularity.pdf",
                         "Fig4_divergence_main.pdf", "FigS1_modularity_null.pdf",
                         "FigS2_divergence_robustness.pdf"))),
  if (run_robustness) file.path(data_out, paste0("divergence_year_summary_nonuniversal_3net_pair_",
                                                 c("noend", "allpta"), ".csv")),
  file.path(data_out, "divergence_numbers_overview.csv")
)
check <- data.frame(file = expected,
                    exists = file.exists(expected),
                    modified = format(file.info(expected)$mtime, "%Y-%m-%d %H:%M"))
check$new_this_run <- check$exists & file.info(expected)$mtime >= t_start
print(check, row.names = FALSE)

if (all(check$new_this_run)) {
  cat("\n✓ All outputs were written by this run.\n")
} else {
  cat("\n⚠️ Some outputs are missing or older than this run -- see the table above.\n")
}
cat(sprintf("\nTotal time: %.1f minutes. Log: %s\n",
            as.numeric(difftime(Sys.time(), t_start, units = "mins")), log_file))

sink()
close(log_con)
