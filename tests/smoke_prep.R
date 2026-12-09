#!/usr/bin/env Rscript
# Smoke check: load project setup and source every prep/plot module used by the
# main figure pipeline (defines functions only; no heavy grids are computed).
# Run from the repository root:  Rscript tests/smoke_prep.R

source("R/core/setup_project.R")
if (requireNamespace("future", quietly = TRUE)) future::plan(future::sequential)

pipeline <- readLines("scripts/pipelines/09_run_all_plots.R", warn = FALSE, encoding = "UTF-8")
modules <- unique(gsub('"', "", unlist(regmatches(
  pipeline, gregexpr('"R/plotting/[^"]+/0[0-3]_[^"]+\\.R"', pipeline)
))))

for (m in modules) {
  message("Sourcing ", m)
  source(m)
}

# The env-heatmap helpers must load without running their example calls.
source("scripts/pipelines/09_env_heatmap_plots.R")

needed <- c(
  "build_env_heatmaps_for_models",
  "build_env_grid_heatmap_with_key",
  "build_basic_env_heatmap_with_key",
  "plot_env_heatmaps",
  "prepare_mechanism_df"
)
missing <- needed[!vapply(needed, exists, logical(1))]
if (length(missing)) stop("Pipeline functions not defined: ", paste(missing, collapse = ", "))

message("Smoke prep OK: ", length(modules), " modules sourced.")
