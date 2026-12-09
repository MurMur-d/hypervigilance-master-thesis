# Hypervigilance Explorer (Shiny app)

An interactive dashboard for exploring the Basic, Health and Terminal Reward
models. Move the sliders and the app re-solves the optimal policy (dynamic
programming) and re-simulates agents using the thesis code, unchanged.

Run it from the repository root:

```r
shiny::runApp("app")
```

Required packages: `shiny`, `bslib`, `plotly`, `dplyr`, `future`, `future.apply`,
`memoise`, `digest`, `here`, `tibble`, `tidyr`, `forcats`, `ggplot2`, `patchwork`.
`shinycssloaders` is optional (loading spinners).

## Views

| Tab | What it shows | When it runs |
|---|---|---|
| **Explore** | Optimal policy, value of vigilance (Basic) or health and survival (Health), state composition over time, hypervigilance over time split into anticipatory and reactive parts, and individual agent timelines, for one environment (LA, LL). | Automatically, shortly after a slider stops moving. |
| **Environment map** | Hypervigilance across the LA x LL grid for one or more K values. Click a cell to send that environment to Explore. | On "Compute map". |
| **Parameter sweep** | How one parameter (K, C, D, d, LA, LL, T or H0) changes a chosen outcome, for each model variant. | On "Run sweep". |
| **Compare models** | All five thesis variants (Basic, Health, linear, power and threshold terminal reward) at the sidebar settings. | On "Compare models". |
| **About** | Short summary of the model and definitions. | |

Every chart has a camera icon to save it as PNG, and each tab has a CSV download
of the numbers behind it.

## How it is built

- `app.R`: layout and reactivity only.
- `helpers/explorer_compute.R`: chooses arguments and calls the thesis functions
  (`mem_compute_policy`, `mem_simulate_agents`, `compute_hv_rates_from_agent_data`,
  `hypervigilance_grid`). It contains no modelling logic.
- `helpers/explorer_plots.R`: interactive plotly charts built from small summary tables.

The hypervigilance rate is the thesis' canonical `HypervigilanceRate_filtered`.
The anticipatory and reactive shares follow the thesis mechanism figures
(`prepare_mechanism_df()`): anticipatory = preventative HV / all safe-step HV,
reactive = 1 - anticipatory.

## Speed

- Policies and simulations are cached on disk in `cache/` (as in the pipelines),
  so returning to a setting is instant. Delete `cache/` to clear it.
- Grid and sweep runs are spread over CPU cores with `future` (set up by
  `R/core/setup_project.R`).
- A coarse environment map (36 cells) takes roughly 5 to 30 seconds per K value
  on a laptop, depending on the model and agents per cell.

The exact thesis figures are not produced here: use
`scripts/reproduce/00_reproduce_everything.R`.

## Hosting later

The app is self-contained in this repository. To publish it (for example on
shinyapps.io or Posit Connect), deploy the whole repository with the app
directory as the entry point, for example
`rsconnect::deployApp(appDir = ".", appPrimaryDoc = "app/app.R")`. On hosts with
few cores, consider lowering the default number of agents.
