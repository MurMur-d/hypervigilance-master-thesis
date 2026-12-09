# App Guide

Run the app from the repository root with:

```r
shiny::runApp("app")
```

The sidebar sets the model (Basic, Health, or Health with a terminal reward),
the costs and damage (K, C, D, d), the environment (stressor arrival LA and
leaving LL), the time horizon T and the number of simulated agents. Settings
that break the model constraint K + d <= C + D are flagged in the sidebar
instead of crashing the app.

Main app areas:

- **Explore:** policy, simulation and hypervigilance for one environment; updates live.
- **Environment map:** hypervigilance across the LA x LL grid for chosen K values; click a cell to explore it.
- **Parameter sweep:** the effect of one parameter on an outcome, per model variant.
- **Compare models:** all five thesis model variants side by side.
- **About:** model summary and definitions.

See `app/README.md` for details on how the app calls the models and on hosting.

For reproducible scripted outputs (the thesis figures), use
`scripts/reproduce/00_reproduce_everything.R` rather than the app.
