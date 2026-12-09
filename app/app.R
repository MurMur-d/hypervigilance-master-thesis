# ==============================================================================
# Hypervigilance Explorer
#
# Interactive dashboard for exploring the Basic, Health and Terminal Reward
# models from the thesis. Move the sliders and the app re-solves the optimal
# policy (dynamic programming) and re-simulates agents with the thesis code.
#
# Run from the repository root:   shiny::runApp("app")
#
# The dashboard never changes the models: it only calls the functions in
# R/models/ and R/core/ (see app/helpers/explorer_compute.R). Thesis figures are
# reproduced separately by scripts/reproduce/00_reproduce_everything.R.
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(plotly)
  library(dplyr)
})

# Work from the repository root so the project's relative paths resolve.
if (!dir.exists("R/models") && dir.exists("../R/models")) setwd("..")

# ---- Thesis code (unchanged) -------------------------------------------------
source("R/core/setup_project.R")
source("R/models/basic/basic_model_dp.R")
source("R/models/basic/basic_model_SIM.R")
source("R/models/health/health_model_dp.R")
source("R/models/health/health_model_SIM.R")
source("R/core/hv_rate_helpers.R")
source("R/plotting/env_heatmaps/00_data_prep_environment_heatmap_data.R")

# ---- Dashboard helpers ---------------------------------------------------------
source("app/helpers/explorer_compute.R")
source("app/helpers/explorer_plots.R")

# `%||%` is only in base R from 4.4 onwards.
if (!exists("%||%", mode = "function")) `%||%` <- function(x, y) if (is.null(x)) y else x

has_spinner <- requireNamespace("shinycssloaders", quietly = TRUE)
spin <- function(x) if (has_spinner) shinycssloaders::withSpinner(x, type = 7, color = "#2370cd", size = 0.6) else x

# ---- Defaults (thesis values) ------------------------------------------------
DEF <- list(variant = "basic", K = 5, C = 0, D = 10, d = 0, LA = 0.2, LL = 0.3,
            T_steps = 10, N = 1000, h0 = 35, tr_mode = "linear", tr_weight = 1,
            tr_alpha = 3, tr_tau = 21)

# Sliders without tick marks read more cleanly in a narrow sidebar.
hv_slider <- function(...) sliderInput(..., ticks = FALSE)

# selectInput wants display labels as names and codes as values.
metric_choices <- function(keys) setNames(keys, unname(METRIC_NAMES[keys]))

info_tip <- function(label, text) {
  tags$span(label, bslib::tooltip(
    tags$span(class = "hv-info", "ⓘ"), text, placement = "right"))
}

theme <- bs_theme(
  version = 5,
  primary = "#2370cd",
  "body-bg" = "#f7f8fa",
  "body-bg-dark" = "#141518",
  "body-color-dark" = "#e6e6e6",
  "border-radius" = "0.6rem",
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  "font-size-base" = "0.95rem"
)

app_css <- "
:root, [data-bs-theme=light] {
  --hv-blue:#257de0; --hv-orange:#f47230; --hv-aqua:#00b894; --hv-yellow:#f2a600; --hv-grey:#8c8c8c; --hv-tie:#b8b8b8;
  --hv-card-border:#e6e8eb; --hv-header-border:#eef0f2; --hv-muted:#666666;
  --hv-warn-bg:#fff6e0; --hv-warn-border:#f2d28a; --hv-warn-text:#7a4b00;
  --hv-env-bg:#eef4fc; --hv-env-text:#1f3d66;
}
[data-bs-theme=dark] {
  --hv-blue:#338ced; --hv-orange:#e76624; --hv-aqua:#00a888; --hv-yellow:#d28e05; --hv-grey:#6e6e6e; --hv-tie:#7a7a7a;
  --hv-card-border:#2c2f35; --hv-header-border:#2c2f35; --hv-muted:#9c9c9c;
  --hv-warn-bg:#3a2d10; --hv-warn-border:#6b5320; --hv-warn-text:#f2d28a;
  --hv-env-bg:#18263a; --hv-env-text:#b6d5f8;
  --bs-card-bg:#1c1e22; --bs-body-bg:#141518;
}
[data-bs-theme=dark] .card, [data-bs-theme=dark] .bslib-value-box { background:#1c1e22; }
[data-bs-theme=dark] .sidebar, [data-bs-theme=dark] .bslib-sidebar-layout > .sidebar { background:#1a1c20; }
[data-bs-theme=dark] .navbar { background:#1a1c20 !important; border-bottom:1px solid #2c2f35; }
.hv-info { color:var(--hv-muted); cursor:help; margin-left:4px; font-size:0.85em; }
.card { border:1px solid var(--hv-card-border); box-shadow:0 1px 2px rgba(0,0,0,0.03); }
.card-header { display:block !important; background:transparent; font-weight:600; border-bottom:1px solid var(--hv-header-border); }
.card-header .hv-sub { font-weight:400; color:var(--hv-muted); font-size:0.85em; display:block; margin-top:2px; }
.bslib-value-box .value-box-title { font-size:0.85rem; color:var(--hv-muted); }
.bslib-value-box .value-box-value { font-size:1.7rem; font-weight:650; }
.hv-note { color:var(--hv-muted); font-size:0.85rem; }
.hv-warn { background:var(--hv-warn-bg); border:1px solid var(--hv-warn-border); color:var(--hv-warn-text); padding:8px 10px; border-radius:8px; font-size:0.85rem; }
.hv-env { background:var(--hv-env-bg); border-radius:8px; padding:8px 10px; font-size:0.85rem; color:var(--hv-env-text); }
.sidebar .accordion-button { font-weight:600; }
.hv-about { max-width: 860px; }
.hv-howto .accordion-button { font-weight:600; }
.hv-howto ul { margin-bottom:0.3rem; padding-left:1.2rem; }
.hv-howto li { margin-bottom:0.35rem; }
.hv-dot { display:inline-block; width:10px; height:10px; border-radius:2px; margin:0 3px 0 1px; vertical-align:baseline; }
.hv-about h4 { margin-top: 1.2rem; }
.hv-controls { display:flex; flex-wrap:wrap; gap:12px; align-items:flex-end; }
.hv-controls .form-group { margin-bottom:0; }
.hv-legend { display:flex; flex-wrap:wrap; gap:4px 14px; margin-top:6px; font-weight:400; font-size:0.82rem; }
.hv-chip { display:inline-flex; align-items:center; gap:6px; }
.hv-swatch { width:12px; height:12px; border-radius:3px; display:inline-block; }
"

# ---- UI -------------------------------------------------------------------------
sidebar_ui <- sidebar(
  width = 320,
  accordion(
    open = c("Model", "Costs and damage", "Environment"),
    accordion_panel(
      "Model", icon = NULL,
      radioButtons("variant", NULL, choices = EXPLORER_VARIANTS, selected = DEF$variant),
      conditionalPanel(
        "input.variant != 'basic'",
        hv_slider("h0", info_tip("Maximum health H0", "Agents start at this health level. Each cost removes health; at 0 the agent dies."),
                    min = 5, max = 60, value = DEF$h0, step = 1)
      ),
      conditionalPanel(
        "input.variant == 'terminal'",
        selectInput("tr_mode", info_tip("Terminal reward", "How remaining health at the end of the horizon is valued."),
                    choices = c("Linear" = "linear", "Power" = "power", "Threshold" = "threshold"),
                    selected = DEF$tr_mode),
        hv_slider("tr_weight", "Reward weight ω", min = 0, max = 5, value = DEF$tr_weight, step = 0.25),
        conditionalPanel("input.tr_mode == 'power'",
          hv_slider("tr_alpha", "Power α", min = 0.5, max = 5, value = DEF$tr_alpha, step = 0.5)),
        conditionalPanel("input.tr_mode == 'threshold'",
          hv_slider("tr_tau", "Threshold τ (health)", min = 1, max = DEF$h0, value = DEF$tr_tau, step = 1))
      )
    ),
    accordion_panel(
      "Costs and damage",
      hv_slider("K", info_tip("Vigilance cost K", "Cost paid every step the agent is vigilant."),
                  min = 0, max = 20, value = DEF$K, step = 0.5),
      hv_slider("C", info_tip("Relaxed cost C", "Cost paid every step the agent is relaxed (0 in the thesis)."),
                  min = 0, max = 10, value = DEF$C, step = 0.5),
      hv_slider("D", info_tip("Damage when relaxed D", "Extra damage when a stressor hits a relaxed agent."),
                  min = 0, max = 30, value = DEF$D, step = 0.5),
      hv_slider("d", info_tip("Damage when vigilant d", "Extra damage when a stressor hits a vigilant agent (0 in the thesis)."),
                  min = 0, max = 10, value = DEF$d, step = 0.5),
      uiOutput("param_warning")
    ),
    accordion_panel(
      "Environment",
      hv_slider("LA", info_tip("Stressor arrival LA", "Probability that a stressor appears when none was present."),
                  min = 0, max = 0.5, value = DEF$LA, step = 0.01),
      hv_slider("LL", info_tip("Stressor leaving LL", "Probability that a present stressor disappears."),
                  min = 0, max = 0.5, value = DEF$LL, step = 0.01),
      uiOutput("env_summary")
    ),
    accordion_panel(
      "Simulation",
      hv_slider("T_steps", info_tip("Time horizon T", "Number of decision steps."),
                  min = 2, max = 30, value = DEF$T_steps, step = 1),
      hv_slider("N", info_tip("Agents simulated", "More agents give smoother estimates but take longer."),
                  min = 100, max = 5000, value = DEF$N, step = 100)
    )
  ),
  actionButton("reset", "Reset to thesis defaults", class = "btn-outline-primary btn-sm w-100")
)

howto_ui <- accordion(
  class = "hv-howto mb-3", open = TRUE,
  accordion_panel(
    "How to read this",
    tags$ul(
      tags$li(strong("Hypervigilance"), " means the agent was vigilant and then no stressor came. The rate is the share of safe steps where that happened. ",
              "It can still be the best choice: the agent knows the odds, not the future."),
      tags$li(strong("Anticipatory"), " hypervigilance: being vigilant while things are calm, to prepare for a stressor that is likely to arrive. ",
              "It appears mainly when stressors arrive often (high LA) and vigilance is cheap (low K)."),
      tags$li(strong("Reactive"), " hypervigilance: staying vigilant right after a stressor, in case it lingers or comes back. ",
              "In the thesis this is the main source of hypervigilance."),
      tags$li("This captures the ", em("acute"), " form of hypervigilance (vigilance around a threat that then doesn't come), not the chronic form described clinically."),
      tags$li("Move a slider on the left and the charts update within a second or two. In the charts, ",
              tags$span(class = "hv-dot", style = "background:var(--hv-orange)"), "orange means vigilant and ",
              tags$span(class = "hv-dot", style = "background:var(--hv-blue)"), "blue means relaxed. Hover over anything for exact numbers.")
    )
  )
)

explore_ui <- nav_panel(
  "Explore",
  howto_ui,
  layout_columns(
    fill = FALSE, col_widths = c(3, 3, 3, 3),
    value_box(title = "Hypervigilance rate", value = textOutput("vb_hv"),
              p(class = "hv-note", "Vigilant while no stressor arrives")),
    value_box(title = "Reactive share", value = textOutput("vb_reactive"),
              p(class = "hv-note", "Vigilance carried over after a stressor")),
    value_box(title = "Vigilant overall", value = textOutput("vb_vig"),
              p(class = "hv-note", "Share of all steps spent vigilant")),
    value_box(title = textOutput("vb4_title", inline = TRUE), value = textOutput("vb_4"),
              p(class = "hv-note", textOutput("vb4_note", inline = TRUE)))
  ),
  layout_columns(
    col_widths = c(7, 5),
    card(full_screen = TRUE,
         card_header("Optimal policy",
                     tags$span(class = "hv-sub", "The best action for each situation, solved by dynamic programming. Hover for expected costs."),
                     legend_chips(COL_ACTION)),
         spin(plotlyOutput("policy_plot", height = "380px"))),
    card(full_screen = TRUE,
         card_header(textOutput("side_title", inline = TRUE),
                     tags$span(class = "hv-sub", textOutput("side_sub", inline = TRUE))),
         spin(plotlyOutput("side_plot", height = "380px")))
  ),
  layout_columns(
    col_widths = c(6, 6),
    card(full_screen = TRUE,
         card_header("What agents experience",
                     tags$span(class = "hv-sub", "Share of simulated agents in each state per time step.")),
         spin(plotlyOutput("state_plot", height = "330px"))),
    card(full_screen = TRUE,
         card_header("Hypervigilance over time",
                     tags$span(class = "hv-sub", "Anticipatory: vigilant after a safe step. Reactive: still vigilant after a stressor.")),
         spin(plotlyOutput("hv_time_plot", height = "330px")))
  ),
  layout_columns(
    col_widths = c(6, 6),
    card(full_screen = TRUE,
         card_header("Individual agents",
                     tags$span(class = "hv-sub", "The first 25 simulated agents, step by step."),
                     legend_chips(COL_STATE)),
         spin(plotlyOutput("timeline_plot", height = "420px"))),
    card(full_screen = TRUE,
         card_header(textOutput("extra_title", inline = TRUE),
                     tags$span(class = "hv-sub", textOutput("extra_sub", inline = TRUE))),
         spin(plotlyOutput("extra_plot", height = "420px")),
         card_footer(downloadLink("dl_explore", "Download simulation summary (CSV)")))
  )
)

envmap_ui <- nav_panel(
  "Environment map",
  card(
    full_screen = TRUE,
    card_header(
      "Hypervigilance across environments",
      tags$span(class = "hv-sub",
                "Every cell is a full model run (policy + simulation) at that arrival/leaving probability, using the sidebar settings. Click a cell to explore it."),
      div(class = "hv-controls mt-2",
          selectizeInput("env_K", "K values", choices = NULL, multiple = TRUE, width = "220px",
                         options = list(create = TRUE, placeholder = "uses sidebar K")),
          selectInput("env_step", "Resolution", width = "170px",
                      choices = c("0.10 (36 cells)" = 0.1, "0.05 (121 cells)" = 0.05)),
          selectInput("env_N", "Agents per cell", width = "160px",
                      choices = c("250 (quick)" = 250, "500" = 500, "1000 (thesis)" = 1000), selected = 500),
          selectInput("env_metric", "Show", width = "260px",
                      choices = metric_choices(c("hv_rate", "anticipatory_rate", "reactive_rate", "anticipatory_share", "reactive_share"))),
          actionButton("env_run", "Compute map", class = "btn-primary"),
          downloadLink("dl_env", "Download CSV", class = "ms-2"))
    ),
    uiOutput("env_status"),
    spin(plotlyOutput("env_plot", height = "560px"))
  )
)

sweep_ui <- nav_panel(
  "Parameter sweep",
  card(
    full_screen = TRUE,
    card_header(
      "How one parameter changes the outcome",
      tags$span(class = "hv-sub", "Varies one parameter while all others stay at the sidebar values, for each model variant you pick."),
      div(class = "hv-controls mt-2",
          selectInput("sw_param", "Parameter", choices = setNames(names(PARAM_NAMES), PARAM_NAMES), width = "210px"),
          numericInput("sw_from", "From", value = 1, width = "90px"),
          numericInput("sw_to", "To", value = 9, width = "90px"),
          numericInput("sw_by", "Step", value = 1, width = "90px"),
          selectInput("sw_metric", "Show", choices = metric_choices(names(METRIC_NAMES)), width = "260px"),
          actionButton("sw_run", "Run sweep", class = "btn-primary"),
          downloadLink("dl_sweep", "Download CSV", class = "ms-2")),
      checkboxGroupInput("sw_variants", NULL, inline = TRUE,
                         choices = names(explorer_variant_specs(35)),
                         selected = names(explorer_variant_specs(35))[1:3])
    ),
    uiOutput("sw_status"),
    spin(plotlyOutput("sweep_plot", height = "520px"))
  )
)

compare_ui <- nav_panel(
  "Compare models",
  card(
    fill = FALSE,
    card_header(
      "All thesis model variants in the selected environment",
      tags$span(class = "hv-sub", "Basic, Health without reward, and the three terminal-reward variants, at the sidebar costs, environment and H0."),
      div(class = "hv-controls mt-2",
          actionButton("cmp_run", "Compare models", class = "btn-primary"),
          selectInput("cmp_metric", "Second chart", width = "280px",
                      choices = metric_choices(c("vigilance_rate", "mortality", "mean_final_health", "exposure_rate"))),
          downloadLink("dl_cmp", "Download CSV", class = "ms-2"))
    ),
    uiOutput("cmp_status")
  ),
  layout_columns(
    col_widths = c(6, 6),
    card(full_screen = TRUE, card_header("Hypervigilance by mechanism"),
         spin(plotlyOutput("cmp_mech_plot", height = "360px"))),
    card(full_screen = TRUE, card_header(textOutput("cmp_metric_title", inline = TRUE)),
         spin(plotlyOutput("cmp_metric_plot", height = "360px")))
  )
)

about_ui <- nav_panel(
  "About",
  div(class = "hv-about p-3",
      h3("What this explorer shows"),
      p("Hypervigilance is sustained defensive monitoring when no threat is present. The thesis asks whether it can be the ",
        em("optimal"), " response to an uncertain environment. Agents choose each step between being vigilant (cost K) and relaxed (cost C). ",
        "A stressor follows a two-state Markov process: it appears with probability LA and leaves with probability LL. A stressor hitting a relaxed agent costs D, a vigilant agent d."),
      h4("Models"),
      tags$ul(
        tags$li(strong("Basic: "), "isolates the ecological effects: costs, damage and the environment."),
        tags$li(strong("Health: "), "costs deplete an integer health level (max H0); at 0 the agent dies."),
        tags$li(strong("Health + terminal reward: "), "health left at the end is valued (linear, power or threshold).")
      ),
      h4("Definitions"),
      tags$ul(
        tags$li(strong("Hypervigilance rate: "), "share of stressor-free steps in which the agent was vigilant (the thesis definition: vigilance chosen, no stressor follows)."),
        tags$li(strong("Anticipatory: "), "vigilant although the previous step was also safe (preparing for arrival)."),
        tags$li(strong("Reactive: "), "still vigilant after a stressor just left (carry-over). Shares follow the thesis mechanism figures."),
        tags$li(strong("States: "), "C relaxed and safe, K vigilant and safe (hypervigilant), Kd vigilant during a stressor (prepared), CD relaxed during a stressor (exposed).")
      ),
      h4("How it works"),
      p("Every view calls the thesis code without changes: the dynamic-programming solvers and forward simulators in ",
        code("R/models/"), ", and the canonical hypervigilance rate from ", code("R/core/hv_rate_helpers.R"), ". ",
        "Results are cached on disk in ", code("cache/"), ", so revisiting a setting is instant. ",
        "The exact thesis figures are produced separately by ", code("scripts/reproduce/00_reproduce_everything.R"), "."),
      p(class = "hv-note", "Constraint used by the models: K + d ≤ C + D. Probabilities LA and LL range from 0 to 0.5.")
  )
)

ui <- page_navbar(
  title = tags$span(tags$b("Hypervigilance"), " Explorer"),
  theme = theme,
  fillable = FALSE,
  header = tags$head(tags$style(HTML(app_css))),
  sidebar = sidebar_ui,
  explore_ui, envmap_ui, sweep_ui, compare_ui, about_ui,
  nav_spacer(),
  nav_item(input_dark_mode(id = "dark_mode"))
)

# ---- Server ---------------------------------------------------------------------
server <- function(input, output, session) {

  # Every chart reads the light/dark mode when it is built (see hv_pal() in
  # helpers/explorer_plots.R), so charts re-render when the toggle changes.
  renderPlotly <- function(expr, env = parent.frame(), quoted = FALSE) {
    if (!quoted) expr <- substitute(expr)
    wrapped <- bquote({
      options(hv.dark = identical(input$dark_mode, "dark"))
      .(expr)
    })
    plotly::renderPlotly(wrapped, env = env, quoted = TRUE)
  }

  # Keep the threshold slider inside the health range.
  observeEvent(input$h0, {
    updateSliderInput(session, "tr_tau", max = input$h0,
                      value = min(input$tr_tau %||% round(0.6 * input$h0), input$h0))
  })

  observeEvent(input$reset, {
    updateRadioButtons(session, "variant", selected = DEF$variant)
    for (nm in c("K", "C", "D", "d", "LA", "LL", "T_steps", "N", "h0", "tr_weight", "tr_alpha", "tr_tau")) {
      updateSliderInput(session, nm, value = DEF[[if (nm == "N") "N" else nm]])
    }
    updateSelectInput(session, "tr_mode", selected = DEF$tr_mode)
  })

  # ---- Current settings (debounced so dragging a slider doesn't queue runs) ----
  settings_raw <- reactive({
    list(variant = input$variant, K = input$K, C = input$C, D = input$D, d = input$d,
         LA = input$LA, LL = input$LL, T_steps = as.integer(input$T_steps), N = as.integer(input$N),
         h0 = as.integer(input$h0 %||% DEF$h0), tr_mode = input$tr_mode %||% "linear",
         tr_weight = input$tr_weight %||% 1, tr_alpha = input$tr_alpha %||% 3,
         tr_tau = input$tr_tau %||% round(0.6 * DEF$h0))
  })
  settings <- debounce(settings_raw, 600)

  spec <- reactive({
    s <- settings()
    explorer_spec(s$variant, h0 = s$h0, tr_mode = s$tr_mode, tr_weight = s$tr_weight,
                  tr_alpha = s$tr_alpha, tr_tau = s$tr_tau)
  })

  param_problem <- reactive({
    s <- settings_raw()
    explorer_check_params(s$K, s$C, s$D, s$d, s$LA, s$LL, s$T_steps)
  })

  output$param_warning <- renderUI({
    msg <- param_problem()
    if (is.null(msg)) return(NULL)
    div(class = "hv-warn", msg)
  })

  output$env_summary <- renderUI({
    LA <- input$LA; LL <- input$LL
    stat <- if (LA + LL > 0) LA / (LA + LL) else 0.5
    div(class = "hv-env",
        sprintf("Stressor present about %.0f%% of the time. Persistence (autocorrelation) 1 − LA − LL = %.2f.",
                100 * stat, 1 - LA - LL))
  })

  # ---- Explore: one environment ----------------------------------------------
  point <- reactive({
    s <- settings()
    msg <- explorer_check_params(s$K, s$C, s$D, s$d, s$LA, s$LL, s$T_steps)
    validate(need(is.null(msg), msg))
    res <- tryCatch(
      explorer_run_point(spec(), s$K, s$C, s$D, s$d, s$LA, s$LL, s$T_steps, s$N),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      validate(paste("The model could not be run for these settings:", conditionMessage(res)))
    }
    res$settings <- s
    res$is_health <- identical(spec()$model, "health")
    res
  })

  pct <- function(x) if (is.na(x)) "–" else sprintf("%.1f%%", 100 * x)
  output$vb_hv <- renderText(pct(point()$metrics$hv_rate))
  output$vb_reactive <- renderText(pct(point()$metrics$reactive_share))
  output$vb_vig <- renderText(pct(point()$metrics$vigilance_rate))
  output$vb4_title <- renderText(if (isTRUE(point()$is_health)) "Mortality" else "Exposed")
  output$vb_4 <- renderText({
    m <- point()$metrics
    if (isTRUE(point()$is_health)) pct(m$mortality) else pct(m$exposure_rate)
  })
  output$vb4_note <- renderText({
    if (isTRUE(point()$is_health)) sprintf("Mean final health %.1f of %d", point()$metrics$mean_final_health, point()$settings$h0)
    else "Steps relaxed while a stressor hit"
  })

  output$policy_plot <- renderPlotly({
    p <- point()
    if (p$is_health) plot_policy_health(p$policy) else plot_policy_basic(p$policy)
  })

  output$side_title <- renderText(if (isTRUE(point()$is_health)) "Health over time" else "Value of vigilance")
  output$side_sub <- renderText(if (isTRUE(point()$is_health))
    "Mean health of simulated agents with the middle 80% band (dead agents count as 0)."
    else "Expected cost saved by choosing vigilance. Above zero, vigilance is optimal.")
  output$side_plot <- renderPlotly({
    p <- point()
    if (p$is_health) plot_health_time(explorer_health_by_time(p$sim), p$settings$h0)
    else plot_vigilance_advantage(p$policy)
  })

  output$state_plot <- renderPlotly(plot_state_shares(explorer_state_shares(point()$sim)))
  output$hv_time_plot <- renderPlotly(plot_hv_time(explorer_hv_by_time(point()$sim)))
  output$timeline_plot <- renderPlotly(plot_agent_timelines(point()$sim, 25))

  output$extra_title <- renderText(if (isTRUE(point()$is_health)) "Survival" else "Hypervigilance by mechanism")
  output$extra_sub <- renderText(if (isTRUE(point()$is_health)) "Share of agents still alive at each step."
                                 else "Overall rate split into anticipatory and reactive parts.")
  output$extra_plot <- renderPlotly({
    p <- point()
    if (p$is_health) return(plot_survival(explorer_health_by_time(p$sim)))
    df <- cbind(variant = "This setting", p$metrics)
    plot_compare_mechanism(df)
  })

  output$dl_explore <- downloadHandler(
    filename = function() "hypervigilance_explore_summary.csv",
    content = function(file) {
      p <- point()
      utils::write.csv(cbind(as.data.frame(p$settings[c("variant", "K", "C", "D", "d", "LA", "LL", "T_steps", "N", "h0")]),
                             p$metrics), file, row.names = FALSE)
    }
  )

  # ---- Environment map -----------------------------------------------------------
  observe({
    k <- format(input$K)
    updateSelectizeInput(session, "env_K", choices = unique(c(k, "1", "3", "5", "7", "9")),
                         selected = isolate(input$env_K) %||% k)
  }) |> bindEvent(input$K, once = TRUE)

  env_data <- eventReactive(input$env_run, {
    s <- settings()
    Ks <- suppressWarnings(as.numeric(input$env_K))
    Ks <- sort(unique(Ks[is.finite(Ks)]))
    if (length(Ks) == 0) Ks <- s$K
    ok <- vapply(Ks, function(k) is.null(explorer_check_params(k, s$C, s$D, s$d, T_steps = s$T_steps)), logical(1))
    validate(need(any(ok), "None of these K values satisfy K + d ≤ C + D."))
    step <- as.numeric(input$env_step)
    g <- withProgress(message = "Computing environment map", value = 0, {
      explorer_env_grid(spec(), Ks, s$C, s$D, s$d, s$T_steps, as.integer(input$env_N), step,
                        progress = function(i, n, k) setProgress(i / n, detail = sprintf("K = %s (%d of %d)", format(k), i + 1, n)))
    })
    list(grid = g, settings = s, skipped = Ks[!ok], label = spec()$label, N = as.integer(input$env_N))
  })

  output$env_status <- renderUI({
    if (input$env_run == 0) return(div(class = "hv-note px-3 pt-2",
      "Press Compute map. Each K value takes roughly 5 to 30 seconds depending on resolution and agents; results are cached, so repeating a map is instant."))
    e <- env_data()
    s <- e$settings
    txt <- sprintf("%s model, C = %s, D = %s, d = %s, T = %d, %d agents per cell.",
                   e$label, s$C, s$D, s$d, s$T_steps, e$N)
    if (length(e$skipped)) txt <- paste(txt, "Skipped K =", paste(e$skipped, collapse = ", "), "(violates K + d ≤ C + D).")
    div(class = "hv-note px-3 pt-2", txt)
  })

  output$env_plot <- renderPlotly({
    if (input$env_run == 0) return(explorer_empty_plot("Choose K values and press Compute map"))
    e <- env_data()
    plot_env_grid(e$grid, input$env_metric, LA = input$LA, LL = input$LL, source = "envmap")
  })

  env_click <- reactive({
    req(input$env_run > 0, env_data())
    event_data("plotly_click", source = "envmap")
  })
  observeEvent(env_click(), {
    ev <- env_click()
    if (is.null(ev$x) || is.null(ev$y)) return()
    updateSliderInput(session, "LA", value = ev$x)
    updateSliderInput(session, "LL", value = ev$y)
    showNotification(sprintf("Environment set to LA = %.2f, LL = %.2f. Open Explore to see it in detail.", ev$x, ev$y),
                     type = "message", duration = 4)
  })

  output$dl_env <- downloadHandler(
    filename = function() "hypervigilance_environment_map.csv",
    content = function(file) utils::write.csv(env_data()$grid, file, row.names = FALSE)
  )

  # ---- Parameter sweep --------------------------------------------------------
  observeEvent(input$sw_param, {
    rng <- switch(input$sw_param,
                  K = c(1, 9, 1), C = c(0, 4, 0.5), D = c(4, 20, 2), d = c(0, 4, 0.5),
                  LA = c(0, 0.5, 0.05), LL = c(0, 0.5, 0.05), T_steps = c(2, 20, 2), h0 = c(10, 50, 5))
    updateNumericInput(session, "sw_from", value = rng[1])
    updateNumericInput(session, "sw_to", value = rng[2])
    updateNumericInput(session, "sw_by", value = rng[3])
  })

  sweep_data <- eventReactive(input$sw_run, {
    s <- settings()
    validate(need(length(input$sw_variants) > 0, "Pick at least one model variant."))
    from <- input$sw_from; to <- input$sw_to; by <- input$sw_by
    validate(need(is.finite(from) && is.finite(to) && is.finite(by) && by > 0 && to >= from,
                  "Check the From / To / Step values."))
    vals <- seq(from, to, by = by)
    validate(need(length(vals) <= 60, "That is more than 60 values; use a larger step."))
    if (input$sw_param %in% c("LA", "LL")) vals <- vals[vals >= 0 & vals <= 0.5]
    if (input$sw_param %in% c("T_steps")) vals <- unique(pmax(2, round(vals)))
    if (input$sw_param %in% c("h0")) vals <- unique(pmax(2, round(vals)))
    specs <- explorer_variant_specs(s$h0)[input$sw_variants]
    base <- data.frame(K = s$K, C = s$C, D = s$D, d = s$d, LA = s$LA, LL = s$LL, T_steps = s$T_steps, h0 = s$h0)
    jobs <- do.call(rbind, lapply(names(specs), function(v) {
      if (identical(input$sw_param, "h0") && identical(specs[[v]]$model, "basic")) {
        b <- base; b$variant <- v; return(b[rep(1, length(vals)), ] |> transform(h0 = vals))
      }
      b <- base[rep(1, length(vals)), ]; b[[input$sw_param]] <- vals; b$variant <- v; b
    }))
    rownames(jobs) <- NULL
    n_runs <- nrow(jobs)
    res <- withProgress(message = sprintf("Running %d model runs in parallel", n_runs), value = 0.3, {
      explorer_run_jobs(jobs, specs, s$N)
    })
    list(res = res, param = input$sw_param, settings = s)
  })

  output$sw_status <- renderUI({
    if (input$sw_run == 0) return(div(class = "hv-note px-3 pt-2",
      "Pick a parameter and range, then press Run sweep. Each point is one full model run (about 1 to 3 seconds), spread over your CPU cores."))
    r <- sweep_data()$res
    skipped <- sum(nzchar(r$note))
    s <- sweep_data()$settings
    txt <- sprintf("Fixed at: K = %s, C = %s, D = %s, d = %s, LA = %.2f, LL = %.2f, T = %d, H0 = %d, %d agents.",
                   s$K, s$C, s$D, s$d, s$LA, s$LL, s$T_steps, s$h0, s$N)
    if (skipped) txt <- paste(txt, skipped, "points were skipped because they violate K + d ≤ C + D.")
    div(class = "hv-note px-3 pt-2", txt)
  })

  output$sweep_plot <- renderPlotly({
    if (input$sw_run == 0) return(explorer_empty_plot("Choose a parameter and press Run sweep"))
    sd <- sweep_data()
    plot_sweep(sd$res, sd$param, input$sw_metric)
  })

  output$dl_sweep <- downloadHandler(
    filename = function() paste0("hypervigilance_sweep_", sweep_data()$param, ".csv"),
    content = function(file) utils::write.csv(sweep_data()$res, file, row.names = FALSE)
  )

  # ---- Compare models ---------------------------------------------------------
  cmp_data <- eventReactive(input$cmp_run, {
    s <- settings()
    msg <- explorer_check_params(s$K, s$C, s$D, s$d, s$LA, s$LL, s$T_steps)
    validate(need(is.null(msg), msg))
    specs <- explorer_variant_specs(s$h0)
    jobs <- data.frame(variant = names(specs), K = s$K, C = s$C, D = s$D, d = s$d,
                       LA = s$LA, LL = s$LL, T_steps = s$T_steps, h0 = s$h0)
    res <- withProgress(message = "Running all model variants", value = 0.3,
                        explorer_run_jobs(jobs, specs, s$N))
    list(res = res, settings = s)
  })

  output$cmp_status <- renderUI({
    if (input$cmp_run == 0) return(div(class = "hv-note px-3 pb-2", "Press Compare models to run all five variants with the sidebar settings."))
    s <- cmp_data()$settings
    div(class = "hv-note px-3 pb-2",
        sprintf("K = %s, C = %s, D = %s, d = %s, LA = %.2f, LL = %.2f, T = %d, H0 = %d, %d agents.",
                s$K, s$C, s$D, s$d, s$LA, s$LL, s$T_steps, s$h0, s$N))
  })
  output$cmp_mech_plot <- renderPlotly({
    if (input$cmp_run == 0) return(explorer_empty_plot("Press Compare models"))
    plot_compare_mechanism(cmp_data()$res)
  })
  output$cmp_metric_title <- renderText(METRIC_NAMES[[input$cmp_metric]])
  output$cmp_metric_plot <- renderPlotly({
    if (input$cmp_run == 0) return(explorer_empty_plot("Press Compare models"))
    plot_compare_metric(cmp_data()$res, input$cmp_metric)
  })
  output$dl_cmp <- downloadHandler(
    filename = function() "hypervigilance_model_comparison.csv",
    content = function(file) utils::write.csv(cmp_data()$res, file, row.names = FALSE)
  )
}

shinyApp(ui, server)
