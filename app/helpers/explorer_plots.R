# ==============================================================================
# File: app/helpers/explorer_plots.R
#
# Interactive (plotly) charts for the Hypervigilance Explorer. Charts are built
# natively in plotly from small summary tables, which is much faster and more
# robust than converting the thesis ggplot/patchwork figures. The thesis figures
# themselves are produced by the reproduction pipeline (scripts/reproduce/).
# ==============================================================================

# ---- Colours (validated categorical slots; see app/README.md) ----------------
# Two modes: light and dark. Dark uses the same hues stepped for a dark surface.
# Plots read the current mode from getOption("hv.dark"), which the server sets
# right before building each chart (see with_plot_mode() in app.R).
.HV_PAL <- list(
  light = list(
    blue = "#257de0", orange = "#f47230", aqua = "#00b894", yellow = "#f2a600",
    magenta = "#ee7fac", violet = "#6a4ce2", grey = "#8c8c8c", tie = "#b8b8b8", first = "#c4c4c4",
    text = "#191919", text2 = "#666666", grid = "#ececec", axis = "#bdbdbd",
    surface = "#ffffff", hover_bg = "#ffffff", hover_border = "#d0d0d0", ring = "#191919",
    band = "rgba(37,125,224,0.18)",
    seq = list(c(0, "#f4f8fd"), c(0.15, "#cce3fd"), c(0.35, "#84b9f3"),
               c(0.55, "#338ced"), c(0.75, "#2370cd"), c(1, "#0e3d7e"))
  ),
  dark = list(
    blue = "#338ced", orange = "#e76624", aqua = "#00a888", yellow = "#d28e05",
    magenta = "#e24d8b", violet = "#9887ef", grey = "#6e6e6e", tie = "#7a7a7a", first = "#5c5c5c",
    text = "#efefef", text2 = "#9c9c9c", grid = "#2c2f35", axis = "#4a4e55",
    surface = "#1c1e22", hover_bg = "#26292e", hover_border = "#4a4e55", ring = "#efefef",
    band = "rgba(51,140,237,0.25)",
    seq = list(c(0, "#1f2631"), c(0.15, "#0e3d7e"), c(0.35, "#1b64be"),
               c(0.55, "#338ced"), c(0.75, "#84b9f3"), c(1, "#cce3fd"))
  )
)
hv_pal <- function() .HV_PAL[[if (isTRUE(getOption("hv.dark", FALSE))) "dark" else "light"]]

col_action <- function(P = hv_pal()) c("Vigilant" = P$orange, "Relaxed" = P$blue, "Tie" = P$tie)
col_state  <- function(P = hv_pal()) c("Relaxed, no stressor (C)" = P$blue, "Hypervigilant (K)" = P$orange,
                                       "Prepared (Kd)" = P$aqua, "Exposed (CD)" = P$yellow, "Dead" = P$grey)
col_mech   <- function(P = hv_pal()) c("Anticipatory" = P$violet, "Reactive" = P$aqua, "First step" = P$first)
col_model  <- function(P = hv_pal()) c(P$blue, P$orange, P$aqua, P$yellow, P$magenta)

# Static names (order matters) used for factor levels and the HTML legends.
COL_ACTION <- col_action(.HV_PAL$light)
COL_STATE  <- col_state(.HV_PAL$light)
# CSS variable names for the HTML legend chips (values set in app.R per mode).
CSS_VAR <- c("Vigilant" = "--hv-orange", "Relaxed" = "--hv-blue", "Tie" = "--hv-tie",
             "Relaxed, no stressor (C)" = "--hv-blue", "Hypervigilant (K)" = "--hv-orange",
             "Prepared (Kd)" = "--hv-aqua", "Exposed (CD)" = "--hv-yellow", "Dead" = "--hv-grey")

STATE_LABELS <- c(C = "Relaxed, no stressor (C)", K = "Hypervigilant (K)",
                  Kd = "Prepared (Kd)", CD = "Exposed (CD)", DEAD = "Dead")

LABEL_NAMES <- c(PRIOR = "Start (nothing observed yet)",
                 C  = "Last step: relaxed, no stressor (C)",
                 K  = "Last step: vigilant, no stressor (K)",
                 CD = "Last step: relaxed, stressor (CD)",
                 Kd = "Last step: vigilant, stressor (Kd)")

METRIC_NAMES <- c(
  hv_rate            = "Hypervigilance rate",
  anticipatory_share = "Anticipatory share of hypervigilance",
  reactive_share     = "Reactive share of hypervigilance",
  anticipatory_rate  = "Anticipatory hypervigilance rate",
  reactive_rate      = "Reactive hypervigilance rate",
  vigilance_rate     = "Vigilance rate (all steps)",
  exposure_rate      = "Exposure rate (relaxed during stressor)",
  mortality          = "Mortality (share of agents that died)",
  mean_final_health  = "Mean final health"
)

PARAM_NAMES <- c(K = "Vigilance cost K", C = "Relaxed cost C", D = "Damage when relaxed D",
                 d = "Damage when vigilant d", LA = "Stressor arrival LA",
                 LL = "Stressor leaving LL", T_steps = "Time horizon T", h0 = "Maximum health H0")

.base_layout <- function(p, xlab = NULL, ylab = NULL, ...) {
  P <- hv_pal()
  axis_tpl <- list(gridcolor = P$grid, linecolor = P$axis, zeroline = FALSE,
                   tickfont = list(color = P$text2), title = list(font = list(color = P$text)))
  p |>
    plotly::layout(
      template = list(layout = list(xaxis = axis_tpl, yaxis = axis_tpl,
                                    annotationdefaults = list(font = list(color = P$text)))),
      font = list(family = "system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif", size = 13, color = P$text),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      xaxis = list(title = xlab, gridcolor = P$grid, zeroline = FALSE, linecolor = P$axis),
      yaxis = list(title = ylab, gridcolor = P$grid, zeroline = FALSE, linecolor = P$axis),
      legend = list(orientation = "h", x = 0, y = 1.02, xanchor = "left", yanchor = "bottom",
                    bgcolor = "rgba(0,0,0,0)", traceorder = "normal"),
      hoverlabel = list(bgcolor = P$hover_bg, bordercolor = P$hover_border, font = list(color = P$text)),
      margin = list(l = 60, r = 20, t = 50, b = 50),
      ...
    ) |>
    plotly::config(displaylogo = FALSE,
                   modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "toggleSpikelines"),
                   toImageButtonOptions = list(format = "png", scale = 2))
}

explorer_empty_plot <- function(msg) {
  plotly::plot_ly(type = "scatter", mode = "markers") |>
    plotly::layout(
      xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
      annotations = list(list(text = msg, showarrow = FALSE, font = list(size = 15, color = hv_pal()$text2))),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
    ) |>
    plotly::config(displayModeBar = FALSE)
}

.action_label <- function(a) {
  out <- ifelse(a == "High", "Vigilant", ifelse(a == "Low", "Relaxed", ifelse(a == "Tie", "Tie", NA)))
  out
}
.action_code <- function(a) ifelse(a == "High", 2, ifelse(a == "Tie", 1, ifelse(a == "Low", 0, NA)))
.action_scale <- function() {
  A <- col_action()
  list(c(0, A[["Relaxed"]]), c(0.3333, A[["Relaxed"]]), c(0.3334, A[["Tie"]]), c(0.6666, A[["Tie"]]),
       c(0.6667, A[["Vigilant"]]), c(1, A[["Vigilant"]]))
}

# Legend chips for discrete heatmaps (plotly heatmaps have no discrete legend),
# rendered as HTML next to the chart.
legend_chips <- function(cols) {
  shiny::tags$div(
    class = "hv-legend",
    lapply(names(cols), function(nm) shiny::tags$span(
      class = "hv-chip",
      shiny::tags$span(class = "hv-swatch", style = paste0("background:var(", CSS_VAR[[nm]], ");")), nm))
  )
}

# Axis id of panel i in a subplot with shared axes (columns share x, rows share y).
.axis_ref <- function(axis, i, ncol, multi = TRUE) {
  if (!multi) return(paste0(axis, " domain"))
  k <- if (axis == "x") ((i - 1) %% ncol) + 1 else ((i - 1) %/% ncol) + 1
  paste0(axis, if (k == 1) "" else k, " domain")
}

# ---- Policy: basic model ------------------------------------------------------
plot_policy_basic <- function(pol) {
  pol <- pol[!is.na(pol$optimal_action), ]
  lab_order <- c("Kd", "CD", "K", "C", "PRIOR")
  pol$label_name <- factor(LABEL_NAMES[pol$label], levels = LABEL_NAMES[lab_order])
  pol$code <- .action_code(pol$optimal_action)
  pol$adv <- pol$fc_low - pol$fc_high
  pol$hover <- sprintf(
    "<b>%s</b><br>Decision at time %d: <b>%s</b><br>Expected cost if vigilant: %.2f<br>Expected cost if relaxed: %.2f<br>Advantage of vigilance: %+.2f",
    pol$label_name, as.integer(pol$time), .action_label(pol$optimal_action), pol$fc_high, pol$fc_low, pol$adv)
  plotly::plot_ly(pol, x = ~time, y = ~label_name, z = ~code, type = "heatmap",
                  colorscale = .action_scale(), zmin = 0, zmax = 2, showscale = FALSE,
                  text = ~hover, hoverinfo = "text", xgap = 2, ygap = 2) |>
    .base_layout(xlab = "Decision time (0 = before anything is observed)", ylab = "") |>
    plotly::layout(xaxis = list(dtick = 1, showgrid = FALSE), yaxis = list(showgrid = FALSE),
                   margin = list(l = 250))
}

plot_vigilance_advantage <- function(pol) {
  pol <- pol[!is.na(pol$fc_high) & pol$label %in% c("C", "CD", "PRIOR"), ]
  pol$adv <- pol$fc_low - pol$fc_high
  pol$group <- ifelse(pol$label == "CD", "After a stressor",
                      ifelse(pol$label == "C", "After a safe step", "Start"))
  P <- hv_pal()
  pal <- c("After a safe step" = P$blue, "After a stressor" = P$orange, "Start" = P$text2)
  plotly::plot_ly(pol, x = ~time, y = ~adv, color = ~group, colors = pal,
                  type = "scatter", mode = "lines+markers",
                  line = list(width = 2), marker = list(size = 8),
                  text = ~sprintf("%s, time %d<br>Advantage of vigilance: %+.2f", group, as.integer(time), adv),
                  hoverinfo = "text") |>
    .base_layout(xlab = "Decision time", ylab = "Cost saved by being vigilant") |>
    plotly::layout(xaxis = list(dtick = 1),
                   shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0,
                                      line = list(color = hv_pal()$text2, dash = "dot", width = 1))))
}

# ---- Policy: health model (time x health, one panel per last state) -----------
plot_policy_health <- function(pol) {
  pol <- pol[pol$label %in% c("C", "K", "CD", "Kd") & !is.na(pol$optimal_action), ]
  panels <- c("C", "K", "CD", "Kd")
  titles <- c(C = "After relaxed, no stressor (C)", K = "After vigilant, no stressor (K)",
              CD = "After relaxed, stressor (CD)", Kd = "After vigilant, stressor (Kd)")
  plots <- lapply(seq_along(panels), function(i) {
    lab <- panels[i]
    df <- pol[pol$label == lab, ]
    df$code <- .action_code(df$optimal_action)
    df$hover <- sprintf("<b>%s</b><br>Time %d, health %d: <b>%s</b><br>Cost if vigilant: %.2f<br>Cost if relaxed: %.2f",
                        titles[[lab]], as.integer(df$time), as.integer(df$health),
                        .action_label(df$optimal_action), df$fc_high, df$fc_low)
    plotly::plot_ly(df, x = ~time, y = ~health, z = ~code, type = "heatmap",
                    colorscale = .action_scale(), zmin = 0, zmax = 2, showscale = FALSE,
                    text = ~hover, hoverinfo = "text", xgap = 1, ygap = 0) |>
      plotly::layout(xaxis = list(title = ""), yaxis = list(title = ""))
  })
  p <- plotly::subplot(plots, nrows = 2, shareX = TRUE, shareY = TRUE, margin = c(0.03, 0.03, 0.09, 0.02))
  panel_titles <- lapply(seq_along(panels), function(i) list(
    text = paste0("<b>", titles[[panels[i]]], "</b>"), x = 0.5, y = 1.0, yanchor = "bottom",
    xref = .axis_ref("x", i, 2), yref = .axis_ref("y", i, 2),
    showarrow = FALSE, xanchor = "center", font = list(size = 12)))
  .base_layout(p) |>
    plotly::layout(
      annotations = c(panel_titles, list(
        list(text = "Decision time", x = 0.5, y = -0.14, xref = "paper", yref = "paper", showarrow = FALSE),
        list(text = "Current health", x = -0.08, y = 0.5, xref = "paper", yref = "paper",
             showarrow = FALSE, textangle = -90)
      )),
      margin = list(l = 70, b = 75, t = 30)
    )
}

# ---- Simulation views ----------------------------------------------------------
plot_state_shares <- function(shares) {
  shares$state_name <- factor(STATE_LABELS[shares$state], levels = names(COL_STATE))
  shares <- shares[!is.na(shares$state_name), ]
  shares <- shares[order(shares$state_name, shares$time), ]
  plotly::plot_ly(shares, x = ~time, y = ~share, color = ~state_name, colors = col_state(),
                  type = "bar", marker = list(line = list(color = hv_pal()$surface, width = 1)),
                  text = ~sprintf("Time %d<br>%s: %.1f%%", time, state_name, 100 * share),
                  hoverinfo = "text", textposition = "none") |>
    .base_layout(xlab = "Time step", ylab = "Share of agents") |>
    plotly::layout(barmode = "stack", bargap = 0.15, yaxis = list(tickformat = ".0%", range = c(0, 1)),
                   xaxis = list(dtick = 1))
}

plot_hv_time <- function(hvt) {
  hvt <- hvt[hvt$rate > 0 | hvt$mechanism != "First step", ]
  hvt$mechanism <- factor(hvt$mechanism, levels = names(col_mech()))
  plotly::plot_ly(hvt, x = ~time, y = ~rate, color = ~mechanism, colors = col_mech(), type = "bar",
                  marker = list(line = list(color = hv_pal()$surface, width = 1)),
                  text = ~sprintf("Time %d<br>%s: %.1f%% of safe steps", time, mechanism, 100 * rate),
                  hoverinfo = "text", textposition = "none") |>
    .base_layout(xlab = "Time step", ylab = "Share of safe steps vigilant") |>
    plotly::layout(barmode = "stack", bargap = 0.15, yaxis = list(tickformat = ".0%"), xaxis = list(dtick = 1))
}

plot_health_time <- function(ht, h0) {
  plotly::plot_ly(ht, x = ~time) |>
    plotly::add_ribbons(ymin = ~q10, ymax = ~q90, name = "Middle 80% of agents",
                        fillcolor = hv_pal()$band, line = list(width = 0), hoverinfo = "skip") |>
    plotly::add_lines(y = ~mean, name = "Mean health", line = list(color = hv_pal()$blue, width = 2),
                      text = ~sprintf("Time %d<br>Mean health %.1f<br>10%%-90%%: %.0f-%.0f", time, mean, q10, q90),
                      hoverinfo = "text") |>
    .base_layout(xlab = "Time step", ylab = "Health") |>
    plotly::layout(yaxis = list(range = c(0, h0 * 1.02)), xaxis = list(dtick = 1))
}

plot_survival <- function(ht) {
  plotly::plot_ly(ht, x = ~time, y = ~alive, type = "scatter", mode = "lines+markers",
                  line = list(color = hv_pal()$blue, width = 2, shape = "hv"), marker = list(size = 8, color = hv_pal()$blue),
                  text = ~sprintf("Time %d<br>Alive: %.1f%%", time, 100 * alive), hoverinfo = "text",
                  showlegend = FALSE) |>
    .base_layout(xlab = "Time step", ylab = "Share alive") |>
    plotly::layout(yaxis = list(tickformat = ".0%", range = c(0, 1.02)), xaxis = list(dtick = 1))
}

plot_agent_timelines <- function(sim, n_show = 25) {
  ad <- sim$agent_data
  ids <- utils::head(sort(unique(ad$agent)), n_show)
  ad <- ad[ad$agent %in% ids, ]
  ad$state[is.na(ad$state)] <- "DEAD"
  ad$state_name <- factor(STATE_LABELS[ad$state], levels = names(COL_STATE))
  code_map <- setNames(seq_along(COL_STATE) - 1, names(COL_STATE))
  ad$code <- code_map[as.character(ad$state_name)]
  n <- length(COL_STATE)
  cs <- col_state()
  scale <- list()
  for (i in seq_len(n)) {
    scale[[length(scale) + 1]] <- c((i - 1) / n, cs[[i]])
    scale[[length(scale) + 1]] <- c(i / n - 1e-6, cs[[i]])
  }
  scale[[length(scale)]][1] <- 1
  health_txt <- if ("health" %in% names(ad)) sprintf("<br>Health after step: %s", ad$health) else ""
  ad$hover <- sprintf("Agent %d, time %d<br>Stressor: %s<br>Action: %s<br><b>%s</b>%s",
                      ad$agent, ad$time, ifelse(ad$stressor == 1, "yes", "no"),
                      ifelse(is.na(ad$action), "-", .action_label(ad$action)), ad$state_name, health_txt)
  ad$agent_lab <- factor(paste("Agent", ad$agent), levels = rev(paste("Agent", ids)))
  p <- plotly::plot_ly(ad, x = ~time, y = ~agent_lab, z = ~code, type = "heatmap",
                       colorscale = scale, zmin = -0.5 + 0.5, zmax = n - 1 + 1e-9, showscale = FALSE,
                       text = ~hover, hoverinfo = "text", xgap = 2, ygap = 2)
  .base_layout(p, xlab = "Time step", ylab = "") |>
    plotly::layout(xaxis = list(dtick = 1, showgrid = FALSE), yaxis = list(showgrid = FALSE))
}

# ---- Environment map (LA x LL) -------------------------------------------------
plot_env_grid <- function(g, metric = "hv_rate", LA = NULL, LL = NULL, source = "envmap") {
  Ks <- sort(unique(g$K))
  is_share <- grepl("share", metric)
  zmax <- if (is_share) 1 else max(1e-9, max(g[[metric]], na.rm = TRUE))
  plots <- lapply(seq_along(Ks), function(i) {
    df <- g[g$K == Ks[i], ]
    df$z <- df[[metric]]
    df$hover <- sprintf(
      "K = %s<br>Arrival LA = %.2f, leaving LL = %.2f<br>Hypervigilance rate: %.1f%%<br>Anticipatory share: %s<br>Reactive share: %s",
      format(df$K), df$LA, df$LL, 100 * df$hv_rate,
      ifelse(is.na(df$anticipatory_share), "-", sprintf("%.0f%%", 100 * df$anticipatory_share)),
      ifelse(is.na(df$reactive_share), "-", sprintf("%.0f%%", 100 * df$reactive_share)))
    p <- plotly::plot_ly(df, x = ~LA, y = ~LL, z = ~z, type = "heatmap", source = source,
                         colorscale = hv_pal()$seq, zmin = 0, zmax = zmax,
                         showscale = (i == length(Ks)),
                         colorbar = list(title = list(text = METRIC_NAMES[[metric]], side = "right"),
                                         tickformat = ".0%", len = 0.9, thickness = 12),
                         text = ~hover, hoverinfo = "text", xgap = 1, ygap = 1) |>
      plotly::layout(xaxis = list(title = ""), yaxis = list(title = ""))
    if (!is.null(LA) && !is.null(LL)) {
      p <- plotly::add_trace(p, x = LA, y = LL, type = "scatter", mode = "markers", inherit = FALSE,
                             marker = list(symbol = "circle-open", size = 14, color = hv_pal()$ring,
                                           line = list(width = 2)),
                             name = "Selected environment", showlegend = FALSE,
                             hoverinfo = "text", text = "Environment used in Explore")
    }
    p
  })
  nrow <- ceiling(length(Ks) / 3)
  ncol <- ceiling(length(Ks) / nrow)
  p <- if (length(plots) == 1) plots[[1]] else
    plotly::subplot(plots, nrows = nrow, shareX = TRUE, shareY = TRUE, margin = c(0.02, 0.02, 0.06, 0.04))
  panel_titles <- lapply(seq_along(Ks), function(i) list(
    text = paste0("<b>K = ", format(Ks[i]), "</b>"), x = 0.5, y = 1.0, yanchor = "bottom",
    xref = .axis_ref("x", i, ncol, length(Ks) > 1), yref = .axis_ref("y", i, ncol, length(Ks) > 1),
    showarrow = FALSE, xanchor = "center"))
  .base_layout(p) |>
    plotly::layout(
      annotations = c(panel_titles, list(
        list(text = "Stressor arrival probability (LA)", x = 0.5, y = -0.1, xref = "paper", yref = "paper", showarrow = FALSE),
        list(text = "Stressor leaving probability (LL)", x = -0.07, y = 0.5, xref = "paper", yref = "paper",
             showarrow = FALSE, textangle = -90)
      )),
      margin = list(l = 75, b = 70, t = 40)
    ) |>
    plotly::event_register("plotly_click")
}

# ---- Parameter sweep -----------------------------------------------------------
plot_sweep <- function(res, param, metric) {
  res <- res[!is.na(res[[metric]]), ]
  res$y <- res[[metric]]
  res$x <- res[[param]]
  variants <- unique(res$variant)
  all_variants <- names(explorer_variant_specs(35))
  pal <- setNames(col_model()[match(variants, all_variants)], variants)
  pal[is.na(pal)] <- hv_pal()$text2
  pct <- metric != "mean_final_health"
  fmt <- if (pct) "%.1f%%" else "%.2f"
  mult <- if (pct) 100 else 1
  plotly::plot_ly(res, x = ~x, y = ~y, color = ~variant, colors = pal, type = "scatter", mode = "lines+markers",
                  line = list(width = 2), marker = list(size = 8),
                  text = ~sprintf(paste0("%s<br>%s = %s<br>%s: ", fmt), variant, PARAM_NAMES[[param]], format(x),
                                  METRIC_NAMES[[metric]], mult * y),
                  hoverinfo = "text") |>
    .base_layout(xlab = PARAM_NAMES[[param]], ylab = METRIC_NAMES[[metric]]) |>
    plotly::layout(yaxis = list(tickformat = if (pct) ".0%" else NULL, rangemode = "tozero"))
}

# ---- Compare models at one environment ---------------------------------------
plot_compare_mechanism <- function(res) {
  res <- res[!is.na(res$hv_rate), ]
  res$variant <- factor(res$variant, levels = rev(unique(res$variant)))
  long <- rbind(
    data.frame(variant = res$variant, mechanism = "Anticipatory", rate = res$anticipatory_rate, share = res$anticipatory_share),
    data.frame(variant = res$variant, mechanism = "Reactive", rate = res$reactive_rate, share = res$reactive_share)
  )
  long$mechanism <- factor(long$mechanism, levels = c("Anticipatory", "Reactive"))
  plotly::plot_ly(long, y = ~variant, x = ~rate, color = ~mechanism, colors = col_mech()[1:2], type = "bar",
                  orientation = "h", marker = list(line = list(color = hv_pal()$surface, width = 1)),
                  text = ~sprintf("%s<br>%s: %.1f%% (%s of hypervigilance)", variant, mechanism, 100 * rate,
                                  ifelse(is.na(share), "-", sprintf("%.0f%%", 100 * share))),
                  hoverinfo = "text", textposition = "none") |>
    .base_layout(xlab = "Hypervigilance rate", ylab = "") |>
    plotly::layout(barmode = "stack", xaxis = list(tickformat = ".0%"), margin = list(l = 210))
}

plot_compare_metric <- function(res, metric) {
  res <- res[!is.na(res[[metric]]), ]
  if (nrow(res) == 0) return(explorer_empty_plot("Not defined for these models"))
  res$variant <- factor(res$variant, levels = rev(unique(res$variant)))
  all_variants <- names(explorer_variant_specs(35))
  cols <- col_model()[match(as.character(res$variant), all_variants)]
  pct <- metric != "mean_final_health"
  plotly::plot_ly(res, y = ~variant, x = res[[metric]], type = "bar", orientation = "h",
                  marker = list(color = cols),
                  text = sprintf(if (pct) "%.1f%%" else "%.1f", (if (pct) 100 else 1) * res[[metric]]),
                  textposition = "outside", hoverinfo = "y+text", cliponaxis = FALSE) |>
    .base_layout(xlab = METRIC_NAMES[[metric]], ylab = "") |>
    plotly::layout(xaxis = list(tickformat = if (pct) ".0%" else NULL), margin = list(l = 210, r = 50),
                   showlegend = FALSE)
}
