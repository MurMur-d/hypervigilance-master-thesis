# ==============================================================================
# File: app/helpers/explorer_compute.R
#
# Computation layer for the Hypervigilance Explorer (the Shiny dashboard).
#
# IMPORTANT: this file contains NO modelling logic. Every number shown in the
# dashboard comes from the thesis code, called unchanged:
#   - mem_compute_policy()        -> compute_optimal_policy() / _health()
#   - mem_simulate_agents()       -> simulate_agents_forward() / _health()
#   - compute_hv_rates_from_agent_data()  (canonical hypervigilance rate)
#   - hypervigilance_grid()       (LA x LL environment sweep used for the thesis)
# The functions below only choose arguments, call those functions, and reshape
# their output into small tables for plotting.
# ==============================================================================

EXPLORER_STATES <- c("K", "Kd", "C", "CD")

# Model variants as defined in the thesis (see default_model_specs() in
# R/core/plot_utils.R). "terminal" uses the reward settings chosen in the sidebar.
EXPLORER_VARIANTS <- c(
  "Basic"                 = "basic",
  "Health"                = "health",
  "Health + terminal reward" = "terminal"
)

# Fixed variant set for the "Compare models" and sweep views (thesis variants).
explorer_variant_specs <- function(h0) {
  tau <- round(0.6 * h0)
  list(
    "Basic"                  = list(model = "basic",  policy_args = list(), sim_args = list()),
    "Health (no reward)"     = list(model = "health",
                                    policy_args = list(h0 = h0, health_step = 1, terminal_reward_weight = 0,
                                                       terminal_reward_mode = "linear")),
    "Linear reward"          = list(model = "health",
                                    policy_args = list(h0 = h0, health_step = 1, terminal_reward_weight = 1,
                                                       terminal_reward_mode = "linear")),
    "Power reward (alpha = 3)" = list(model = "health",
                                    policy_args = list(h0 = h0, health_step = 1, terminal_reward_weight = 1,
                                                       terminal_reward_mode = "power", terminal_power_alpha = 3)),
    "Threshold reward (tau = 0.6 H0)" = list(model = "health",
                                    policy_args = list(h0 = h0, health_step = 1, terminal_reward_weight = 1,
                                                       terminal_reward_mode = "threshold",
                                                       terminal_threshold_tau = tau),
                                    auto_tau = TRUE)
  )
}

# Build the model spec (model family + policy/sim args) from sidebar values.
explorer_spec <- function(variant, h0 = 35, tr_mode = "linear", tr_weight = 1,
                          tr_alpha = 3, tr_tau = round(0.6 * h0),
                          spread = FALSE, shuffle = TRUE) {
  if (identical(variant, "basic")) {
    return(list(model = "basic", policy_args = list(), sim_args = list(), label = "Basic"))
  }
  h0 <- as.integer(h0)
  sim_args <- list(h0 = h0, spread_initial_over_levels = isTRUE(spread), shuffle = isTRUE(shuffle))
  if (identical(variant, "health")) {
    pa <- list(h0 = h0, health_step = 1, terminal_reward_weight = 0, terminal_reward_mode = "linear")
    return(list(model = "health", policy_args = pa, sim_args = sim_args, label = "Health"))
  }
  pa <- list(h0 = h0, health_step = 1, terminal_reward_weight = tr_weight, terminal_reward_mode = tr_mode)
  if (identical(tr_mode, "power"))     pa$terminal_power_alpha   <- tr_alpha
  if (identical(tr_mode, "threshold")) pa$terminal_threshold_tau <- tr_tau
  list(model = "health", policy_args = pa, sim_args = sim_args,
       label = paste0("Terminal reward (", tr_mode, ")"))
}

# Same sim args for the fixed variants (h0 must match the policy grid).
.variant_sim_args <- function(spec, h0) {
  if (identical(spec$model, "basic")) return(list())
  if (!is.null(spec$sim_args)) return(spec$sim_args)
  list(h0 = as.integer(h0), spread_initial_over_levels = FALSE, shuffle = TRUE)
}

# Parameter checks that mirror the guards inside the model code, so the
# dashboard shows a readable message instead of crashing.
explorer_check_params <- function(K, C, D, d, LA = 0, LL = 0, T_steps = 2) {
  msgs <- character()
  if (any(c(K, C, D, d) < 0)) msgs <- c(msgs, "Costs and damages must be zero or positive.")
  if (K + d > C + D) {
    msgs <- c(msgs, sprintf(
      "The models require K + d ≤ C + D (vigilance must pay off when a stressor is certain). Now K + d = %s and C + D = %s.",
      format(K + d), format(C + D)))
  }
  if (LA < 0 || LA > 0.5 || LL < 0 || LL > 0.5) msgs <- c(msgs, "LA and LL must lie between 0 and 0.5.")
  if (T_steps < 2) msgs <- c(msgs, "The time horizon must be at least 2 steps.")
  if (length(msgs) == 0) NULL else paste(msgs, collapse = " ")
}

# ---- One environment: policy + simulation + summary ---------------------------
explorer_run_point <- function(spec, K, C, D, d, LA, LL, T_steps, N_agents) {
  pol <- mem_compute_policy(
    model = spec$model, K = K, C = C, D = D, d = d, LA = LA, LL = LL,
    T_steps = T_steps, states = EXPLORER_STATES, policy_args = spec$policy_args
  )
  sim <- mem_simulate_agents(
    model = spec$model, policy_df = pol, LA = LA, LL = LL,
    T_steps = T_steps, N_agents = N_agents, K = K, C = C, D = D, d = d,
    sim_args = spec$sim_args
  )
  list(policy = pol, sim = sim,
       metrics = explorer_metrics(sim, T_steps, N_agents))
}

# Summary metrics. The hypervigilance rate is the thesis' canonical
# HypervigilanceRate_filtered; the anticipatory/reactive split uses the
# preventative/spillover counts exactly as prepare_mechanism_df() does
# (anticipatory share = prevent / safe HV; reactive share = 1 - that).
explorer_metrics <- function(sim, T_steps, N_agents) {
  ad <- sim$agent_data
  st <- sim$agent_stats
  hv <- compute_hv_rates_from_agent_data(ad, T_steps = T_steps, N_agents = N_agents)
  meta <- hv$hv_meta
  safe_hv <- as.numeric(meta$safe_hv)
  ant_share <- if (safe_hv > 0) as.numeric(meta$prevent) / safe_hv else NA_real_
  total <- hv$HypervigilanceRate_filtered
  data.frame(
    hv_rate            = total,
    anticipatory_share = ant_share,
    reactive_share     = if (is.na(ant_share)) NA_real_ else 1 - ant_share,
    anticipatory_rate  = if (is.na(ant_share)) 0 else total * ant_share,
    reactive_rate      = if (is.na(ant_share)) 0 else total * (1 - ant_share),
    vigilance_rate     = mean(ad$action == "High", na.rm = TRUE),
    stressor_rate      = mean(ad$stressor, na.rm = TRUE),
    exposure_rate      = mean(ad$state == "CD", na.rm = TRUE),
    mortality          = if ("died" %in% names(st)) mean(st$died, na.rm = TRUE) else NA_real_,
    mean_final_health  = if ("final_health" %in% names(st)) mean(st$final_health, na.rm = TRUE) else NA_real_
  )
}

# ---- Time-course summaries of one simulation ---------------------------------
explorer_state_shares <- function(sim) {
  ad <- sim$agent_data
  n_agents <- length(unique(ad$agent))
  ad$state[is.na(ad$state)] <- "DEAD"
  out <- as.data.frame(table(time = ad$time, state = ad$state), stringsAsFactors = FALSE)
  out$time <- as.integer(out$time)
  out$share <- out$Freq / n_agents
  out
}

# Hypervigilance per time step, split by what happened at the previous step.
explorer_hv_by_time <- function(sim) {
  ad <- sim$agent_data
  ad <- ad[order(ad$agent, ad$time), ]
  prev <- c(NA, ad$stressor[-nrow(ad)])
  prev[c(TRUE, ad$agent[-1] != ad$agent[-nrow(ad)])] <- NA
  safe <- !is.na(ad$stressor) & ad$stressor == 0
  hv <- as.logical(ad$hv); hv[is.na(hv)] <- FALSE
  times <- sort(unique(ad$time))
  rows <- lapply(times, function(t) {
    idx <- ad$time == t & safe
    n_safe <- sum(idx)
    if (n_safe == 0) return(NULL)
    data.frame(
      time = t,
      mechanism = c("Anticipatory", "Reactive", "First step"),
      rate = c(sum(hv[idx] & prev[idx] %in% 0), sum(hv[idx] & prev[idx] %in% 1),
               sum(hv[idx] & is.na(prev[idx]))) / n_safe
    )
  })
  do.call(rbind, rows)
}

explorer_health_by_time <- function(sim) {
  ad <- sim$agent_data
  if (!"health" %in% names(ad)) return(NULL)
  h <- ad$health; h[is.na(h)] <- 0
  alive <- if ("alive" %in% names(ad)) ad$alive else h > 0
  times <- sort(unique(ad$time))
  do.call(rbind, lapply(times, function(t) {
    x <- h[ad$time == t]
    data.frame(time = t, mean = mean(x), q10 = unname(stats::quantile(x, 0.1)),
               q90 = unname(stats::quantile(x, 0.9)), alive = mean(alive[ad$time == t], na.rm = TRUE))
  }))
}

# ---- Environment map (LA x LL), via the thesis' hypervigilance_grid() ---------
explorer_env_grid <- function(spec, K_values, C, D, d, T_steps, N_agents, grid_step, progress = NULL) {
  out <- list()
  for (i in seq_along(K_values)) {
    Ki <- K_values[i]
    if (!is.null(progress)) progress(i - 1, length(K_values), Ki)
    if (!is.null(explorer_check_params(Ki, C, D, d, T_steps = T_steps))) next
    g <- hypervigilance_grid(
      K = Ki, C = C, D = D, d = d, T_steps = T_steps, states = EXPLORER_STATES,
      N_agents = N_agents, grid_step = grid_step, model = spec$model,
      policy_args = spec$policy_args, sim_args = spec$sim_args
    )
    out[[length(out) + 1]] <- g
  }
  if (length(out) == 0) return(NULL)
  g <- do.call(rbind, out)
  safe_hv <- g$HypervigilanceSafeHV
  g$hv_rate <- g$HypervigilanceRate_filtered
  g$anticipatory_share <- ifelse(safe_hv > 0, g$HypervigilancePreventCount / safe_hv, NA_real_)
  g$reactive_share <- 1 - g$anticipatory_share
  g$anticipatory_rate <- g$hv_rate * dplyr::coalesce(g$anticipatory_share, 0)
  g$reactive_rate <- g$hv_rate * dplyr::coalesce(g$reactive_share, 0)
  g
}

# ---- Parameter sweep / model comparison ---------------------------------------
# jobs: data.frame with columns variant, K, C, D, d, LA, LL, T_steps, h0
# specs: named list of model specs keyed by variant
explorer_run_jobs <- function(jobs, specs, N_agents) {
  run_one <- function(i) {
    j <- jobs[i, ]
    spec <- specs[[j$variant]]
    if (identical(spec$model, "health")) {
      spec$policy_args$h0 <- as.integer(j$h0)
      if (identical(spec$policy_args$terminal_reward_mode, "threshold") &&
          isTRUE(spec$auto_tau)) spec$policy_args$terminal_threshold_tau <- round(0.6 * j$h0)
      spec$sim_args <- utils::modifyList(.variant_sim_args(spec, j$h0), list(h0 = as.integer(j$h0)))
    }
    bad <- explorer_check_params(j$K, j$C, j$D, j$d, j$LA, j$LL, j$T_steps)
    if (!is.null(bad)) return(cbind(j, explorer_metrics_na(), note = "skipped: K + d > C + D"))
    res <- tryCatch(
      explorer_run_point(spec, j$K, j$C, j$D, j$d, j$LA, j$LL, j$T_steps, N_agents)$metrics,
      error = function(e) NULL
    )
    if (is.null(res)) return(cbind(j, explorer_metrics_na(), note = "model error"))
    cbind(j, res, note = "")
  }
  rows <- future.apply::future_lapply(seq_len(nrow(jobs)), run_one,
                                      future.seed = TRUE, future.packages = "dplyr")
  do.call(rbind, rows)
}

explorer_metrics_na <- function() {
  data.frame(hv_rate = NA_real_, anticipatory_share = NA_real_, reactive_share = NA_real_,
             anticipatory_rate = NA_real_, reactive_rate = NA_real_, vigilance_rate = NA_real_,
             stressor_rate = NA_real_, exposure_rate = NA_real_, mortality = NA_real_,
             mean_final_health = NA_real_)
}
