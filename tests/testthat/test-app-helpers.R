# Smoke tests for the dashboard helpers (app/helpers/). They check that the
# dashboard can call the thesis models and build its charts on a tiny problem.
# They do NOT test or constrain model results.

with_repo_root({
  source("R/core/setup_project.R")
  source("R/models/basic/basic_model_dp.R")
  source("R/models/basic/basic_model_SIM.R")
  source("R/models/health/health_model_dp.R")
  source("R/models/health/health_model_SIM.R")
  source("R/core/hv_rate_helpers.R")
  source("app/helpers/explorer_compute.R")
  source("app/helpers/explorer_plots.R")
})

if (requireNamespace("future", quietly = TRUE)) future::plan(future::sequential)

test_that("parameter check catches the K + d <= C + D constraint", {
  expect_null(explorer_check_params(5, 0, 10, 0, 0.2, 0.3, 10))
  expect_match(explorer_check_params(12, 0, 10, 0, 0.2, 0.3, 10), "K \\+ d")
})

test_that("one environment runs for the basic and health models and charts build", {
  skip_if_not_installed("plotly")
  for (variant in c("basic", "health", "terminal")) {
    spec <- explorer_spec(variant, h0 = 10)
    res <- with_repo_root(explorer_run_point(spec, K = 3, C = 0, D = 10, d = 0,
                                             LA = 0.2, LL = 0.3, T_steps = 4, N_agents = 20))
    expect_true(all(c("hv_rate", "reactive_share", "vigilance_rate") %in% names(res$metrics)))
    expect_true(res$metrics$hv_rate >= 0 && res$metrics$hv_rate <= 1)
    p <- if (identical(spec$model, "health")) plot_policy_health(res$policy) else plot_policy_basic(res$policy)
    expect_s3_class(plotly::plotly_build(p), "plotly")
    expect_s3_class(plotly::plotly_build(plot_state_shares(explorer_state_shares(res$sim))), "plotly")
    expect_s3_class(plotly::plotly_build(plot_hv_time(explorer_hv_by_time(res$sim))), "plotly")
    expect_s3_class(plotly::plotly_build(plot_agent_timelines(res$sim, 5)), "plotly")
  }
})

test_that("model comparison skips invalid parameter combinations instead of failing", {
  specs <- explorer_variant_specs(10)[1:2]
  jobs <- data.frame(variant = rep(names(specs), each = 2), K = c(3, 20, 3, 20), C = 0, D = 10, d = 0,
                     LA = 0.2, LL = 0.3, T_steps = 4, h0 = 10)
  res <- with_repo_root(explorer_run_jobs(jobs, specs, N_agents = 20))
  expect_equal(nrow(res), 4)
  expect_true(all(is.na(res$hv_rate[res$K == 20])))
  expect_true(all(!is.na(res$hv_rate[res$K == 3])))
})
