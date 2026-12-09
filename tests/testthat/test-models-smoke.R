# Smoke tests for the model functions. These only check that the models run on a
# tiny problem and return the expected structure. They do NOT test or constrain
# model results, so they never encode modelling decisions.

with_repo_root({
  source("R/core/setup_project.R")
  source("R/models/basic/basic_model_dp.R")
  source("R/models/basic/basic_model_SIM.R")
  source("R/models/health/health_model_dp.R")
  source("R/models/health/health_model_SIM.R")
})

if (requireNamespace("future", quietly = TRUE)) future::plan(future::sequential)

test_that("basic DP returns a policy table", {
  p <- compute_optimal_policy(
    k_cost = 1, c_cost = 0, d_high = 10, d_low = 0,
    la_prob = 0.2, ll_prob = 0.2, horizon = 5
  )
  expect_s3_class(p, "data.frame")
  expect_true(all(c("time", "label", "optimal_action") %in% names(p)))
  expect_gt(nrow(p), 0)
})

test_that("basic forward simulation runs on the DP policy", {
  p <- compute_optimal_policy(
    k_cost = 1, c_cost = 0, d_high = 10, d_low = 0,
    la_prob = 0.2, ll_prob = 0.2, horizon = 5
  )
  s <- simulate_agents_forward(p, la_prob = 0.2, ll_prob = 0.2,
                               horizon = 5, n_agents = 20, seed = 1)
  expect_type(s, "list")
  expect_true(all(c("agent_data", "agent_stats") %in% names(s)))
})

test_that("health DP returns a policy table", {
  h <- compute_optimal_policy_health(
    k_cost = 1, c_cost = 0, d_high = 10, d_low = 0,
    la_prob = 0.2, ll_prob = 0.2, horizon = 5, h0 = 10
  )
  expect_s3_class(h, "data.frame")
  expect_true(all(c("time", "label", "health", "optimal_action") %in% names(h)))
  expect_gt(nrow(h), 0)
})
