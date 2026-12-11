# The sparse Cholesky path (sparse = TRUE, the default) must reproduce the dense one.
sim_sp <- function(seed = 2, n_players = 40, n_teams = 28) {
  set.seed(seed)
  d <- do.call(rbind, lapply(seq_len(n_teams), function(g)
    data.frame(player = sample(n_players, 3), team = g)))
  d$site  <- (d$team - 1) %% 4 + 1
  d$x     <- rnorm(nrow(d))
  d$score <- 0.4 * d$x + rnorm(nrow(d))
  d
}
fit_sp <- function(sparse, ...) suppressWarnings(cpsrm(
  data = sim_sp(), dv = "score", actor_id = "player", group_id = "team",
  location_id = "site", fixed_effects = "x", weight_partners = FALSE,
  se_method = "hessian", stage1_maxit = 300, stage2_maxit = 300,
  sparse = sparse, ...))

test_that("sparse and dense likelihoods agree (rho fixed at zero)", {
  skip_on_cran()
  a <- fit_sp(TRUE,  zero_rho = TRUE)
  b <- fit_sp(FALSE, zero_rho = TRUE)
  expect_equal(a$fit[["reml_loglik"]], b$fit[["reml_loglik"]], tolerance = 1e-8)
  expect_equal(a$estimates$estimate, b$estimates$estimate, tolerance = 1e-6)
  expect_equal(a$estimates$se, b$estimates$se, tolerance = 1e-5)
  expect_equal(a$fixed.effects$estimate, b$fixed.effects$estimate, tolerance = 1e-6)
  expect_equal(a$fixed.effects$se, b$fixed.effects$se, tolerance = 1e-6)
})

test_that("sparse and dense likelihoods agree (free actor-partner correlation)", {
  skip_on_cran()
  a <- fit_sp(TRUE,  zero_rho = FALSE)
  b <- fit_sp(FALSE, zero_rho = FALSE)
  expect_equal(a$fit[["reml_loglik"]], b$fit[["reml_loglik"]], tolerance = 1e-8)
  expect_equal(a$estimates$estimate, b$estimates$estimate, tolerance = 1e-6)
})

test_that("sparse = TRUE is ignored (without a warning) for method = 'loop'", {
  skip_on_cran()
  expect_no_warning(utils::capture.output(suppressMessages(cpsrm(
    data = sim_sp(n_teams = 8, n_players = 15), dv = "score", actor_id = "player",
    group_id = "team", zero_rho = TRUE, se_method = "none", method = "loop",
    stage1_maxit = 30, stage2_maxit = 30, weight_partners = FALSE))))
})
