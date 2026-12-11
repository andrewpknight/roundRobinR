# Tests for cpsrm(): the single entry point (built dummies, prebuilt dummies,
# missing outcomes, name collisions, re-indexed groups). Fits are tiny and
# deterministic; they are skipped on CRAN to keep check time short.

sim_cp <- function(seed = 1, n_players = 45, n_teams = 30) {
  set.seed(seed)
  d <- do.call(rbind, lapply(seq_len(n_teams), function(g)
    data.frame(player = sample(n_players, 3), team = g)))
  d$site  <- (d$team - 1) %% 5 + 1
  d$x     <- rnorm(nrow(d))
  d$score <- 0.5 * d$x + rnorm(nrow(d))
  d
}
fast <- list(zero_rho = TRUE, se_method = "none", stage1_maxit = 150, stage2_maxit = 150,
             weight_partners = FALSE)
fit_it <- function(...) suppressWarnings(do.call(cpsrm, c(list(...), fast)))
est <- function(f) f$estimates$estimate
ll  <- function(f) unname(f$fit["reml_loglik"])

test_that("cpsrm() builds dummies and matches cpsrm_run() with prebuilt dummies", {
  skip_on_cran()
  d  <- sim_cp()
  f1 <- fit_it(data = d, dv = "score", actor_id = "player", group_id = "team",
               location_id = "site", fixed_effects = "x")
  dm <- create_cp_dummies(d, "player", "team", weight_partners = FALSE)
  aug <- cbind(d, dm$actor_mat, dm$partner_mat)
  f2 <- suppressWarnings(cpsrm_run(
    dv = "score", actor_id = "player", group_id = "team", data = aug,
    actor_dummies = dm$actor_names, partner_dummies = dm$partner_names,
    location_id = "site", fixed_effects = "x",
    zero_rho = TRUE, weight_partners = FALSE, se_method = "none",
    stage1_maxit = 150, stage2_maxit = 150))
  expect_equal(est(f1), est(f2), tolerance = 1e-8)
  expect_equal(ll(f1), ll(f2), tolerance = 1e-8)
})

test_that("cpsrm() accepts prebuilt dummies and gives the same answer", {
  skip_on_cran()
  d  <- sim_cp()
  dm <- create_cp_dummies(d, "player", "team", weight_partners = FALSE)
  aug <- cbind(d, dm$actor_mat, dm$partner_mat)
  f_built <- fit_it(data = d, dv = "score", actor_id = "player", group_id = "team",
                    fixed_effects = "x")
  f_pre   <- fit_it(data = aug, dv = "score", actor_id = "player", group_id = "team",
                    actor_dummies = dm$actor_names, partner_dummies = dm$partner_names,
                    fixed_effects = "x")
  expect_equal(est(f_built), est(f_pre), tolerance = 1e-8)
  expect_null(f_pre$dummies)
})

test_that("cpsrm() requires both or neither of actor_dummies / partner_dummies", {
  d <- sim_cp()
  expect_error(cpsrm(d, "score", "player", "team", actor_dummies = "x"), "both")
})

test_that("data that already has columns named A1 / P1 does not collide", {
  skip_on_cran()
  d <- sim_cp()
  d$A1 <- 1; d$P1 <- 2
  f <- fit_it(data = d, dv = "score", actor_id = "player", group_id = "team")
  d$A1 <- NULL; d$P1 <- NULL
  g <- fit_it(data = d, dv = "score", actor_id = "player", group_id = "team")
  expect_equal(est(f), est(g), tolerance = 1e-8)
})

test_that("rows with a missing outcome are dropped AFTER partner sets are defined", {
  skip_on_cran()
  d <- sim_cp()
  d$score[c(2, 17, 40)] <- NA
  expect_message(
    f <- fit_it(data = d, dv = "score", actor_id = "player", group_id = "team"),
    "dropped")
  expect_equal(f$n_dropped, 3)

  # Reference: dummies from the COMPLETE data, then rows filtered.
  dm   <- create_cp_dummies(d, "player", "team", weight_partners = FALSE)
  aug  <- cbind(d, dm$actor_mat, dm$partner_mat)
  keep <- !is.na(d$score)
  ref  <- suppressWarnings(cpsrm_run(
    dv = "score", actor_id = "player", group_id = "team", data = aug[keep, ],
    actor_dummies = dm$actor_names, partner_dummies = dm$partner_names,
    group_sizes = dm$group_sizes[keep],
    zero_rho = TRUE, weight_partners = FALSE, se_method = "none",
    stage1_maxit = 150, stage2_maxit = 150))
  expect_equal(est(f), est(ref), tolerance = 1e-8)

  # The old behavior (filter first, then build dummies) gives a different model.
  naive <- fit_it(data = d[keep, ], dv = "score", actor_id = "player", group_id = "team")
  expect_false(isTRUE(all.equal(est(f), est(naive), tolerance = 1e-6)))
})

test_that("missing fixed-effect values are dropped too; missing ids are an error", {
  skip_on_cran()
  d <- sim_cp()
  d$x[5] <- NA
  expect_message(
    f <- fit_it(data = d, dv = "score", actor_id = "player", group_id = "team",
                fixed_effects = "x"), "dropped")
  expect_equal(f$n_dropped, 1)
  d2 <- sim_cp(); d2$player[3] <- NA
  expect_error(cpsrm(d2, "score", "player", "team"), "Missing values")
})

test_that("group effect can be indexed differently from the partner sets", {
  skip_on_cran()
  d  <- sim_cp()
  d$alt_group <- (d$team - 1) %/% 2 + 1          # coarser index for the team effect
  dm <- create_cp_dummies(d, "player", "team", weight_partners = FALSE)
  aug <- cbind(d, dm$actor_mat, dm$partner_mat)
  f <- fit_it(data = aug, dv = "score", actor_id = "player", group_id = "alt_group",
              actor_dummies = dm$actor_names, partner_dummies = dm$partner_names)
  expect_s3_class(f, "cpsrm")
})

test_that("informative errors for bad input", {
  d <- sim_cp()
  expect_error(cpsrm(d, "nope", "player", "team"), "not found")
  expect_error(cpsrm(d, "score", "player", "team", fixed_effects = "nope"), "not found")
  expect_error(cpsrm(d, "score", "player", "team", actor_dummies = "a", partner_dummies = "b"),
               "not found")
})
