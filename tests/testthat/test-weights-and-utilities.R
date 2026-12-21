test_that("computeWeights() achieves target population margins for 1 and 2 stratification variables", {
  # Two stratification variables on ppvt
  margins2 <- data.frame(
    variables = c("sex", "sex", "migration", "migration"),
    levels    = c(1, 2, 0, 1),
    share     = c(0.52, 0.48, 0.70, 0.30)
  )
  w2 <- suppressMessages(computeWeights(ppvt, margins2, standardized = TRUE))
  expect_length(w2, nrow(ppvt))
  expect_equal(min(w2), 1, tolerance = 1e-10)
  expect_equal(sum(w2[ppvt$sex == 1]) / sum(w2), 0.52, tolerance = 1e-4)
  expect_equal(sum(w2[ppvt$migration == 1]) / sum(w2), 0.30, tolerance = 1e-4)

  # Single stratification variable
  margins1 <- data.frame(variables = c("sex", "sex"), levels = c(1, 2), share = c(0.5, 0.5))
  w1 <- suppressMessages(computeWeights(ppvt, margins1, standardized = FALSE))
  expect_equal(sum(w1[ppvt$sex == 1]) / sum(w1), 0.50, tolerance = 1e-4)

  # Mismatched levels or missing variable errors cleanly
  bad_margins <- data.frame(variables = c("sex", "sex"), levels = c(1, 99), share = c(0.5, 0.5))
  expect_error(computeWeights(ppvt, bad_margins), "do not match")

  missing_var <- data.frame(variables = c("nope", "nope"), levels = c(0, 1), share = c(0.5, 0.5))
  expect_error(computeWeights(ppvt, missing_var), "missing variable")
})

test_that("weighted.rank() reproduces base rank() under equal weights and validates inputs", {
  x <- c(10, 5, 10, 2, 8, 5)
  expect_equal(weighted.rank(x, rep(1, length(x))), rank(x))
  expect_equal(weighted.rank(x, rep(4.5, length(x))), rank(x))

  expect_error(weighted.rank(x, c(1, 2)), "same length")
  expect_error(weighted.rank(c(1, NA), c(1, 1)), "NAs")
  expect_error(weighted.rank(c(1, 2), c(1, 0)), "positive non-zero")
})

test_that("Bug 2.8: weighted.quantile.* estimators work and inflation falls back safely on overflow", {
  x <- c(1, 2, 3, 4, 5, 6, 7, 8)
  w <- c(1, 1, 2, 2, 3, 3, 1, 1)
  probs <- c(0.25, 0.5, 0.75)

  q_hd  <- weighted.quantile(x, probs, weights = w, type = "Harrell-Davis")
  q_hd <- weighted.quantile(x, probs, weights = w, type = "Harrell-Davis")
  expect_warning(
    q_t7 <- weighted.quantile(x, probs, weights = w, type = "Type7"),
    "deprecated"
  )
  expect_warning(
    q_inf <- weighted.quantile(x, probs, weights = w, type = "inflation"),
    "deprecated"
  )

  expect_true(all(diff(q_hd) >= 0))
  expect_true(all(diff(q_t7) >= 0))
  expect_true(all(diff(q_inf) >= 0))
  expect_equal(unname(q_hd), unname(q_inf), tolerance = 0.5)

  # Extreme weight ratio previously overflowed 32-bit integer to NA and crashed
  expect_message(
    expect_warning(
      q_big <- weighted.quantile.inflation(c(1, 2, 3, 4), probs = 0.5,
                                           weights = c(1, 1, 1, 1e10)),
      "deprecated"
    ),
    "Inflation too intense"
  )
  expect_equal(
    q_big,
    weighted.quantile.harrell.davis(c(1, 2, 3, 4), probs = 0.5,
                                    weights = c(1, 1, 1, 1e10))
  )

  expect_error(
    suppressWarnings(weighted.quantile.inflation(c(1, 2), 0.5, weights = c(1, 0))),
    "positive"
  )
  expect_error(
    suppressWarnings(weighted.quantile.inflation(c(1, 2), 0.5, weights = c(1, 2, 3))),
    "same length"
  )
})

test_that("getGroups(), betaCoefficients(), standardize(), and simulateRasch() behave as expected", {
  set.seed(1L)
  x <- stats::rnorm(500, mean = 10, sd = 2)

  g_eq <- getGroups(x, n = 5, equidistant = TRUE)
  g_q  <- getGroups(x, n = 5, equidistant = FALSE)
  expect_length(g_eq, 500L)
  expect_equal(length(unique(g_eq)), 5L)
  expect_equal(length(unique(g_q)), 5L)
  expect_error(getGroups(x, n = 1), ">= 2")

  s <- standardize(x)
  expect_equal(mean(s), 0, tolerance = 1e-12)
  expect_equal(stats::sd(s), 1, tolerance = 1e-12)

  d_bb <- make_bb_data(n = 200L, max_items = 25L)
  bc <- betaCoefficients(d_bb$raw, n = 25L)
  expect_length(bc, 5L)
  expect_true(all(bc[1:2] > 0))

  sim <- simulateRasch(n = 30, minAge = 1, maxAge = 3, items.n = 15, Theta = "even")
  expect_true(all(c("data", "sim", "theta") %in% names(sim)))
  expect_equal(nrow(sim$data), 90L)
  expect_length(sim$theta, 15L)
})
