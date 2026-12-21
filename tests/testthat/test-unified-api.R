test_that("cnorm() formula interface dispatches across all families and aliases", {
  d_norm <- make_normal_data(n = 240L)
  d_bb   <- make_bb_data(n = 240L, max_items = 25L)
  d_cmp  <- make_cmp_data(n = 240L, max_score = 60L)

  m_poly <- cnorm(raw ~ group, data = elfe, plot = FALSE)
  expect_s3_class(m_poly, c("cnorm", "cnormFit"))
  expect_equal(m_poly$family, "poly")
  expect_equal(m_poly$var_names, list(response = "raw", predictor = "group"))

  m_taylor <- cnorm(raw ~ group, data = elfe, family = "taylor", plot = FALSE)
  expect_s3_class(m_taylor, "cnorm")
  expect_equal(coef(m_poly), coef(m_taylor))

  m_bb <- cnorm(raw ~ age, data = d_bb, family = "bb", max_score = 25,
                alpha_degree = 2, beta_degree = 2, plot = FALSE)
  expect_s3_class(m_bb, c("cnormBetaBinomial2", "cnormFit"))
  expect_equal(m_bb$family, "betabinomial")
  expect_equal(attr(m_bb$result, "max"), 25L)

  m_norm <- cnorm(raw ~ age, data = d_norm, family = "gaussian",
                  mu_degree = 2, sigma_degree = 1, plot = FALSE)
  expect_s3_class(m_norm, c("cnormNormal", "cnormFit"))
  expect_equal(m_norm$family, "normal")

  m_sh <- cnorm(raw ~ age, data = d_norm, family = "shash",
                mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                delta_degree = NULL, plot = FALSE)
  expect_s3_class(m_sh, c("cnormShash", "cnormFit"))
  expect_equal(m_sh$family, "shash")

  m_cmp <- cnorm(count ~ age, data = d_cmp, family = "cmp",
                 n = 60, mu_degree = 2, nu_degree = 0, plot = FALSE)
  expect_s3_class(m_cmp, c("cnormCMP", "cnormFit"))
  expect_equal(m_cmp$max_score, 60L)

  m_pois <- cnorm(count ~ age, data = d_cmp, family = "poisson",
                  max_score = 60, mu_degree = 2, plot = FALSE)
  expect_s3_class(m_pois, c("cnormCMP", "cnormFit"))
  expect_null(m_pois$nu_degree)
  expect_equal(m_pois$nu, 1)
})

test_that("cnorm() accepts positional data.frame after formula and conventional raw ~ 1", {
  m_pos <- cnorm(raw ~ group, elfe, plot = FALSE)
  m_nam <- cnorm(raw ~ group, data = elfe, plot = FALSE)
  expect_equal(coef(m_pos), coef(m_nam))

  m_conv <- cnorm(raw ~ 1, data = elfe, plot = FALSE)
  expect_s3_class(m_conv, "cnorm")
  expect_false(isTRUE(m_conv$model$useAge))

  expect_error(
    cnorm(raw ~ 1, data = elfe, family = "normal", plot = FALSE),
    "requires an explanatory variable"
  )
})

test_that("cnorm() validates formulas, family names, and family-specific arguments strictly", {
  expect_error(cnorm(log(raw) ~ group, data = elfe, plot = FALSE), "simple variable name")
  expect_error(cnorm(raw ~ group + personID, data = elfe, plot = FALSE), "single variable name")
  expect_error(cnorm(raw ~ ., data = elfe, plot = FALSE), "single variable name")
  expect_error(cnorm(~ group, data = elfe, plot = FALSE), "response ~ predictor")

  expect_error(cnorm(raw ~ group, data = elfe, family = "invalid", plot = FALSE), "Unknown family")
  expect_error(cnorm(raw ~ group, data = elfe, family = "poly", bogus = 1, plot = FALSE), "Unused argument")
  expect_error(cnorm(raw ~ group, data = elfe, family = "normal", k = 4, plot = FALSE), "only available for family = 'poly'")
  expect_error(cnorm(raw ~ group, data = elfe, family = "normal", bogus = 1, plot = FALSE), "Unused argument")
  expect_error(cnorm(raw ~ group, data = elfe, family = "poisson", nu_degree = 1, plot = FALSE), "nu_degree")
  expect_error(cnorm(raw ~ group, data = elfe, family = "poisson", nu = 2, plot = FALSE), "fixed to 1")
  expect_error(cnorm(raw ~ group, data = elfe, group = elfe$group, plot = FALSE), "do not supply")
})

test_that("cnorm() accepts weights as unquoted column, quoted column, or external vector", {
  d <- make_normal_data(n = 200L)
  d$my_w <- stats::runif(nrow(d), 0.5, 2.0)

  m_unq <- cnorm(raw ~ age, data = d, family = "normal", weights = my_w,
                 mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_chr <- cnorm(raw ~ age, data = d, family = "normal", weights = "my_w",
                 mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_vec <- cnorm(raw ~ age, data = d, family = "normal", weights = d$my_w,
                 mu_degree = 2, sigma_degree = 1, plot = FALSE)

  expect_equal(coef(m_unq), coef(m_chr), tolerance = 1e-6)
  expect_equal(coef(m_unq), coef(m_vec), tolerance = 1e-6)
})

test_that("legacy vector calls and taylorSwift alias remain backwards compatible", {
  m_form <- cnorm(raw ~ group, data = elfe, plot = FALSE)
  m_vec  <- cnorm(raw = elfe$raw, group = elfe$group, plot = FALSE)
  m_pos  <- cnorm(elfe$raw, elfe$group, plot = FALSE)
  m_ts   <- taylorSwift(raw ~ group, data = elfe, plot = FALSE)

  expect_equal(coef(m_form), coef(m_vec))
  expect_equal(coef(m_form), coef(m_pos))
  expect_equal(coef(m_form), coef(m_ts))
})

test_that("Bug 1.6: autoselect() rejects ambiguous unnamed positional numeric vectors", {
  expect_error(
    autoselect(elfe$raw, elfe$group, family = "poly", plot = FALSE),
    "Unnamed positional numeric vectors"
  )
  expect_error(
    autoselect(elfe$group, elfe$raw, family = "normal", plot = FALSE),
    "Unnamed positional numeric vectors"
  )

  # Formula and named vector interfaces work cleanly
  d_norm <- make_normal_data(n = 240L)
  m1 <- autoselect(raw ~ age, data = d_norm, family = "normal",
                   min_mu = 1, max_mu = 2, min_sigma = 0, max_sigma = 1,
                   parallel = FALSE, verbose = FALSE, plot = FALSE)
  m2 <- autoselect(age = d_norm$age, score = d_norm$raw, family = "normal",
                   min_mu = 1, max_mu = 2, min_sigma = 0, max_sigma = 1,
                   parallel = FALSE, verbose = FALSE, plot = FALSE)
  expect_s3_class(m1, "cnormNormal")
  expect_equal(coef(m1), coef(m2), tolerance = 1e-5)

  # Conflicting max_score and n raises an error
  expect_error(
    autoselect(raw ~ group, data = elfe, family = "betabinomial",
               max_score = 28, n = 30, plot = FALSE),
    "different values"
  )

  # Poisson autoselect disallows nu grid args
  d_cmp <- make_cmp_data(n = 200L, max_score = 60L)
  expect_error(
    autoselect(count ~ age, data = d_cmp, family = "poisson",
               min_nu = 0, max_nu = 1, plot = FALSE),
    "fixed at nu = 1"
  )
})
