# ==========================================================================
# Beta-binomial continuous norming (parametric part of cNORM)
# ==========================================================================


# --------------------------------------------------------------------------
# Internal helpers (retained for backwards compatibility with internal tests)
# --------------------------------------------------------------------------

#' Continuity-corrected ("mid-p") quantile function for the beta-binomial distribution
#'
#' Computes smooth quantiles by linearly interpolating the discrete CDF across
#' each integer bin \code{[x - 0.5, x + 0.5]}, inverting the mid-p percentile
#' \code{F(x - 1) + 0.5 * P(Y = x)} while preserving the full beta-binomial
#' variance (unlike \code{n * qbeta()}).
#'
#' @param probs Numeric vector of probabilities in (0, 1).
#' @param a Alpha parameter (> 0).
#' @param b Beta parameter (> 0).
#' @param n Number of trials / maximum score.
#' @return Numeric vector of quantiles in \code{[0, n]}.
#' @keywords internal
#' @noRd
bb_quantile_mid <- function(probs, a, b, n) {
  dist <- bb_distribution(a, b, n)
  if (anyNA(dist$cum)) {
    return(rep(NA_real_, length(probs)))
  }
  n_num <- as.numeric(n)
  vapply(probs, function(p) {
    if (!is.finite(p)) return(NA_real_)
    if (p <= 0) return(0)
    if (p >= 1) return(n_num)
    idx <- which.max(dist$cum >= p)
    x <- dist$x[idx]
    cdf_prev <- if (idx > 1L) dist$cum[idx - 1L] else 0
    pmf <- max(dist$Px[idx], .Machine$double.xmin)
    q <- x - 0.5 + (p - cdf_prev) / pmf
    q <- min(max(q, x - 0.5), x + 0.5)
    min(max(q, 0), n_num)
  }, numeric(1))
}

#' Beta-binomial distribution on the full support 0:n
#'
#' Computes normalized PMF, CDF, and mid-p percentiles in log space.
#'
#' @param a Alpha parameter (> 0).
#' @param b Beta parameter (> 0).
#' @param n Number of trials / maximum score.
#' @return List with \code{x}, \code{Px}, \code{cum}, and \code{perc}.
#' @keywords internal
bb_distribution <- function(a, b, n) {
  x <- 0:n
  if (!is.finite(a) || !is.finite(b) || a <= 0 || b <= 0) {
    na <- rep(NA_real_, n + 1L)
    return(list(x = x, Px = na, cum = na, perc = na))
  }

  log_pmf <- lchoose(n, x) + lbeta(x + a, n - x + b) - lbeta(a, b)
  Px <- exp(log_pmf)
  s <- sum(Px)
  if (!is.finite(s) || s <= 0) {
    na <- rep(NA_real_, n + 1L)
    return(list(x = x, Px = na, cum = na, perc = na))
  }
  Px <- Px / s
  cum <- cumsum(Px)
  cum[n + 1L] <- 1
  perc <- cum - 0.5 * Px

  list(x = x, Px = Px, cum = cum, perc = perc)
}


# --------------------------------------------------------------------------
# Likelihood functions and analytic gradients
# --------------------------------------------------------------------------

#' Negative log-likelihood for beta-binomial mode 1 (mu/sigma normal approx.)
#' @param params Parameter vector (mean coefs followed by log-sd coefs).
#' @param X Design matrix for mean.
#' @param Z Design matrix for log-sd.
#' @param y Standardized response vector.
#' @param weights Optional observation weights.
#' @return Negative log-likelihood scalar.
#' @keywords internal
log_likelihood <- function(params, X, Z, y, weights = NULL) {
  n_beta <- ncol(X)
  mu <- drop(X %*% params[seq_len(n_beta)])
  log_sigma <- pmin(pmax(drop(Z %*% params[(n_beta + 1L):length(params)]), -20), 20)
  sigma <- exp(log_sigma)

  ll_i <- stats::dnorm(y, mean = mu, sd = sigma, log = TRUE)
  ll_i[!is.finite(ll_i)] <- -709

  ll <- if (is.null(weights)) sum(ll_i) else sum(weights * ll_i)
  if (!is.finite(ll)) return(1e10)
  -ll
}

#' Analytic gradient of the negative log-likelihood (mode 1)
#' @inheritParams log_likelihood
#' @return Numeric gradient vector.
#' @keywords internal
gradient_log_likelihood <- function(params, X, Z, y, weights = NULL) {
  n_beta <- ncol(X)
  mu <- drop(X %*% params[seq_len(n_beta)])
  eta_sigma <- drop(Z %*% params[(n_beta + 1L):length(params)])
  sigma_free <- (eta_sigma > -20) & (eta_sigma < 20)
  sigma <- exp(pmin(pmax(eta_sigma, -20), 20))

  r <- (y - mu) / sigma
  d_mu   <- r / sigma
  d_lsig <- r * r - 1

  ok <- is.finite(d_mu) & is.finite(d_lsig)
  d_mu[!ok] <- 0
  d_lsig[!ok] <- 0
  d_lsig <- d_lsig * sigma_free

  w <- if (is.null(weights)) 1 else weights
  grad <- c(-drop(crossprod(X, w * d_mu)),
            -drop(crossprod(Z, w * d_lsig)))
  grad[!is.finite(grad)] <- 0
  grad
}

#' Negative log-likelihood for beta-binomial mode 2 (direct alpha/beta)
#' @param params Parameter vector (log-alpha coefs followed by log-beta coefs).
#' @param X Design matrix for log-alpha.
#' @param Z Design matrix for log-beta.
#' @param y Non-negative integer response vector.
#' @param n Maximum score (number of trials).
#' @param weights Optional observation weights.
#' @param lch Optional precomputed \code{lchoose(n, y)}.
#' @return Negative log-likelihood scalar.
#' @keywords internal
log_likelihood2 <- function(params, X, Z, y, n, weights = NULL, lch = NULL) {
  n_alpha <- ncol(X)
  alpha <- exp(pmin(pmax(drop(X %*% params[seq_len(n_alpha)]), -20), 20))
  beta  <- exp(pmin(pmax(drop(Z %*% params[(n_alpha + 1L):length(params)]), -20), 20))

  if (is.null(lch)) lch <- lchoose(n, y)
  logp <- lch + lbeta(y + alpha, n - y + beta) - lbeta(alpha, beta)
  logp[!is.finite(logp)] <- -709

  ll <- if (is.null(weights)) sum(logp) else sum(weights * logp)
  if (!is.finite(ll)) return(1e10)
  -ll
}

#' Analytic gradient of the negative log-likelihood (mode 2)
#' @inheritParams log_likelihood2
#' @return Numeric gradient vector.
#' @keywords internal
gradient_log_likelihood2 <- function(params, X, Z, y, n,
                                     weights = NULL, lch = NULL) {
  n_alpha <- ncol(X)
  eta_alpha <- drop(X %*% params[seq_len(n_alpha)])
  eta_beta  <- drop(Z %*% params[(n_alpha + 1L):length(params)])
  alpha_free <- (eta_alpha > -20) & (eta_alpha < 20)
  beta_free  <- (eta_beta > -20) & (eta_beta < 20)

  alpha <- exp(pmin(pmax(eta_alpha, -20), 20))
  beta  <- exp(pmin(pmax(eta_beta, -20), 20))

  ab      <- alpha + beta
  dig_ab  <- digamma(ab)
  dig_nab <- digamma(n + ab)

  d_lalpha <- alpha * (digamma(y + alpha) - digamma(alpha) + dig_ab - dig_nab)
  d_lbeta  <- beta  * (digamma(n - y + beta) - digamma(beta) + dig_ab - dig_nab)

  ok <- is.finite(d_lalpha) & is.finite(d_lbeta)
  d_lalpha[!ok] <- 0; d_lbeta[!ok] <- 0
  d_lalpha <- d_lalpha * alpha_free
  d_lbeta  <- d_lbeta  * beta_free

  w <- if (is.null(weights)) 1 else weights
  grad <- c(-drop(crossprod(X, w * d_lalpha)),
            -drop(crossprod(Z, w * d_lbeta)))
  grad[!is.finite(grad)] <- 0
  grad
}


# --------------------------------------------------------------------------
# Model fitting
# --------------------------------------------------------------------------

#' Fit a beta-binomial regression model (mode 1, mu/sigma parameterization)
#'
#' @param age Numeric predictor vector.
#' @param score Numeric response vector.
#' @param n Maximum score / number of trials.
#' @param weights Optional observation weights.
#' @param mu Polynomial degree for mean model (default 3).
#' @param sigma Polynomial degree for log-SD model (default 3).
#' @param control Optional control list for \code{\link[stats]{optim}}.
#' @param scale Norm scale specification (default \code{"T"}).
#' @param plot Logical; display percentile plot (default \code{TRUE}).
#' @param descend Logical; descending raw-score scale (default \code{FALSE}).
#' @return Object of class \code{c("cnormBetaBinomial", "cnormFit")}.
#' @keywords internal
cnorm.betabinomial1 <- function(age,
                                score,
                                n = NULL,
                                weights = NULL,
                                mu = 3,
                                sigma = 3,
                                control = NULL,
                                scale = "T",
                                plot = TRUE,
                                descend = FALSE) {
  sc <- .cnorm_resolve_scale(scale)
  cleaned <- .cnorm_prepare_parametric(
    age = age, score = score, weights = weights,
    integer_only = TRUE, non_negative = TRUE,
    max_degree = max(mu, sigma)
  )
  age     <- cleaned$age
  score   <- cleaned$score
  weights <- cleaned$weights

  if (is.null(n)) {
    n <- max(score)
    message("n parameter not specified, using max(score) = ", n,
            " as the maximum score. Consider providing 'n' manually.")
  }
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 1 || n != round(n)) {
    stop("'n' must be a single positive integer.")
  }
  n <- as.integer(n)
  if (max(score) > n) stop("'score' contains values larger than n = ", n, ".")

  age_mean <- mean(age)
  age_sd   <- stats::sd(age)
  age_std  <- if (is.finite(age_sd) && age_sd > 0) (age - age_mean) / age_sd else rep(0, length(age))
  score_std <- standardize(score)

  b_mu    <- .cnorm_qr_basis(.cnorm_poly_design(age_std, mu))
  b_sigma <- .cnorm_qr_basis(.cnorm_poly_design(age_std, sigma))
  Z_mu    <- b_mu$Z
  Z_sigma <- b_sigma$Z
  y       <- score_std

  initial_params <- c(mean(y), rep(0, mu), log(stats::sd(y)), rep(0, sigma))

  control_defaults <- list(reltol = 1e-8, maxit = 1000L)
  control <- if (is.null(control)) control_defaults else utils::modifyList(control_defaults, control)

  result <- stats::optim(
    initial_params,
    log_likelihood,
    gr      = gradient_log_likelihood,
    X       = Z_mu,
    Z       = Z_sigma,
    y       = y,
    weights = weights,
    method  = "BFGS",
    hessian = TRUE,
    control = control
  )

  if (result$convergence != 0) {
    warning("Optimization did not converge (code: ", result$convergence,
            "). Consider adjusting control parameters.")
  }

  p_names <- c(paste0("beta_", 0:mu), paste0("gamma_", 0:sigma))
  bt <- .cnorm_qr_backtransform(
    par_Z       = result$par,
    hessian_Z   = result$hessian,
    bases       = list(beta = b_mu, gamma = b_sigma),
    param_names = p_names
  )
  result$hessian  <- bt$hessian_Z
  result$gradient <- gradient_log_likelihood(result$par, X = Z_mu, Z = Z_sigma,
                                             y = y, weights = weights)

  attr(result, "age_mean")         <- age_mean
  attr(result, "age_sd")           <- age_sd
  attr(result, "ageMin")           <- min(age)
  attr(result, "ageMax")           <- max(age)
  attr(result, "score_mean")       <- mean(score)
  attr(result, "score_sd")         <- stats::sd(score)
  attr(result, "max")              <- n
  attr(result, "N")                <- length(score)
  attr(result, "scaleMean")        <- sc$M
  attr(result, "scaleSD")          <- sc$SD
  attr(result, "descend")          <- isTRUE(descend)
  attr(result, "max_abs_gradient") <- max(abs(result$gradient), na.rm = TRUE)
  attr(result, "hessian_cond")     <- bt$hessian_cond

  model <- list(
    beta_est  = bt$est$beta,
    gamma_est = bt$est$gamma,
    se        = bt$se,
    vcov      = bt$vcov,
    mu        = mu,
    sigma     = sigma,
    descend   = isTRUE(descend),
    data      = cleaned$data,
    result    = result
  )
  class(model) <- c("cnormBetaBinomial", "cnormFit")

  if (plot) print(plot.cnormBetaBinomial(model, age, score, weights = weights))
  model
}

#' Fit a beta-binomial regression model for continuous norming (mode 2)
#'
#' @param age Numeric predictor vector.
#' @param score Numeric response vector.
#' @param n Maximum score / number of trials.
#' @param weights Optional observation weights.
#' @param alpha_degree Polynomial degree for log(alpha) (default 3).
#' @param beta_degree Polynomial degree for log(beta) (default 3).
#' @param control Optional control list for \code{\link[stats]{optim}}.
#' @param scale Norm scale specification (default \code{"T"}).
#' @param plot Logical; display percentile plot (default \code{TRUE}).
#' @param descend Logical; descending raw-score scale (default \code{FALSE}).
#' @return Object of class \code{c("cnormBetaBinomial2", "cnormFit")}.
#' @keywords internal
cnorm.betabinomial2 <- function(age,
                                score,
                                n = NULL,
                                weights = NULL,
                                alpha_degree = 3,
                                beta_degree = 3,
                                control = NULL,
                                scale = "T",
                                plot = TRUE,
                                descend = FALSE) {
  sc <- .cnorm_resolve_scale(scale)
  cleaned <- .cnorm_prepare_parametric(
    age = age, score = score, weights = weights,
    integer_only = TRUE, non_negative = TRUE,
    max_degree = max(alpha_degree, beta_degree)
  )
  age     <- cleaned$age
  score   <- cleaned$score
  weights <- cleaned$weights

  if (is.null(n)) {
    n <- max(score)
    message("n parameter not specified, using max(score) = ", n,
            " as the maximum score. Consider providing 'n' manually.")
  }
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 1 || n != round(n)) {
    stop("'n' must be a single positive integer.")
  }
  n <- as.integer(n)
  if (max(score) > n) stop("'score' contains values larger than n = ", n, ".")

  age_mean <- mean(age)
  age_sd   <- stats::sd(age)
  age_std  <- if (is.finite(age_sd) && age_sd > 0) (age - age_mean) / age_sd else rep(0, length(age))

  b_alpha <- .cnorm_qr_basis(.cnorm_poly_design(age_std, alpha_degree))
  b_beta  <- .cnorm_qr_basis(.cnorm_poly_design(age_std, beta_degree))
  Z_alpha <- b_alpha$Z
  Z_beta  <- b_beta$Z
  y       <- score
  lch     <- lchoose(n, y)

  initial_values <- tryCatch({
    vals <- suppressWarnings(betaCoefficients(y, n))
    vals[vals <= 0 | !is.finite(vals)] <- 1e-4
    vals
  }, error = function(e) {
    m <- max(mean(y), 1e-4)
    a <- 1.0
    b <- max((n - m) / m * a, 1e-4)
    c(a, b, m, stats::sd(y), n)
  })

  initial_params <- c(
    log(initial_values[1L]), rep(0, alpha_degree),
    log(initial_values[2L]), rep(0, beta_degree)
  )

  n_param <- alpha_degree + beta_degree + 2L
  if (n <= 50) {
    factr <- 1e4; maxit <- n_param * 100L
  } else if (n <= 150) {
    factr <- 1e5; maxit <- n_param * 150L
  } else {
    factr <- 1e6; maxit <- n_param * 200L
  }
  control_defaults <- list(factr = factr, maxit = maxit, lmm = min(n_param, 20L))
  control <- if (is.null(control)) control_defaults else utils::modifyList(control_defaults, control)

  run_optim <- function(par, ctrl) {
    stats::optim(
      par,
      log_likelihood2,
      gr      = gradient_log_likelihood2,
      X       = Z_alpha,
      Z       = Z_beta,
      y       = y,
      n       = n,
      weights = weights,
      lch     = lch,
      method  = "L-BFGS-B",
      hessian = TRUE,
      control = ctrl
    )
  }

  result <- tryCatch({
    run_optim(initial_params, control)
  }, error = function(e) {
    message("First optimization attempt failed. Trying with different parameters...")
    retry_params <- c(log(1.0), rep(0, alpha_degree),
                      log(3.0), rep(0, beta_degree))
    retry_ctrl <- control
    if (!is.null(retry_ctrl$factr)) retry_ctrl$factr <- retry_ctrl$factr * 100
    if (!is.null(retry_ctrl$maxit)) retry_ctrl$maxit <- retry_ctrl$maxit * 2L
    run_optim(retry_params, retry_ctrl)
  })

  if (result$convergence != 0) {
    warning("Optimization did not converge (code: ", result$convergence,
            "). Consider adjusting control parameters.")
  }

  p_names <- c(paste0("alpha_", 0:alpha_degree), paste0("beta_", 0:beta_degree))
  bt <- .cnorm_qr_backtransform(
    par_Z       = result$par,
    hessian_Z   = result$hessian,
    bases       = list(alpha = b_alpha, beta = b_beta),
    param_names = p_names
  )
  result$hessian  <- bt$hessian_Z
  result$gradient <- gradient_log_likelihood2(result$par, X = Z_alpha, Z = Z_beta,
                                              y = y, n = n, weights = weights)

  n_a <- ncol(Z_alpha)
  eta_a <- drop(Z_alpha %*% result$par[seq_len(n_a)])
  eta_b <- drop(Z_beta  %*% result$par[n_a + seq_len(ncol(Z_beta))])
  at_bound <- any(eta_a <= -20 + 1e-6 | eta_a >= 20 - 1e-6) ||
    any(eta_b <= -20 + 1e-6 | eta_b >= 20 - 1e-6)
  if (at_bound) {
    warning("Linear predictor(s) of log(alpha) or log(beta) reached their bounds [-20, 20] ",
            "at observed ages. Standard errors and Wald tests may not be valid. ",
            "Consider reducing model complexity.")
  }

  attr(result, "age_mean")         <- age_mean
  attr(result, "age_sd")           <- age_sd
  attr(result, "ageMin")           <- min(age)
  attr(result, "ageMax")           <- max(age)
  attr(result, "score_mean")       <- mean(score)
  attr(result, "score_sd")         <- stats::sd(score)
  attr(result, "max")              <- n
  attr(result, "N")                <- length(score)
  attr(result, "scaleMean")        <- sc$M
  attr(result, "scaleSD")          <- sc$SD
  attr(result, "descend")          <- isTRUE(descend)
  attr(result, "max_abs_gradient") <- max(abs(result$gradient), na.rm = TRUE)
  attr(result, "hessian_cond")     <- bt$hessian_cond

  model <- list(
    alpha_est    = bt$est$alpha,
    beta_est     = bt$est$beta,
    se           = bt$se,
    vcov         = bt$vcov,
    alpha_degree = alpha_degree,
    beta_degree  = beta_degree,
    at_bound     = at_bound,
    descend      = isTRUE(descend),
    data         = cleaned$data,
    result       = result
  )
  class(model) <- c("cnormBetaBinomial2", "cnormFit")

  if (plot) print(plot.cnormBetaBinomial(model, age, score, weights = weights))
  model
}


#' Fit a beta-binomial regression model for continuous norming
#'
#' Fits a beta-binomial regression model where \eqn{\alpha} and \eqn{\beta}
#' (\code{mode = 2}, recommended default) or \eqn{\mu} and \eqn{\sigma}
#' (\code{mode = 1}) vary as polynomial functions of age.
#'
#' @param age Numeric vector of predictor values (e.g., age).
#' @param score Numeric vector of non-negative integer response values.
#' @param n Maximum score (number of trials). Defaults to \code{max(score)}.
#' @param weights Optional numeric vector of observation weights.
#' @param mode 2 (default, direct \eqn{\alpha}/\eqn{\beta}) or 1 (\eqn{\mu}/\eqn{\sigma}).
#' @param alpha Polynomial degree for \eqn{\alpha} (or \eqn{\mu} in mode 1). Default 3.
#' @param beta Polynomial degree for \eqn{\beta} (or \eqn{\sigma} in mode 1). Default 3.
#' @param control Optional control list passed to \code{\link[stats]{optim}}.
#' @param scale Norm scale: \code{"T"} (default), \code{"IQ"}, \code{"z"},
#'   \code{"percentile"}, or \code{c(M, SD)}.
#' @param plot Logical; display diagnostic percentile plot (default \code{TRUE}).
#' @param descend Logical; if \code{TRUE}, lower raw scores receive higher norm
#'   scores (e.g., error counts on an \code{n}-item test). Default \code{FALSE}.
#' @return An object of class \code{c("cnormBetaBinomial2", "cnormFit")} or
#'   \code{c("cnormBetaBinomial", "cnormFit")}.
#' @examples
#' \dontrun{
#' model <- cnorm.betabinomial(ppvt$age, ppvt$raw, n = 228)
#' summary(model)
#' }
#' @export
cnorm.betabinomial <- function(age,
                               score,
                               n = NULL,
                               weights = NULL,
                               mode = 2,
                               alpha = 3,
                               beta = 3,
                               control = NULL,
                               scale = "T",
                               plot = TRUE,
                               descend = FALSE) {
  if (!is.numeric(age) || !is.numeric(score)) {
    stop("'age' and 'score' must be numeric vectors.")
  }
  if (length(age) != length(score)) {
    stop("Length of 'age' and 'score' must be the same.")
  }
  if (!(is.numeric(mode) && length(mode) == 1L && mode %in% c(1, 2))) {
    stop("'mode' must be 1 or 2.")
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) ||
      alpha < 0 || alpha != round(alpha)) {
    stop("'alpha' must be a non-negative integer.")
  }
  if (!is.numeric(beta) || length(beta) != 1L || !is.finite(beta) ||
      beta < 0 || beta != round(beta)) {
    stop("'beta' must be a non-negative integer.")
  }
  alpha <- as.integer(alpha)
  beta  <- as.integer(beta)

  if (mode == 2) {
    cnorm.betabinomial2(age, score, n, weights,
                        alpha_degree = alpha, beta_degree = beta,
                        control = control, scale = scale, plot = plot,
                        descend = descend)
  } else {
    cnorm.betabinomial1(age, score, n, weights,
                        mu = alpha, sigma = beta,
                        control = control, scale = scale, plot = plot,
                        descend = descend)
  }
}


# --------------------------------------------------------------------------
# Prediction of distribution parameters
# --------------------------------------------------------------------------

#' Predict mean, SD, alpha, and beta for a beta-binomial mode 1 model
#' @param model Object of class \code{"cnormBetaBinomial"}.
#' @param ages Numeric vector of ages.
#' @param n Optional maximum score.
#' @return Data frame with columns \code{age}, \code{mu}, \code{sigma}, \code{a}, \code{b}.
#' @keywords internal
predictCoefficients <- function(model, ages, n = NULL) {
  if (!inherits(model, "cnormBetaBinomial")) {
    stop("Wrong object. Please provide object from class 'cnormBetaBinomial'.")
  }
  age_sd <- attr(model$result, "age_sd")
  ages_std <- if (is.finite(age_sd) && age_sd > 0) {
    (ages - attr(model$result, "age_mean")) / age_sd
  } else {
    rep(0, length(ages))
  }
  X_new <- .cnorm_poly_design(ages_std, model$mu)
  Z_new <- .cnorm_poly_design(ages_std, model$sigma)

  predicted_mu_std    <- drop(X_new %*% model$beta_est)
  predicted_sigma_std <- exp(pmin(pmax(drop(Z_new %*% model$gamma_est), -20), 20))

  predicted_mu    <- predicted_mu_std * attr(model$result, "score_sd") + attr(model$result, "score_mean")
  predicted_sigma <- predicted_sigma_std * attr(model$result, "score_sd")

  if (is.null(n)) n <- attr(model$result, "max")

  m <- pmin(pmax(predicted_mu, 1e-6), n - 1e-6)
  v <- pmax(predicted_sigma^2, 1e-12)
  m2 <- m * m; m3 <- m2 * m
  denom <- n * v - n * m + m2

  a <- (m2 * n - m3 - m * v) / denom
  b <- a * ((n - m) / m)

  bad <- !is.finite(a) | !is.finite(b) | a <= 0 | b <= 0
  if (any(bad)) {
    p <- m[bad] / n
    phi <- 1e-3
    a[bad] <- pmax(p * phi, 1e-6)
    b[bad] <- pmax((1 - p) * phi, 1e-6)
  }

  data.frame(age = ages, mu = predicted_mu, sigma = predicted_sigma, a = a, b = b)
}

#' Predict alpha, beta, mean, and SD for a beta-binomial mode 2 model
#' @param model Object of class \code{"cnormBetaBinomial2"}.
#' @param ages Numeric vector of ages.
#' @param n Optional maximum score.
#' @return Data frame with columns \code{age}, \code{a}, \code{b}, \code{mu}, \code{sigma}.
#' @keywords internal
predictCoefficients2 <- function(model, ages, n = NULL) {
  if (!inherits(model, "cnormBetaBinomial2")) {
    stop("Wrong object. Please provide object from class 'cnormBetaBinomial2'.")
  }
  age_sd <- attr(model$result, "age_sd")
  ages_std <- if (is.finite(age_sd) && age_sd > 0) {
    (ages - attr(model$result, "age_mean")) / age_sd
  } else {
    rep(0, length(ages))
  }
  X_new <- .cnorm_poly_design(ages_std, model$alpha_degree)
  Z_new <- .cnorm_poly_design(ages_std, model$beta_degree)

  alpha <- exp(pmin(pmax(drop(X_new %*% model$alpha_est), -20), 20))
  beta  <- exp(pmin(pmax(drop(Z_new %*% model$beta_est), -20), 20))

  if (is.null(n)) n <- attr(model$result, "max")
  ab <- alpha + beta
  mu <- n * alpha / ab
  v  <- (n * alpha * beta * (ab + n)) / (ab^2 * (ab + 1))

  data.frame(age = ages, a = alpha, b = beta, mu = mu, sigma = sqrt(v))
}


#' Compute Parameters of a Beta-Binomial Distribution (Method of Moments)
#'
#' @param x Numeric vector of non-negative integer counts.
#' @param n Maximum possible value of \code{x} (defaults to \code{max(x)}).
#' @return Numeric vector \code{c(a, b, m, s, n)}.
#' @export
betaCoefficients <- function(x, n = NULL) {
  if (length(x) < 2L || any(!is.finite(x))) stop("'x' must contain at least two finite values.")
  if (is.null(n)) n <- max(x)
  if (max(x) > n) stop("'x' contains values larger than n = ", n, ".")

  m <- mean(x); s <- stats::sd(x); v <- s^2
  m2 <- m * m; m3 <- m2 * m
  denom <- n * v - n * m + m2

  if (m <= 0 || m >= n || !is.finite(denom) || denom == 0) {
    warning("Method of moments is degenerate (mean at the boundary of the ",
            "support or zero moment denominator). Returning NA for alpha and beta.")
    return(c(NA_real_, NA_real_, m, s, n))
  }

  a <- (m2 * n - m3 - m * v) / denom
  b <- a * ((n - m) / m)
  if (a <= 0 || b <= 0) {
    warning("Method of moments produced non-positive parameter estimates. ",
            "The dispersion of 'x' is incompatible with a beta-binomial distribution.")
  }
  c(a, b, m, s, n)
}


# --------------------------------------------------------------------------
# Norm tables and prediction
# --------------------------------------------------------------------------

#' Calculate Norm Tables for Beta-Binomial Distribution
#'
#' Generates norm tables for specific ages based on a fitted beta-binomial model.
#'
#' @param model Fitted model of class \code{"cnormBetaBinomial"} or
#'   \code{"cnormBetaBinomial2"} (also accepts reversed order \code{(ages, model)}).
#' @param ages Numeric vector of age points.
#' @param n Optional maximum score (number of trials).
#' @param m Optional output upper truncation bound (probabilities are still
#'   computed on the full support \code{0:n}).
#' @param start Optional minimum displayed raw score (default 0; probabilities
#'   are still computed on \code{0:n}).
#' @param end Optional alias for \code{m}.
#' @param minRaw,maxRaw Optional aliases for \code{start} and \code{end}.
#' @param range Range of norm scores in standard deviations (default 3;
#'   \code{NULL} or \code{Inf} disables clipping).
#' @param CI Confidence coefficient (0-1, default 0.9).
#' @param reliability Optional reliability coefficient (0-1) for Kelley CIs.
#' @return Named list of data frames (one per age).
#' @export
normTable.betabinomial <- function(model,
                                   ages,
                                   n = NULL,
                                   m = NULL,
                                   start = NULL,
                                   end = NULL,
                                   minRaw = NULL,
                                   maxRaw = NULL,
                                   range = 3,
                                   CI = .9,
                                   reliability = NULL) {
  if (is.numeric(model) && isBeta(ages)) {
    tmp <- model; model <- ages; ages <- tmp
  }
  if (!isBeta(model)) {
    stop("Wrong object. Please provide object from class 'cnormBetaBinomial' or 'cnormBetaBinomial2'.")
  }
  if (is.null(range)) range <- Inf
  if (!is.numeric(range) || length(range) != 1L || is.na(range) || range <= 0) {
    stop("'range' must be a single positive number (or Inf).")
  }

  ci_info <- .cnorm_ci_setup(CI = CI, reliability = reliability)
  if (is.null(n)) n <- attr(model$result, "max")

  if (is.null(start) && !is.null(minRaw)) start <- minRaw
  if (is.null(end)   && !is.null(maxRaw)) end   <- maxRaw
  if (is.null(m)     && !is.null(end))    m     <- end

  start <- if (is.null(start)) 0L else max(0L, as.integer(ceiling(start)))
  if (is.null(m) || m > n) m <- n
  m <- as.integer(floor(m))
  if (start > m) stop("'start' (", start, ") must be <= upper bound (", m, ").")

  predictions <- if (inherits(model, "cnormBetaBinomial")) {
    predictCoefficients(model, ages, n)
  } else {
    predictCoefficients2(model, ages, n)
  }

  mScale  <- attr(model$result, "scaleMean")
  sdScale <- attr(model$result, "scaleSD")
  descend <- isTRUE(attr(model$result, "descend"))

  result <- vector("list", length(ages))
  for (k in seq_along(ages)) {
    dist <- bb_distribution(predictions$a[k], predictions$b[k], n)
    perc <- if (descend) 1 - dist$perc else dist$perc
    z    <- pmin(pmax(stats::qnorm(pmin(pmax(perc, 1e-12), 1 - 1e-12)), -range), range)
    norm <- if (!is.na(mScale) && !is.na(sdScale)) mScale + sdScale * z else rep(NA_real_, length(z))

    df <- data.frame(
      x = dist$x, Px = dist$Px, Pcum = dist$cum,
      Percentile = perc * 100, z = z, norm = norm
    )
    df <- .cnorm_add_ci(df, z, mScale, sdScale, ci_info)
    result[[k]] <- df[df$x >= start & df$x <= m, , drop = FALSE]
  }

  names(result) <- as.character(ages)
  result
}


#' Predict Norm Scores from Raw Scores (Beta-Binomial model)
#'
#' @param object Fitted model object of class \code{"cnormBetaBinomial"} or
#'   \code{"cnormBetaBinomial2"}.
#' @param ... Additional arguments: \code{age}, \code{score}, \code{newdata},
#'   \code{range} (default 3), and \code{type} (\code{"norm"}, \code{"z"},
#'   or \code{"percentile"}).
#' @return Numeric vector of norm scores, z-scores, or percentile ranks.
#' @export
#' @family predict
predict.cnormBetaBinomial <- function(object, ...) {
  if (!isBeta(object)) {
    stop("Wrong object. Please provide object from class 'cnormBetaBinomial' or 'cnormBetaBinomial2'.")
  }

  parsed <- .cnorm_extract_predict_args(object, list(...))
  age   <- parsed$age
  score <- parsed$score
  range <- parsed$range
  type  <- parsed$type

  if (is.null(age) || is.null(score)) {
    stop("Both 'age' and 'score' must be provided (or supply 'newdata').")
  }
  if (length(age) != length(score)) {
    stop("The lengths of 'age' and 'score' must be the same.")
  }
  if (is.null(range)) range <- Inf
  if (!is.numeric(range) || length(range) != 1L || is.na(range) || range <= 0) {
    stop("'range' must be a single positive number (or Inf).")
  }

  n <- attr(object$result, "max")
  descend <- isTRUE(attr(object$result, "descend"))
  unique_ages <- unique(age)
  idx <- match(age, unique_ages)

  predictions <- if (inherits(object, "cnormBetaBinomial")) {
    predictCoefficients(object, unique_ages, n)
  } else {
    predictCoefficients2(object, unique_ages, n)
  }

  valid <- is.finite(score) & score >= 0 & score <= n & score == floor(score)
  if (any(!valid)) {
    warning("Some raw scores are missing, non-integer or outside the range 0 to ",
            n, ". Returning NA for these cases.")
  }

  percentiles <- rep(NA_real_, length(age))
  for (u in seq_along(unique_ages)) {
    rows <- which(idx == u & valid)
    if (length(rows) == 0L) next
    dist <- bb_distribution(predictions$a[u], predictions$b[u], n)
    p_u <- dist$perc[score[rows] + 1L]
    percentiles[rows] <- if (descend) 1 - p_u else p_u
  }

  if (type == "percentile") return(percentiles * 100)

  z_scores <- pmin(pmax(stats::qnorm(pmin(pmax(percentiles, 1e-12), 1 - 1e-12)), -range), range)
  if (type == "z") return(z_scores)

  mScale  <- attr(object$result, "scaleMean")
  sdScale <- attr(object$result, "scaleSD")
  if (!is.null(mScale) && !is.na(mScale) && !is.null(sdScale) && !is.na(sdScale)) {
    mScale + sdScale * z_scores
  } else {
    percentiles * 100
  }
}

#' @rdname predict.cnormBetaBinomial
#' @export
#' @family predict
predict.cnormBetaBinomial2 <- predict.cnormBetaBinomial


# --------------------------------------------------------------------------
# Plotting
# --------------------------------------------------------------------------

#' Plot Beta-Binomial Model with Data and Percentile Lines
#'
#' @param x Fitted model object of class \code{"cnormBetaBinomial"} or
#'   \code{"cnormBetaBinomial2"}.
#' @param ... Additional arguments: \code{age}, \code{score}, \code{weights},
#'   \code{percentiles}, \code{points}, and \code{discrete} (default \code{TRUE}).
#'   If \code{age} and \code{score} are omitted, stored training data are used.
#' @return A \code{ggplot} object.
#' @family plot
#' @export
plot.cnormBetaBinomial <- function(x, ...) {
  if (!isBeta(x)) {
    stop("Wrong object. Please provide object from class 'cnormBetaBinomial' or 'cnormBetaBinomial2'.")
  }
  args <- list(...)
  discrete <- if ("discrete" %in% names(args)) isTRUE(args$discrete) else TRUE
  n_max <- attr(x$result, "max")

  .cnorm_plot_parametric(
    model = x,
    args  = args,
    title = "Percentile Plot (Beta-Binomial Model)",
    quantile_fn = function(pred_ages, q_probs) {
      preds <- if (inherits(x, "cnormBetaBinomial")) {
        predictCoefficients(x, pred_ages, n_max)
      } else {
        predictCoefficients2(x, pred_ages, n_max)
      }
      mat <- vapply(seq_along(pred_ages), function(j) {
        if (discrete) {
          dist <- bb_distribution(preds$a[j], preds$b[j], n_max)
          if (anyNA(dist$cum)) return(rep(NA_real_, length(q_probs)))
          vapply(q_probs, function(p) as.numeric(dist$x[which.max(dist$cum >= p)]), numeric(1))
        } else {
          bb_quantile_mid(q_probs, preds$a[j], preds$b[j], n_max)
        }
      }, numeric(length(q_probs)))
      if (length(q_probs) == 1L) matrix(mat, ncol = 1L) else t(mat)
    },
    discrete = discrete,
    y_limits = c(0, n_max)
  )
}

#' @rdname plot.cnormBetaBinomial
#' @family plot
#' @export
plot.cnormBetaBinomial2 <- plot.cnormBetaBinomial


# --------------------------------------------------------------------------
# Diagnostics and summary
# --------------------------------------------------------------------------

#' Diagnostic Information for Beta-Binomial Model
#'
#' @param model Object of class \code{"cnormBetaBinomial"} or \code{"cnormBetaBinomial2"}.
#' @param age Optional numeric vector of ages.
#' @param score Optional numeric vector of raw scores.
#' @param weights Optional numeric vector of weights.
#' @return List of diagnostic statistics.
#' @export
diagnostics.betabinomial <- function(model, age = NULL, score = NULL, weights = NULL) {
  if (!isBeta(model)) {
    stop("Wrong object. Please provide object from class 'cnormBetaBinomial' or 'cnormBetaBinomial2'.")
  }

  opt_results <- model$result
  if (inherits(model, "cnormBetaBinomial")) {
    type        <- "cnormBetaBinomial"
    estimates   <- c(model$beta_est, model$gamma_est)
    param_names <- c(paste0("beta_",  seq_along(model$beta_est)  - 1L),
                     paste0("gamma_", seq_along(model$gamma_est) - 1L))
  } else {
    type        <- "cnormBetaBinomial2"
    estimates   <- c(model$alpha_est, model$beta_est)
    param_names <- c(paste0("alpha_", seq_along(model$alpha_est) - 1L),
                     paste0("beta_",  seq_along(model$beta_est)  - 1L))
  }
  n_params <- length(estimates)
  n_obs    <- attr(model$result, "N")
  convergence <- opt_results$convergence == 0

  max_gradient <- attr(model$result, "max_abs_gradient")
  if (is.null(max_gradient)) {
    max_gradient <- if (is.numeric(opt_results$gradient) && length(opt_results$gradient) > 0L) {
      max(abs(opt_results$gradient), na.rm = TRUE)
    } else {
      NA_real_
    }
  }

  se <- model$se
  if (is.null(se) || length(se) != n_params) {
    se <- tryCatch({
      d <- diag(solve(opt_results$hessian))
      d[d < 0] <- NA_real_
      sqrt(d)
    }, error = function(e) rep(NA_real_, n_params))
  }
  z_values <- ifelse(is.na(se) | se == 0, NA_real_, estimates / se)
  p_values <- ifelse(is.na(z_values), NA_real_, 2 * stats::pnorm(-abs(z_values)))

  log_likelihood <- -opt_results$value
  AIC <- 2 * n_params - 2 * log_likelihood
  BIC <- log(n_obs) * n_params - 2 * log_likelihood

  R2 <- NA_real_; rmse <- NA_real_; bias <- NA_real_; note <- NULL
  if (!is.null(age) && !is.null(score)) {
    mf   <- .cnorm_manifest_fit(model, age, score, weights)
    R2   <- mf$R2; rmse <- mf$rmse; bias <- mf$bias
  } else {
    note <- "No age and raw scores provided. Cannot calculate R2, RMSE, and bias."
  }

  list(
    type             = type,
    converged        = convergence,
    n_evaluations    = opt_results$counts["function"],
    n_gradient       = opt_results$counts["gradient"],
    final_value      = opt_results$value,
    message          = opt_results$message,
    note             = note,
    AIC              = AIC,
    BIC              = BIC,
    log_likelihood   = log_likelihood,
    max_gradient     = max_gradient,
    max_abs_gradient = max_gradient,
    hessian_cond     = attr(model$result, "hessian_cond") %||% NA_real_,
    n_params         = n_params,
    n_obs            = n_obs,
    param_estimates  = stats::setNames(estimates, param_names),
    param_se         = stats::setNames(se, param_names),
    z_values         = stats::setNames(z_values, param_names),
    p_values         = stats::setNames(p_values, param_names),
    R2               = R2,
    rmse             = rmse,
    bias             = bias
  )
}


#' Summarize a Beta-Binomial Continuous Norming Model
#'
#' @param object Object of class \code{"cnormBetaBinomial"} or \code{"cnormBetaBinomial2"}.
#' @param ... Optional \code{age}, \code{score}, \code{weights} for manifest fit metrics.
#' @return Invisibly returns the diagnostics list.
#' @seealso \code{\link{cnorm.betabinomial}}, \code{\link{diagnostics.betabinomial}}
#' @export
summary.cnormBetaBinomial <- function(object, ...) {
  args <- list(...)
  age     <- if ("age"     %in% names(args)) args$age     else if (length(args) >= 1L) args[[1L]] else NULL
  score   <- if ("score"   %in% names(args)) args$score   else if (length(args) >= 2L) args[[2L]] else NULL
  weights <- if ("weights" %in% names(args)) args$weights else if (length(args) >= 3L) args[[3L]] else NULL

  diag <- diagnostics.betabinomial(object, age, score, weights)

  cat("Beta-Binomial Continuous Norming Model\n")
  cat("---------------------------------------\n")
  cat("Model type:", diag$type, "\n")
  if (isTRUE(attr(object$result, "descend"))) {
    cat("Direction: Descending\n")
  }
  cat("Number of observations:", diag$n_obs, "\n")
  cat("Number of parameters:", diag$n_params, "\n\n")

  cat("Model Fit:\n")
  cat("  Log-likelihood:", round(diag$log_likelihood, 2), "\n")
  cat("  AIC:", round(diag$AIC, 2), "\n")
  cat("  BIC:", round(diag$BIC, 2), "\n")
  if (!is.na(diag$R2)) {
    cat("  R-squared:", round(diag$R2, 4), "\n")
    cat("  RMSE:", round(diag$rmse, 4), "\n")
    cat("  Bias:", round(diag$bias, 4), "\n")
  }
  cat("\n")

  cat("Convergence:\n")
  cat("  Converged:", diag$converged, "\n")
  cat("  Function evaluations:", diag$n_evaluations, "\n")
  cat("  Gradient evaluations:", diag$n_gradient, "\n")
  if (!is.na(diag$max_gradient)) cat("  Max gradient:", round(diag$max_gradient, 6), "\n")
  if (!is.na(diag$hessian_cond)) cat("  Hessian condition number:", format(diag$hessian_cond, digits = 3), "\n")
  if (!is.null(diag$message))    cat("  Message:", diag$message, "\n")
  cat("\n")

  cat("Parameter Estimates:\n")
  param_table <- data.frame(
    Estimate = diag$param_estimates, `Std. Error` = diag$param_se,
    `z value` = diag$z_values, `Pr(>|z|)` = diag$p_values,
    check.names = FALSE
  )
  print(param_table, digits = 4)

  invisible(diag)
}

#' @rdname summary.cnormBetaBinomial
#' @export
summary.cnormBetaBinomial2 <- summary.cnormBetaBinomial


# --------------------------------------------------------------------------
# Automatic model selection
# --------------------------------------------------------------------------

#' Automatic model selection for beta-binomial continuous norming via BIC
#'
#' @param age,score Numeric vectors of predictor and response values.
#' @param n Maximum score (defaults to \code{max(score)}).
#' @param weights Optional numeric vector of weights.
#' @param mode 1 (\eqn{\mu}/\eqn{\sigma}) or 2 (direct \eqn{\alpha}/\eqn{\beta}, default).
#' @param max_alpha,max_beta Maximum polynomial degrees (default 4).
#' @param min_alpha,min_beta Minimum polynomial degrees (default 1).
#' @param control Optional control list for \code{\link[stats]{optim}}.
#' @param scale Norm scale (default \code{"T"}).
#' @param parallel Logical; attempt parallel execution (default \code{TRUE}).
#' @param n_cores Optional core count (defaults to logical cores minus one).
#' @param plot Logical; plot selected model (default \code{TRUE}).
#' @param verbose Logical; print progress (default \code{TRUE}).
#' @param descend Logical; descending raw-score scale (default \code{FALSE}).
#' @return Selected fitted model with \code{$selection} metadata.
#' @export
autoselect.betabinomial <- function(age,
                                    score,
                                    n         = NULL,
                                    weights   = NULL,
                                    mode      = 2,
                                    max_alpha = 4,
                                    max_beta  = 4,
                                    min_alpha = 1,
                                    min_beta  = 1,
                                    control   = NULL,
                                    scale     = "T",
                                    parallel  = TRUE,
                                    n_cores   = NULL,
                                    plot      = TRUE,
                                    verbose   = TRUE,
                                    descend   = FALSE) {
  if (!is.numeric(age) || !is.numeric(score))
    stop("'age' and 'score' must be numeric vectors.")
  if (length(age) != length(score))
    stop("Length of 'age' and 'score' must be the same.")
  if (!is.null(weights) && (!is.numeric(weights) || length(weights) != length(age)))
    stop("'weights' must be a numeric vector with the same length as 'age' and 'score'.")
  if (!all(is.finite(c(min_alpha, max_alpha, min_beta, max_beta))) ||
      any(c(min_alpha, max_alpha, min_beta, max_beta) != round(c(min_alpha, max_alpha, min_beta, max_beta))))
    stop("The degree limits must be finite integers.")
  if (max_alpha < min_alpha) stop("'max_alpha' must be >= 'min_alpha'.")
  if (max_beta  < min_beta)  stop("'max_beta' must be >= 'min_beta'.")
  if (min_alpha < 1 || min_beta < 1) stop("Minimum degrees must be >= 1.")
  if (!(mode %in% c(1, 2))) stop("'mode' must be 1 or 2.")

  # Remove observations with non-positive weights before inferring n
  if (!is.null(weights)) {
    keep <- .cnorm_weight_keep(weights)

    age     <- age[keep]
    score   <- score[keep]
    weights <- weights[keep]

    if (length(age) == 0L) {
      stop(
        "No observations remain after removing cases with non-positive weights.",
        call. = FALSE
      )
    }
  }

  if (is.null(n)) {
    finite_keep <- is.finite(age) & is.finite(score)
    if (!is.null(weights)) finite_keep <- finite_keep & is.finite(weights)
    if (!any(finite_keep)) {
      stop("Insufficient valid observations after removing non-finite cases.", call. = FALSE)
    }
    n <- max(score[finite_keep])
    if (verbose) message("n not specified; using max(score) = ", n)
  }

  grid <- expand.grid(alpha = min_alpha:max_alpha, beta = min_beta:max_beta, KEEP.OUT.ATTRS = FALSE)
  pairs <- lapply(seq_len(nrow(grid)), function(i) c(grid$alpha[i], grid$beta[i]))

  if (verbose) {
    cat(sprintf("Search grid: %d candidate models (alpha %d:%d, beta %d:%d, mode %d).\n",
                length(pairs), min_alpha, max_alpha, min_beta, max_beta, mode))
    utils::flush.console()
  }

  fit_worker <- function(p) {
    cnorm_fn <- if (exists("cnorm.betabinomial", mode = "function")) get("cnorm.betabinomial", mode = "function")
    else get("cnorm.betabinomial", envir = asNamespace("cNORM"))
    diag_fn  <- if (exists("diagnostics.betabinomial", mode = "function")) get("diagnostics.betabinomial", mode = "function")
    else get("diagnostics.betabinomial", envir = asNamespace("cNORM"))

    tryCatch({
      m <- suppressMessages(suppressWarnings(
        cnorm_fn(
          age = age, score = score, n = n, weights = weights,
          mode = mode, alpha = p[1L], beta = p[2L],
          control = control, scale = scale, plot = FALSE, descend = descend
        )
      ))
      d <- diag_fn(m)
      list(alpha = p[1L], beta = p[2L], model = m,
           BIC = if (is.finite(d$BIC)) d$BIC else Inf,
           AIC = d$AIC, logLik = d$log_likelihood,
           converged = isTRUE(d$converged),
           at_bound  = isTRUE(m$at_bound),
           status = if (!is.finite(d$BIC)) "error"
           else if (!isTRUE(d$converged)) "not_converged" else "ok",
           message = NA_character_)
    }, error = function(e) {
      list(alpha = p[1L], beta = p[2L], model = NULL,
           BIC = Inf, AIC = NA_real_, logLik = NA_real_,
           converged = FALSE, at_bound = NA, status = "error",
           message = conditionMessage(e))
    })
  }

  report_fn <- function(r) {
    if (!verbose) return(invisible(NULL))
    tag <- if (r$status == "error") {
      paste0("  [error: ", r$message, "]")
    } else {
      paste0(
        if (r$status == "not_converged") "  (not strictly converged)" else "",
        if (isTRUE(r$at_bound)) "  (parameter at boundary)" else ""
      )
    }
    cat(sprintf("  alpha = %d, beta = %d : BIC = %s%s\n",
                r$alpha, r$beta, formatC(r$BIC, digits = 3, format = "f"), tag))
    utils::flush.console()
  }

  results <- .cnorm_grid_search(
    pairs       = pairs,
    fit_worker  = fit_worker,
    report_fn   = report_fn,
    check_fns   = c("cnorm.betabinomial", "diagnostics.betabinomial"),
    export_vars = c("age", "score", "n", "weights", "mode", "control", "scale", "descend"),
    export_env  = environment(),
    parallel    = parallel,
    n_cores     = n_cores,
    verbose     = verbose
  )

  bics     <- vapply(results, `[[`, numeric(1), "BIC")
  status   <- vapply(results, `[[`, character(1), "status")
  at_bound <- vapply(results, function(r) isTRUE(r$at_bound), logical(1))

  if (all(!is.finite(bics))) {
    stop("Selection failed: no model produced a finite BIC. ",
         "Inspect $selection$evaluated for per-fit messages.")
  }

  clean <- which(status == "ok" & !at_bound & is.finite(bics))
  if (length(clean) > 0L) {
    pool <- clean
  } else {
    conv_pool <- which(status == "ok" & is.finite(bics))
    if (length(conv_pool) > 0L) {
      pool <- conv_pool
      warning("No candidate model converged cleanly with linear predictors inside admissible bounds. ",
              "The best converged candidate was selected; inspect $selection$evaluated and consider lower degrees.")
    } else {
      pool <- which(status != "error" & is.finite(bics))
      warning("No candidate model converged strictly. ",
              "The best remaining candidate was selected; inspect $selection$evaluated and consider lower degrees.")
    }
  }
  current <- results[[pool[which.min(bics[pool])]]]

  evaluated <- do.call(rbind, lapply(results, function(r) {
    data.frame(alpha = r$alpha, beta = r$beta, BIC = r$BIC, AIC = r$AIC,
               logLik = r$logLik, converged = r$converged, at_bound = r$at_bound,
               status = r$status, message = r$message, stringsAsFactors = FALSE)
  }))
  evaluated <- evaluated[order(evaluated$BIC), , drop = FALSE]
  rownames(evaluated) <- NULL

  if (verbose) {
    cat(sprintf("\nSelected model: alpha = %d, beta = %d (BIC = %.3f)\n",
                current$alpha, current$beta, current$BIC))
  }

  final_model <- current$model
  final_model$selection <- list(
    evaluated = evaluated,
    selected  = list(alpha = current$alpha, beta = current$beta, BIC = current$BIC),
    mode      = mode
  )

  if (plot) print(plot(final_model, age = age, score = score, weights = weights))
  final_model
}
