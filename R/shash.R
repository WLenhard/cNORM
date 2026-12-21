# ===========================================================================
# Sinh-Arcsinh (SHASH) regression for continuous norming (parametric cNORM)
# ===========================================================================

#' Fit a Sinh-Arcsinh (shash) Regression Model for Continuous Norming
#'
#' Fits a four-parameter Sinh-Arcsinh (Jones & Pewsey, 2009) regression model
#' where location (\eqn{\mu}), scale (\eqn{\sigma}, log link), skewness
#' (\eqn{\epsilon}), and optionally tail weight (\eqn{\delta}, log link) vary
#' smoothly as polynomial functions of age or another continuous predictor.
#'
#' @param age Numeric vector of predictor values (typically age).
#' @param score Numeric vector of response values (raw test scores).
#' @param weights Optional numeric vector of non-negative observation weights.
#' @param mu_degree Non-negative integer polynomial degree for \code{mu(age)} (default 3).
#' @param sigma_degree Non-negative integer polynomial degree for \code{log(sigma(age))} (default 2).
#' @param epsilon_degree Non-negative integer polynomial degree for \code{epsilon(age)} (default 2).
#' @param delta_degree Non-negative integer polynomial degree for \code{log(delta(age))}
#'   (default 1), or \code{NULL} to fix \code{delta} at the value given in \code{delta}.
#' @param delta Positive fixed tail-weight parameter (default 1), used when
#'   \code{delta_degree = NULL} (and as intercept starting value otherwise).
#' @param control Optional control list passed to \code{\link[stats]{optim}}
#'   (defaults: \code{factr = 1e4}, \code{maxit = n_param * 200},
#'   \code{lmm = min(n_param, 20)}).
#' @param scale Norm scale: \code{"T"} (default), \code{"IQ"}, \code{"z"},
#'   \code{"percentile"}, or \code{c(M, SD)}.
#' @param plot Logical; display diagnostic percentile plot (default \code{TRUE}).
#' @param descend Logical; if \code{TRUE}, lower raw scores receive higher norm
#'   scores (e.g., reaction times or error scales). Default \code{FALSE}.
#'
#' @return An object of class \code{c("cnormShash", "cnormFit")} containing
#'   \code{mu_est}, \code{sigma_est}, \code{epsilon_est}, \code{delta_est},
#'   \code{delta}, \code{se}, \code{vcov}, polynomial degrees, \code{at_bound},
#'   \code{descend}, \code{data}, and \code{result}.
#'
#' @details
#' Parameters are estimated via maximum likelihood using L-BFGS-B with analytic
#' gradients in a QR-orthogonalized polynomial basis for numerical stability;
#' returned coefficients, standard errors, and covariance matrix are mapped back
#' onto the standard raw polynomial scale in standardized age.
#'
#' @references
#' Jones, M. C., & Pewsey, A. (2009). Sinh-arcsinh distributions. \emph{Biometrika}, 96(4), 761-780.
#'
#' Lenhard, A., Lenhard, W., & Gary, S. (2019). Continuous norming of psychometric tests: A
#' simulation study of parametric and semi-parametric approaches. \emph{PLoS ONE}, 14(9), e0222279.
#'
#' @seealso \code{\link{cnorm}}, \code{\link{autoselect.shash}},
#'   \code{\link{normTable.shash}}, \code{\link{dshash}}
#' @examples
#' \dontrun{
#' model <- cnorm.shash(age = ppvt$age, score = ppvt$raw)
#' summary(model)
#' }
#' @author Wolfgang Lenhard
#' @export
cnorm.shash <- function(age,
                        score,
                        weights = NULL,
                        mu_degree = 3,
                        sigma_degree = 2,
                        epsilon_degree = 2,
                        delta_degree = 1,
                        delta = 1,
                        control = NULL,
                        scale = "T",
                        plot = TRUE,
                        descend = FALSE) {
  check_deg <- function(val, nm, allow_null = FALSE) {
    if (allow_null && is.null(val)) return(NULL)
    if (is.null(val) || !is.numeric(val) || length(val) != 1L ||
        !is.finite(val) || val < 0 || val != round(val)) {
      stop("'", nm, "' must be a non-negative integer",
           if (allow_null) " or NULL" else "", ".")
    }
    as.integer(val)
  }

  mu_degree      <- check_deg(mu_degree, "mu_degree")
  sigma_degree   <- check_deg(sigma_degree, "sigma_degree")
  epsilon_degree <- check_deg(epsilon_degree, "epsilon_degree")
  delta_degree   <- check_deg(delta_degree, "delta_degree", allow_null = TRUE)

  if (!is.numeric(delta) || length(delta) != 1L || !is.finite(delta) || delta <= 0) {
    stop("Delta parameter must be positive.")
  }

  sc <- .cnorm_resolve_scale(scale)
  max_deg <- max(mu_degree, sigma_degree, epsilon_degree,
                 if (is.null(delta_degree)) 0L else delta_degree)
  cleaned <- .cnorm_prepare_parametric(
    age = age, score = score, weights = weights, max_degree = max_deg
  )
  age     <- cleaned$age
  score   <- cleaned$score
  weights <- cleaned$weights

  age_mean <- mean(age)
  age_sd   <- stats::sd(age)
  age_std  <- if (is.finite(age_sd) && age_sd > 0) (age - age_mean) / age_sd else rep(0, length(age))

  # QR-orthogonalized design matrices
  b_mu      <- .cnorm_qr_basis(.cnorm_poly_design(age_std, mu_degree))
  b_sigma   <- .cnorm_qr_basis(.cnorm_poly_design(age_std, sigma_degree))
  b_epsilon <- .cnorm_qr_basis(.cnorm_poly_design(age_std, epsilon_degree))

  use_varying_delta <- !is.null(delta_degree)
  b_delta <- if (use_varying_delta) .cnorm_qr_basis(.cnorm_poly_design(age_std, delta_degree)) else NULL

  Z_mu      <- b_mu$Z
  Z_sigma   <- b_sigma$Z
  Z_epsilon <- b_epsilon$Z
  Z_delta   <- if (use_varying_delta) b_delta$Z else NULL

  initial_params <- c(
    mean(score), rep(0, mu_degree),
    log(stats::sd(score)), rep(0, sigma_degree),
    0, rep(0, epsilon_degree),
    if (use_varying_delta) c(log(delta), rep(0, delta_degree)) else NULL
  )

  n_param <- length(initial_params)
  control_defaults <- list(factr = 1e4, maxit = n_param * 200L, lmm = min(n_param, 20L))
  control <- if (is.null(control)) control_defaults else utils::modifyList(control_defaults, control)

  fixed_delta <- if (use_varying_delta) NULL else delta

  # Optimize in QR basis; linear predictors are clamped inside likelihood/gradient
  result <- tryCatch({
    stats::optim(
      initial_params,
      log_likelihood_shash,
      gr          = gradient_shash,
      X_mu        = Z_mu,
      X_sigma     = Z_sigma,
      X_epsilon   = Z_epsilon,
      X_delta     = Z_delta,
      y           = score,
      weights     = weights,
      fixed_delta = fixed_delta,
      method      = "L-BFGS-B",
      hessian     = TRUE,
      control     = control
    )
  }, error = function(e) {
    message("First optimization attempt failed. Trying with different parameters...")
    s_robust <- stats::mad(score)
    if (!is.finite(s_robust) || s_robust <= 0) s_robust <- stats::sd(score)
    retry_par <- c(
      stats::median(score), rep(0, mu_degree),
      log(s_robust), rep(0, sigma_degree),
      0, rep(0, epsilon_degree),
      if (use_varying_delta) c(log(delta), rep(0, delta_degree)) else NULL
    )
    retry_ctrl <- control
    retry_ctrl$factr <- if (is.null(retry_ctrl$factr)) 1e5 else retry_ctrl$factr * 10
    retry_ctrl$maxit <- if (is.null(retry_ctrl$maxit)) 1000L else retry_ctrl$maxit * 2L
    stats::optim(
      retry_par,
      log_likelihood_shash,
      gr          = gradient_shash,
      X_mu        = Z_mu,
      X_sigma     = Z_sigma,
      X_epsilon   = Z_epsilon,
      X_delta     = Z_delta,
      y           = score,
      weights     = weights,
      fixed_delta = fixed_delta,
      method      = "L-BFGS-B",
      hessian     = TRUE,
      control     = retry_ctrl
    )
  })

  if (result$convergence != 0) {
    warning("Optimization did not converge (code: ", result$convergence,
            "). Consider adjusting control parameters or polynomial degrees. ",
            "Check percentile curves for plausibility.")
  }

  bases <- list(mu = b_mu, sigma = b_sigma, epsilon = b_epsilon)
  p_names <- c(
    paste0("mu_", 0:mu_degree),
    paste0("log(sigma)_", 0:sigma_degree),
    paste0("epsilon_", 0:epsilon_degree)
  )
  if (use_varying_delta) {
    bases$delta <- b_delta
    p_names <- c(p_names, paste0("log(delta)_", 0:delta_degree))
  }

  bt <- .cnorm_qr_backtransform(
    par_Z       = result$par,
    hessian_Z   = result$hessian,
    bases       = bases,
    param_names = p_names
  )
  result$hessian <- bt$hessian_Z
  result$gradient <- gradient_shash(
    result$par,
    X_mu = Z_mu, X_sigma = Z_sigma, X_epsilon = Z_epsilon, X_delta = Z_delta,
    y = score, weights = weights, fixed_delta = fixed_delta
  )

  # Check whether any clamped linear predictor hit its boundary at observed ages
  n_mu <- ncol(Z_mu); n_sig <- ncol(Z_sigma); n_eps <- ncol(Z_epsilon)
  eta_sig <- drop(Z_sigma   %*% result$par[n_mu + seq_len(n_sig)])
  eta_eps <- drop(Z_epsilon %*% result$par[n_mu + n_sig + seq_len(n_eps)])
  at_bound <- any(eta_sig <= -10 + 1e-6 | eta_sig >= 10 - 1e-6) ||
    any(eta_eps <= -10 + 1e-6 | eta_eps >= 10 - 1e-6)
  if (use_varying_delta) {
    eta_del <- drop(Z_delta %*% result$par[n_mu + n_sig + n_eps + seq_len(ncol(Z_delta))])
    at_bound <- at_bound || any(eta_del <= -2 + 1e-6 | eta_del >= 2 - 1e-6)
  }
  if (at_bound) {
    warning("One or more linear predictors reached their admissible bounds at observed ages. ",
            "Standard errors and Wald tests may not be valid. Consider reducing model complexity.")
  }

  attr(result, "age_mean")         <- age_mean
  attr(result, "age_sd")           <- age_sd
  attr(result, "ageMin")           <- min(age)
  attr(result, "ageMax")           <- max(age)
  attr(result, "score_mean")       <- mean(score)
  attr(result, "score_sd")         <- stats::sd(score)
  attr(result, "max")              <- max(score)
  attr(result, "min")              <- min(score)
  attr(result, "N")                <- length(score)
  attr(result, "scaleMean")        <- sc$M
  attr(result, "scaleSD")          <- sc$SD
  attr(result, "delta")            <- delta
  attr(result, "descend")          <- isTRUE(descend)
  attr(result, "max_abs_gradient") <- max(abs(result$gradient), na.rm = TRUE)
  attr(result, "hessian_cond")     <- bt$hessian_cond

  model <- list(
    mu_est         = bt$est$mu,
    sigma_est      = bt$est$sigma,
    epsilon_est    = bt$est$epsilon,
    delta_est      = if (use_varying_delta) bt$est$delta else NULL,
    delta          = delta,
    se             = bt$se,
    vcov           = bt$vcov,
    mu_degree      = mu_degree,
    sigma_degree   = sigma_degree,
    epsilon_degree = epsilon_degree,
    delta_degree   = delta_degree,
    at_bound       = at_bound,
    descend        = isTRUE(descend),
    data           = cleaned$data,
    result         = result
  )
  class(model) <- c("cnormShash", "cnormFit")

  if (plot) {
    print(plot.cnormShash(model, age, score, weights = weights))
  }
  model
}


#' Sinh-Arcsinh (shash) Distribution
#'
#' Density, distribution function, quantile function and random generation
#' for the Sinh-Arcsinh distribution (Jones & Pewsey, 2009).
#'
#' @name shash
#' @aliases dshash pshash qshash rshash
#' @param x,q Vector of quantiles.
#' @param p Vector of probabilities.
#' @param n Number of observations.
#' @param mu Location parameter (default 0).
#' @param sigma Scale parameter (> 0, default 1).
#' @param epsilon Skewness parameter (default 0).
#' @param delta Tail weight parameter (> 0, default 1).
#' @param log,log.p Logical; probabilities given as log(p).
#' @param lower.tail Logical; if TRUE (default), P[X <= x], else P[X > x].
#' @return \code{dshash} gives the density, \code{pshash} the CDF,
#'   \code{qshash} the quantile function, and \code{rshash} random deviates.
#' @references Jones, M. C., & Pewsey, A. (2009). Sinh-arcsinh distributions.
#'   \emph{Biometrika}, 96(4), 761-780. \doi{10.1093/biomet/asp053}
#' @export
#' @rdname shash
dshash <- function(x, mu = 0, sigma = 1, epsilon = 0, delta = 1, log = FALSE) {
  z <- (x - mu) / sigma
  arg <- delta * asinh(z) + epsilon
  abs_arg <- pmin.int(abs(arg), 350)
  log_cosh <- abs_arg + log1p(exp(-2 * abs_arg)) - 0.6931471805599453
  S <- sinh(abs_arg)

  logdens <- log(delta) - log(sigma) - 0.918938533204673 -
    0.5 * log1p(z * z) - 0.5 * S * S + log_cosh

  nan_idx <- is.nan(logdens) & !is.nan(x + mu + sigma + epsilon + delta)
  if (any(nan_idx)) logdens[nan_idx] <- -Inf
  if (log) logdens else exp(logdens)
}

#' @export
#' @rdname shash
pshash <- function(q, mu = 0, sigma = 1, epsilon = 0, delta = 1,
                   lower.tail = TRUE, log.p = FALSE) {
  z <- (q - mu) / sigma
  u <- sinh(delta * asinh(z) + epsilon)
  stats::pnorm(u, lower.tail = lower.tail, log.p = log.p)
}

#' @export
#' @rdname shash
qshash <- function(p, mu = 0, sigma = 1, epsilon = 0, delta = 1,
                   lower.tail = TRUE, log.p = FALSE) {
  u <- stats::qnorm(p, lower.tail = lower.tail, log.p = log.p)
  z <- sinh((asinh(u) - epsilon) / delta)
  mu + sigma * z
}

#' @export
#' @rdname shash
rshash <- function(n, mu = 0, sigma = 1, epsilon = 0, delta = 1) {
  u <- stats::rnorm(n)
  z <- sinh((asinh(u) - epsilon) / delta)
  mu + sigma * z
}

#' Negative log-likelihood for a SHASH regression model
#' @param params Parameter vector.
#' @param X_mu,X_sigma,X_epsilon,X_delta Design matrices.
#' @param y Response vector.
#' @param weights Optional observation weights.
#' @param fixed_delta Fixed delta when \code{X_delta} is NULL.
#' @return Negative log-likelihood scalar.
#' @keywords internal
log_likelihood_shash <- function(params, X_mu, X_sigma, X_epsilon,
                                 X_delta = NULL, y, weights = NULL,
                                 fixed_delta = NULL) {
  n_mu      <- ncol(X_mu)
  n_sigma   <- ncol(X_sigma)
  n_epsilon <- ncol(X_epsilon)
  n_delta   <- if (!is.null(X_delta)) ncol(X_delta) else 0L

  mu        <- drop(X_mu %*% params[seq_len(n_mu)])
  log_sigma <- pmin.int(pmax.int(drop(X_sigma %*% params[n_mu + seq_len(n_sigma)]), -10), 10)
  sigma     <- exp(log_sigma)
  epsilon   <- pmin.int(pmax.int(drop(X_epsilon %*% params[n_mu + n_sigma + seq_len(n_epsilon)]), -10), 10)

  if (!is.null(X_delta)) {
    log_delta <- pmin.int(pmax.int(drop(X_delta %*% params[n_mu + n_sigma + n_epsilon + seq_len(n_delta)]), -2), 2)
    delta <- exp(log_delta)
  } else {
    delta <- fixed_delta
  }

  if (is.null(weights)) weights <- 1

  log_densities <- dshash(y, mu, sigma, epsilon, delta, log = TRUE)
  bad <- !is.finite(log_densities)
  if (any(bad)) {
    if (anyNA(log_densities)) return(1e10)
    log_densities[bad] <- -1e6
  }

  loglik <- sum(weights * log_densities)
  if (!is.finite(loglik)) return(1e10)
  -loglik
}

#' Analytic gradient of the negative log-likelihood for a SHASH regression model
#' @inheritParams log_likelihood_shash
#' @return Numeric gradient vector.
#' @keywords internal
gradient_shash <- function(params, X_mu, X_sigma, X_epsilon,
                           X_delta = NULL, y, weights = NULL,
                           fixed_delta = NULL) {
  n_mu      <- ncol(X_mu)
  n_sigma   <- ncol(X_sigma)
  n_epsilon <- ncol(X_epsilon)
  n_delta   <- if (!is.null(X_delta)) ncol(X_delta) else 0L

  mu <- drop(X_mu %*% params[seq_len(n_mu)])

  eta_sigma  <- drop(X_sigma %*% params[n_mu + seq_len(n_sigma)])
  sigma_free <- (eta_sigma > -10) & (eta_sigma < 10)
  sigma      <- exp(pmin.int(pmax.int(eta_sigma, -10), 10))

  eta_epsilon  <- drop(X_epsilon %*% params[n_mu + n_sigma + seq_len(n_epsilon)])
  epsilon_free <- (eta_epsilon > -10) & (eta_epsilon < 10)
  epsilon      <- pmin.int(pmax.int(eta_epsilon, -10), 10)

  if (!is.null(X_delta)) {
    eta_delta  <- drop(X_delta %*% params[n_mu + n_sigma + n_epsilon + seq_len(n_delta)])
    delta_free <- (eta_delta > -2) & (eta_delta < 2)
    delta      <- exp(pmin.int(pmax.int(eta_delta, -2), 2))
  } else {
    delta <- fixed_delta
  }

  if (is.null(weights)) weights <- 1

  z <- (y - mu) / sigma
  asinh_z <- asinh(z)
  A <- delta * asinh_z + epsilon

  A_c <- pmin.int(pmax.int(A, -350), 350)
  gA  <- pmin.int(pmax.int(tanh(A) - sinh(A_c) * cosh(A_c), -1e10), 1e10)

  r      <- 1 / sqrt(1 + z * z)
  gz     <- -z * r * r + gA * delta * r
  d_mu   <- -gz / sigma
  d_lsig <- -1 - gz * z
  d_eps  <- gA

  ok <- is.finite(d_mu) & is.finite(d_lsig) & is.finite(d_eps)
  if (!is.null(X_delta)) {
    d_ldel <- 1 + gA * delta * asinh_z
    ok <- ok & is.finite(d_ldel)
    d_ldel[!ok] <- 0
    d_ldel <- d_ldel * delta_free
  }

  d_mu[!ok] <- 0; d_lsig[!ok] <- 0; d_eps[!ok] <- 0
  d_lsig <- d_lsig * sigma_free
  d_eps  <- d_eps  * epsilon_free

  grad <- c(
    -drop(crossprod(X_mu,      weights * d_mu)),
    -drop(crossprod(X_sigma,   weights * d_lsig)),
    -drop(crossprod(X_epsilon, weights * d_eps)),
    if (!is.null(X_delta)) -drop(crossprod(X_delta, weights * d_ldel)) else NULL
  )
  grad[!is.finite(grad)] <- 0
  grad
}

#' Predict parameters for a SHASH regression model
#' @param model An object of class \code{"cnormShash"}.
#' @param ages Numeric vector of ages.
#' @return Data frame with columns \code{age}, \code{mu}, \code{sigma},
#'   \code{epsilon}, \code{delta}.
#' @keywords internal
predictCoefficients_shash <- function(model, ages) {
  if (!isSHASH(model)) stop("Wrong object. Please provide object from class 'cnormShash'.")

  age_sd <- attr(model$result, "age_sd")
  ages_std <- if (is.finite(age_sd) && age_sd > 0) {
    (ages - attr(model$result, "age_mean")) / age_sd
  } else {
    rep(0, length(ages))
  }

  X_mu_new      <- .cnorm_poly_design(ages_std, model$mu_degree)
  X_sigma_new   <- .cnorm_poly_design(ages_std, model$sigma_degree)
  X_epsilon_new <- .cnorm_poly_design(ages_std, model$epsilon_degree)

  mu        <- drop(X_mu_new %*% model$mu_est)
  log_sigma <- pmin(pmax(drop(X_sigma_new %*% model$sigma_est), -10), 10)
  sigma     <- exp(log_sigma)
  epsilon   <- pmin(pmax(drop(X_epsilon_new %*% model$epsilon_est), -10), 10)

  if (!is.null(model$delta_degree)) {
    X_delta_new <- .cnorm_poly_design(ages_std, model$delta_degree)
    delta <- exp(pmin(pmax(drop(X_delta_new %*% model$delta_est), -2), 2))
  } else {
    delta <- rep(model$delta, length(ages))
  }

  data.frame(
    age = ages, mu = as.vector(mu), sigma = as.vector(sigma),
    epsilon = as.vector(epsilon), delta = as.vector(delta)
  )
}

#' Plot Sinh-Arcsinh Model with Data and Percentile Lines
#'
#' @param x A fitted model object of class \code{"cnormShash"}.
#' @param ... Additional arguments including \code{age}, \code{score},
#'   \code{weights}, \code{percentiles}, \code{points}. If \code{age} and
#'   \code{score} are omitted, stored training data are used.
#' @return A \code{ggplot} object.
#' @export
plot.cnormShash <- function(x, ...) {
  if (!isSHASH(x)) stop("Wrong object. Please provide object from class 'cnormShash'.")
  .cnorm_plot_parametric(
    model = x,
    args  = list(...),
    title = "Percentile Plot (Sinh-Arcsinh Model)",
    quantile_fn = function(pred_ages, q_probs) {
      preds <- predictCoefficients_shash(x, pred_ages)
      do.call(cbind, lapply(q_probs, function(p) {
        qshash(p, mu = preds$mu, sigma = preds$sigma,
               epsilon = preds$epsilon, delta = preds$delta)
      }))
    },
    discrete = FALSE
  )
}

#' Print method for Sinh-Arcsinh objects
#' @param x A \code{cnormShash} object.
#' @param ... Additional arguments (unused).
#' @export
print.cnormShash <- function(x, ...) {
  cat("Sinh-Arcsinh Regression Model for Continuous Norming\n")
  cat("====================================================\n\n")
  cat("Model Parameters:\n")
  cat("- Location (mu) polynomial degree:", x$mu_degree, "\n")
  cat("- Scale (sigma) polynomial degree:", x$sigma_degree, "\n")
  cat("- Skewness (epsilon) polynomial degree:", x$epsilon_degree, "\n")
  if (!is.null(x$delta_degree)) {
    cat("- Tail weight (delta): Polynomial degree", x$delta_degree, "\n")
  } else {
    cat("- Tail weight (delta): Fixed at", x$delta, "\n")
  }
  if (isTRUE(attr(x$result, "descend"))) {
    cat("- Direction: Descending (lower raw scores = higher norm scores)\n")
  }
  cat("\n")
  cat("Sample size:", attr(x$result, "N"), "\n")
  cat("Age range:", attr(x$result, "ageMin"), "to", attr(x$result, "ageMax"), "\n")
  cat("Score range:", attr(x$result, "min"), "to", attr(x$result, "max"), "\n\n")
  cat("Optimization:\n")
  cat("- Convergence:", ifelse(x$result$convergence == 0, "Successful", "Failed"), "\n")
  cat("- Log-likelihood:", -x$result$value, "\n")
  cat("- AIC:", 2 * length(x$result$par) + 2 * x$result$value, "\n")
  invisible(x)
}

#' Automatic model selection for Sinh-Arcsinh continuous norming via BIC
#'
#' Selects polynomial degrees for \eqn{\mu}, \eqn{\sigma}, \eqn{\epsilon}, and
#' \eqn{\delta} in \code{\link{cnorm.shash}} by minimizing BIC over the grid.
#' Matching \code{\link{autoselect.cmp}}, a degree of \code{-1} for \eqn{\delta}
#' fits a fixed-\code{delta} model (\code{delta_degree = NULL}), while \code{0}
#' estimates a constant \eqn{\delta} across age (\code{delta_degree = 0}).
#'
#' @param age,score Numeric vectors of predictor and response values.
#' @param weights Optional numeric vector of observation weights.
#' @param max_mu,max_sigma,max_epsilon,max_delta Maximum polynomial degrees
#'   (defaults: 4, 3, 3, 1).
#' @param min_mu,min_sigma,min_epsilon Minimum polynomial degrees
#'   (defaults: 1, 1, 1; \code{min_sigma} and \code{min_epsilon} may be \code{0}).
#' @param min_delta Minimum degree for \eqn{\log(\delta)} (\code{-1} = fixed
#'   \code{delta}, \code{0} = constant estimated \code{delta}; default \code{-1}).
#' @param delta Fixed \eqn{\delta} value when \code{delta} degree is \code{-1}
#'   (default 1).
#' @param control Optional control list passed to \code{\link[stats]{optim}}.
#' @param scale Norm scale (default \code{"T"}).
#' @param parallel Logical; attempt parallel execution (default \code{TRUE}).
#' @param n_cores Optional number of cores (defaults to logical cores minus one).
#' @param plot Logical; plot the selected model (default \code{TRUE}).
#' @param verbose Logical; print progress (default \code{TRUE}).
#' @param descend Logical; descending raw-score scale (default \code{FALSE}).
#' @return Selected \code{cnormShash} model with \code{$selection} metadata.
#' @seealso \code{\link{cnorm.shash}}, \code{\link{autoselect.betabinomial}},
#'   \code{\link{autoselect.cmp}}
#' @export
autoselect.shash <- function(age,
                             score,
                             weights      = NULL,
                             max_mu       = 4,
                             max_sigma    = 3,
                             max_epsilon  = 3,
                             max_delta    = 1,
                             min_mu       = 1,
                             min_sigma    = 1,
                             min_epsilon  = 1,
                             min_delta    = -1,
                             delta        = 1,
                             control      = NULL,
                             scale        = "T",
                             parallel     = TRUE,
                             n_cores      = NULL,
                             plot         = TRUE,
                             verbose      = TRUE,
                             descend      = FALSE) {
  if (!is.numeric(age) || !is.numeric(score))
    stop("'age' and 'score' must be numeric vectors.")
  if (length(age) != length(score))
    stop("Length of 'age' and 'score' must be the same.")
  if (!is.null(weights) && (!is.numeric(weights) || length(weights) != length(age)))
    stop("'weights' must be a numeric vector with the same length as 'age' and 'score'.")
  degs <- c(min_mu, max_mu, min_sigma, max_sigma, min_epsilon, max_epsilon, min_delta, max_delta)
  if (!all(is.finite(degs)) || any(degs != round(degs)))
    stop("The degree limits must be finite integers.")
  if (max_mu      < min_mu)      stop("'max_mu' must be >= 'min_mu'.")
  if (max_sigma   < min_sigma)   stop("'max_sigma' must be >= 'min_sigma'.")
  if (max_epsilon < min_epsilon) stop("'max_epsilon' must be >= 'min_epsilon'.")
  if (max_delta   < min_delta)   stop("'max_delta' must be >= 'min_delta'.")
  if (min_mu < 1) stop("Minimum degree for mu must be >= 1.")
  if (min_sigma < 0 || min_epsilon < 0)
    stop("Minimum degrees for sigma and epsilon must be >= 0.")
  if (min_delta < -1)
    stop("'min_delta' must be >= -1 (-1 means fixed delta, 0 means constant estimated delta).")
  if (!is.numeric(delta) || length(delta) != 1L || !is.finite(delta) || delta <= 0)
    stop("'delta' must be > 0.")

  # Remove observations with non-positive weights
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

  grid <- expand.grid(
    mu = min_mu:max_mu, sigma = min_sigma:max_sigma,
    epsilon = min_epsilon:max_epsilon, delta = min_delta:max_delta,
    KEEP.OUT.ATTRS = FALSE
  )
  pairs <- lapply(seq_len(nrow(grid)), function(i) {
    c(grid$mu[i], grid$sigma[i], grid$epsilon[i], grid$delta[i])
  })

  if (verbose) {
    cat(sprintf(
      "Search grid: %d candidate models (mu %d:%d, sigma %d:%d, epsilon %d:%d, delta %d:%d).\n",
      length(pairs), min_mu, max_mu, min_sigma, max_sigma,
      min_epsilon, max_epsilon, min_delta, max_delta
    ))
    utils::flush.console()
  }

  fmt_delta <- function(d) if (d < 0L) "fixed" else as.character(d)

  fit_worker <- function(p) {
    cnorm_fn <- if (exists("cnorm.shash", mode = "function")) get("cnorm.shash", mode = "function")
    else get("cnorm.shash", envir = asNamespace("cNORM"))
    diag_fn  <- if (exists("diagnostics.shash", mode = "function")) get("diagnostics.shash", mode = "function")
    else get("diagnostics.shash", envir = asNamespace("cNORM"))

    dd <- if (p[4L] < 0L) NULL else p[4L]
    tryCatch({
      m <- suppressMessages(suppressWarnings(
        cnorm_fn(
          age = age, score = score, weights = weights,
          mu_degree = p[1L], sigma_degree = p[2L],
          epsilon_degree = p[3L], delta_degree = dd, delta = delta,
          control = control, scale = scale, plot = FALSE, descend = descend
        )
      ))
      d <- diag_fn(m)
      list(mu = p[1L], sigma = p[2L], epsilon = p[3L], delta = p[4L],
           model = m,
           BIC = if (is.finite(d$BIC)) d$BIC else Inf,
           AIC = d$AIC, logLik = d$log_likelihood,
           converged = isTRUE(d$converged),
           at_bound  = isTRUE(m$at_bound),
           status = if (!is.finite(d$BIC)) "error"
           else if (!isTRUE(d$converged)) "not_converged" else "ok",
           message = NA_character_)
    }, error = function(e) {
      list(mu = p[1L], sigma = p[2L], epsilon = p[3L], delta = p[4L],
           model = NULL, BIC = Inf, AIC = NA_real_, logLik = NA_real_,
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
    cat(sprintf("  mu=%d, sigma=%d, epsilon=%d, delta=%s : BIC = %s%s\n",
                r$mu, r$sigma, r$epsilon, fmt_delta(r$delta),
                formatC(r$BIC, digits = 3, format = "f"), tag))
    utils::flush.console()
  }

  all_res <- .cnorm_grid_search(
    pairs       = pairs,
    fit_worker  = fit_worker,
    report_fn   = report_fn,
    check_fns   = c("cnorm.shash", "diagnostics.shash"),
    export_vars = c("age", "score", "weights", "delta", "control", "scale", "descend"),
    export_env  = environment(),
    parallel    = parallel,
    n_cores     = n_cores,
    verbose     = verbose
  )

  bics     <- vapply(all_res, `[[`, numeric(1), "BIC")
  status   <- vapply(all_res, `[[`, character(1), "status")
  at_bound <- vapply(all_res, function(r) isTRUE(r$at_bound), logical(1))

  if (all(!is.finite(bics))) {
    stop("Selection failed: no model produced a finite BIC.")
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
  current <- all_res[[pool[which.min(bics[pool])]]]

  evaluated <- do.call(rbind, lapply(all_res, function(r) {
    data.frame(mu = r$mu, sigma = r$sigma, epsilon = r$epsilon, delta = r$delta,
               BIC = r$BIC, AIC = r$AIC, logLik = r$logLik,
               converged = r$converged, at_bound = r$at_bound,
               status = r$status, message = r$message,
               stringsAsFactors = FALSE)
  }))
  evaluated <- evaluated[order(evaluated$BIC), , drop = FALSE]
  rownames(evaluated) <- NULL

  if (verbose) {
    cat(sprintf("\nSelected model: mu=%d, sigma=%d, epsilon=%d, delta=%s (BIC = %.3f)\n",
                current$mu, current$sigma, current$epsilon,
                fmt_delta(current$delta), current$BIC))
  }

  final_model <- current$model
  final_model$selection <- list(
    evaluated = evaluated,
    selected  = list(
      mu_degree      = current$mu,
      sigma_degree   = current$sigma,
      epsilon_degree = current$epsilon,
      delta_degree   = if (current$delta < 0L) NULL else current$delta,
      delta          = delta,
      BIC            = current$BIC
    )
  )

  if (plot) print(plot(final_model, age = age, score = score, weights = weights))
  final_model
}


#' Calculate Norm Tables for Sinh-Arcsinh Distribution
#'
#' Generates norm tables for specific ages based on a fitted \code{cnormShash} model.
#'
#' @param model Fitted model object of class \code{"cnormShash"} (also accepts
#'   reversed order \code{(ages, model)}).
#' @param ages Numeric vector of age points.
#' @param start Minimum raw score (defaults to observed minimum).
#' @param end Maximum raw score (defaults to observed maximum).
#' @param step Step size between consecutive raw scores (default 1).
#' @param CI Confidence coefficient (0-1, default 0.9).
#' @param reliability Optional reliability coefficient (0-1) for Kelley CIs.
#' @param range Maximum absolute z score in the norm table (default 3;
#'   \code{NULL} or \code{Inf} disables clipping).
#' @param minRaw,maxRaw Optional aliases for \code{start} and \code{end}.
#' @return Named list of data frames (one per age).
#' @export
normTable.shash <- function(model,
                            ages,
                            start = NULL,
                            end = NULL,
                            step = 1,
                            CI = .9,
                            reliability = NULL,
                            range = 3,
                            minRaw = NULL,
                            maxRaw = NULL) {
  if (is.numeric(model) && isSHASH(ages)) {
    tmp <- model; model <- ages; ages <- tmp
  }
  if (!isSHASH(model)) stop("Wrong object. Please provide object from class 'cnormShash'.")
  if (is.null(range)) range <- Inf
  if (!is.numeric(range) || length(range) != 1L || is.na(range) || range <= 0) {
    stop("'range' must be a single positive number (or Inf).")
  }
  if (is.null(start) && !is.null(minRaw)) start <- minRaw
  if (is.null(end)   && !is.null(maxRaw)) end   <- maxRaw
  if (is.null(start)) start <- attr(model$result, "min")
  if (is.null(end))   end   <- attr(model$result, "max")
  if (is.null(step))  step  <- 1
  if (start >= end)   stop("Start value must be less than end value.")
  if (step <= 0)      stop("Step size must be positive.")

  ci_info <- .cnorm_ci_setup(CI = CI, reliability = reliability)
  predictions <- predictCoefficients_shash(model, ages)
  x <- seq(from = start, to = end, by = step)

  mScale  <- attr(model$result, "scaleMean")
  sdScale <- attr(model$result, "scaleSD")
  descend <- isTRUE(attr(model$result, "descend"))

  result <- vector("list", length(ages))
  for (k in seq_along(ages)) {
    mu_k  <- predictions$mu[k]
    sig_k <- predictions$sigma[k]
    eps_k <- predictions$epsilon[k]
    del_k <- predictions$delta[k]

    Px   <- dshash(x, mu = mu_k, sigma = sig_k, epsilon = eps_k, delta = del_k) * step
    cum  <- pshash(x, mu = mu_k, sigma = sig_k, epsilon = eps_k, delta = del_k)
    perc <- if (descend) {
      pshash(x, mu = mu_k, sigma = sig_k, epsilon = eps_k, delta = del_k, lower.tail = FALSE)
    } else {
      cum
    }
    z    <- stats::qnorm(pmin(pmax(perc, 1e-12), 1 - 1e-12))
    z    <- pmin(pmax(z, -range), range)
    norm <- if (!is.na(mScale) && !is.na(sdScale)) mScale + sdScale * z else rep(NA_real_, length(z))

    df <- data.frame(
      x = x, Px = Px, Pcum = cum,
      Percentile = perc * 100, z = z, norm = norm
    )
    result[[k]] <- .cnorm_add_ci(df, z, mScale, sdScale, ci_info)
  }

  names(result) <- as.character(ages)
  result
}

#' Summarize a Sinh-Arcsinh Continuous Norming Model
#'
#' @param object An object of class \code{"cnormShash"}.
#' @param ... Optional \code{age}, \code{score}, \code{weights} for manifest fit metrics.
#' @return Invisibly returns the diagnostics list.
#' @seealso \code{\link{cnorm.shash}}, \code{\link{diagnostics.shash}}
#' @export
summary.cnormShash <- function(object, ...) {
  args <- list(...)
  age     <- if ("age"     %in% names(args)) args$age     else if (length(args) >= 1L) args[[1L]] else NULL
  score   <- if ("score"   %in% names(args)) args$score   else if (length(args) >= 2L) args[[2L]] else NULL
  weights <- if ("weights" %in% names(args)) args$weights else if (length(args) >= 3L) args[[3L]] else NULL

  diag <- diagnostics.shash(object, age, score, weights)

  cat("Sinh-Arcsinh Continuous Norming Model\n")
  cat("-------------------------------------\n")
  cat("Polynomial degrees:\n")
  cat("  Location (mu):", diag$mu_degree, "\n")
  cat("  Scale (sigma):", diag$sigma_degree, "\n")
  cat("  Skewness (epsilon):", diag$epsilon_degree, "\n")
  if (!is.null(diag$delta_degree)) {
    cat("  Tail weight (delta):", diag$delta_degree, "\n")
  } else {
    cat("  Tail weight (delta): Fixed at", diag$delta, "\n")
  }
  if (isTRUE(attr(object$result, "descend"))) {
    cat("  Direction: Descending\n")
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
  cat("  Max |gradient|:", format(diag$max_abs_gradient, digits = 3), "\n")
  cat("  Hessian condition number:", format(diag$hessian_cond, digits = 3), "\n")
  cat("  Message:", diag$message, "\n\n")

  print_block <- function(label, prefix, est, se, zv, pv) {
    cat(label, "\n", sep = "")
    tbl <- data.frame(
      Estimate = est, `Std. Error` = se, `z value` = zv, `Pr(>|z|)` = pv,
      check.names = FALSE
    )
    rownames(tbl) <- paste0(prefix, seq_along(est) - 1L)
    print(tbl, digits = 4)
  }

  cat("Parameter Estimates:\n")
  print_block("Location (mu) parameters:", "mu_",
              diag$mu_estimates, diag$mu_se, diag$mu_z_values, diag$mu_p_values)
  cat("\n")
  print_block("Scale (sigma) parameters:", "log(sigma)_",
              diag$sigma_estimates, diag$sigma_se, diag$sigma_z_values, diag$sigma_p_values)
  cat("\n")
  print_block("Skewness (epsilon) parameters:", "epsilon_",
              diag$epsilon_estimates, diag$epsilon_se, diag$epsilon_z_values, diag$epsilon_p_values)
  if (!is.null(diag$delta_estimates)) {
    cat("\n")
    print_block("Tail weight (delta) parameters:", "log(delta)_",
                diag$delta_estimates, diag$delta_se, diag$delta_z_values, diag$delta_p_values)
  }

  invisible(diag)
}

#' Diagnostic Statistics for Sinh-Arcsinh Continuous Norming Model
#'
#' @param object An object of class \code{"cnormShash"}.
#' @param age Optional numeric vector of ages.
#' @param score Optional numeric vector of raw scores.
#' @param weights Optional numeric vector of observation weights.
#' @return List of diagnostic statistics.
#' @export
diagnostics.shash <- function(object, age = NULL, score = NULL, weights = NULL) {
  if (!isSHASH(object)) stop("Wrong object. Please provide object from class 'cnormShash'.")

  n_obs          <- attr(object$result, "N")
  n_params       <- length(object$result$par)
  log_likelihood <- -object$result$value
  AIC            <- 2 * n_params - 2 * log_likelihood
  BIC            <- n_params * log(n_obs) - 2 * log_likelihood

  mu_estimates      <- object$mu_est
  sigma_estimates   <- object$sigma_est
  epsilon_estimates <- object$epsilon_est
  delta_estimates   <- object$delta_est

  n_mu  <- length(mu_estimates)
  n_sig <- length(sigma_estimates)
  n_eps <- length(epsilon_estimates)
  n_del <- length(delta_estimates)

  se <- object$se
  if (is.null(se) || length(se) != n_mu + n_sig + n_eps + n_del) {
    se <- rep(NA_real_, n_mu + n_sig + n_eps + n_del)
  }
  mu_se      <- se[seq_len(n_mu)]
  sigma_se   <- se[n_mu + seq_len(n_sig)]
  epsilon_se <- se[n_mu + n_sig + seq_len(n_eps)]
  delta_se   <- if (n_del > 0L) se[n_mu + n_sig + n_eps + seq_len(n_del)] else NULL

  zfun <- function(est, s) ifelse(is.na(s) | s == 0, NA_real_, est / s)
  pfun <- function(z) ifelse(is.na(z), NA_real_, 2 * stats::pnorm(-abs(z)))

  mu_z_values      <- zfun(mu_estimates, mu_se)
  sigma_z_values   <- zfun(sigma_estimates, sigma_se)
  epsilon_z_values <- zfun(epsilon_estimates, epsilon_se)
  delta_z_values   <- if (n_del > 0L) zfun(delta_estimates, delta_se) else NULL

  mu_p_values      <- pfun(mu_z_values)
  sigma_p_values   <- pfun(sigma_z_values)
  epsilon_p_values <- pfun(epsilon_z_values)
  delta_p_values   <- if (n_del > 0L) pfun(delta_z_values) else NULL

  converged     <- object$result$convergence == 0
  n_evaluations <- object$result$counts["function"]
  message <- switch(
    as.character(object$result$convergence),
    "0"  = "Successful convergence",
    "1"  = "Maximum iterations reached",
    "10" = "Degeneracy in Nelder-Mead simplex",
    "51" = "Warning from L-BFGS-B",
    "52" = "Error from L-BFGS-B",
    paste("Convergence code:", object$result$convergence)
  )

  max_abs_gradient <- attr(object$result, "max_abs_gradient")
  if (is.null(max_abs_gradient) && is.numeric(object$result$gradient) && length(object$result$gradient) > 0L) {
    max_abs_gradient <- max(abs(object$result$gradient), na.rm = TRUE)
  }
  if (is.null(max_abs_gradient)) max_abs_gradient <- NA_real_
  hessian_cond <- attr(object$result, "hessian_cond") %||% NA_real_

  R2 <- NA_real_; rmse <- NA_real_; bias <- NA_real_; note <- NULL
  if (!is.null(age) && !is.null(score)) {
    mf   <- .cnorm_manifest_fit(object, age, score, weights)
    R2   <- mf$R2; rmse <- mf$rmse; bias <- mf$bias
  } else {
    note <- "No age and raw scores provided. Cannot calculate R2, RMSE, and bias."
  }

  list(
    mu_degree = object$mu_degree, sigma_degree = object$sigma_degree,
    epsilon_degree = object$epsilon_degree, delta = object$delta,
    delta_degree = object$delta_degree, n_obs = n_obs, n_params = n_params,
    log_likelihood = log_likelihood, AIC = AIC, BIC = BIC,
    R2 = R2, rmse = rmse, bias = bias,
    mu_estimates = mu_estimates, sigma_estimates = sigma_estimates,
    epsilon_estimates = epsilon_estimates, delta_estimates = delta_estimates,
    mu_se = mu_se, sigma_se = sigma_se, epsilon_se = epsilon_se, delta_se = delta_se,
    mu_z_values = mu_z_values, sigma_z_values = sigma_z_values,
    epsilon_z_values = epsilon_z_values, delta_z_values = delta_z_values,
    mu_p_values = mu_p_values, sigma_p_values = sigma_p_values,
    epsilon_p_values = epsilon_p_values, delta_p_values = delta_p_values,
    converged = converged, n_evaluations = n_evaluations,
    max_gradient = max_abs_gradient, max_abs_gradient = max_abs_gradient,
    hessian_cond = hessian_cond, message = message, note = note
  )
}

#' Predict Norm Scores from Raw Scores (SHASH model)
#'
#' Calculates norm scores, z-scores, or percentile ranks from raw scores, age,
#' and a fitted \code{cnormShash} model. Supports \code{(age, score)},
#' \code{newdata}, or zero arguments (in-sample).
#'
#' @param object A fitted model object of class \code{"cnormShash"}.
#' @param ... Additional arguments: \code{age}, \code{score}, \code{newdata},
#'   \code{range} (default 3), and \code{type} (\code{"norm"}, \code{"z"},
#'   or \code{"percentile"}).
#' @return Numeric vector of norm scores, z-scores, or percentile ranks.
#' @export
#' @family predict
predict.cnormShash <- function(object, ...) {
  if (!isSHASH(object)) stop("Wrong object. Please provide object from class 'cnormShash'.")

  parsed <- .cnorm_extract_predict_args(object, list(...))
  age   <- parsed$age
  score <- parsed$score
  range <- parsed$range
  type  <- parsed$type

  if (is.null(age) || is.null(score)) stop("Both 'age' and 'score' must be provided (or supply 'newdata').")
  if (length(age) != length(score)) stop("The lengths of 'age' and 'score' must be the same.")
  if (is.null(range)) range <- Inf
  if (!is.numeric(range) || length(range) != 1L || is.na(range) || range <= 0) {
    stop("'range' must be a single positive number (or NULL / Inf).")
  }

  predictions <- predictCoefficients_shash(object, age)
  descend <- isTRUE(attr(object$result, "descend"))

  percentiles <- pshash(
    score,
    mu         = predictions$mu,
    sigma      = predictions$sigma,
    epsilon    = predictions$epsilon,
    delta      = predictions$delta,
    lower.tail = !descend
  )

  if (type == "percentile") return(percentiles * 100)

  percentiles_c <- pmin(pmax(percentiles, 1e-12), 1 - 1e-12)
  z_scores <- pmin(pmax(stats::qnorm(percentiles_c), -range), range)
  if (type == "z") return(z_scores)

  mScale  <- attr(object$result, "scaleMean")
  sdScale <- attr(object$result, "scaleSD")
  if (!is.na(mScale) && !is.na(sdScale)) mScale + sdScale * z_scores else percentiles * 100
}
