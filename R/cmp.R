# =============================================================================
# Conway-Maxwell-Poisson (CMP) regression for continuous norming of count data
# (e.g., speeded tests, error counts, symptom counts).
# =============================================================================

#' Admissible range of log(nu): nu in [exp(-3), exp(3)] = [0.05, 20.1].
#' The linear predictor of log(nu) is clamped to this range (cf. delta in shash).
#' The clamp acts on the predictor, not on individual coefficients.
#' @noRd
CMP_LOG_NU_RANGE <- c(-3, 3)

#' Fit a Conway-Maxwell-Poisson (CMP) Regression Model for Continuous Norming
#'
#' Fits a Conway-Maxwell-Poisson regression model (Conway & Maxwell, 1962;
#' Shmueli et al., 2005) for continuous norming of count data, e.g., speeded tests
#' where the raw score is the number of correctly processed items within a time
#' limit, or error/symptom counts (with \code{descend = TRUE}). Both the location
#' parameter \code{mu(age)} and the dispersion parameter \code{nu(age)} vary
#' smoothly as polynomial functions of age (log link). Unlike Poisson regression,
#' CMP models over-dispersion (\code{nu < 1}), equi-dispersion (\code{nu = 1},
#' Poisson), and under-dispersion (\code{nu > 1}).
#'
#' @section Parameterization:
#' The probability mass function is
#' \deqn{P(Y = y) = \frac{1}{Z(\mu, \nu)} \left(\frac{\mu^y}{y!}\right)^\nu, \quad
#'   Z(\mu, \nu) = \sum_{j=0}^{\infty} \left(\frac{\mu^j}{j!}\right)^\nu}
#' with classical rate \eqn{\lambda = \mu^\nu}. The regression model is
#' \deqn{\log \mu(a) = \sum_{k=0}^{K_\mu} \beta_k a^k, \qquad
#'       \log \nu(a) = \sum_{k=0}^{K_\nu} \gamma_k a^k}
#' in standardized age \code{a = (age - mean(age)) / sd(age)}.
#'
#' @section Right-truncated model:
#' If \code{max_score} is supplied, the CMP distribution is right-truncated to
#' \eqn{\{0, 1, \dots, M\}} with \eqn{M = \text{max\_score}}, so no probability
#' mass is assigned to impossible scores.
#'
#' @section Name collision:
#' \pkg{COMPoissonReg} also exports \code{dcmp}, \code{pcmp}, \code{qcmp}, and
#' \code{rcmp} using \code{(lambda, nu)}. Use \code{cNORM::dcmp()} explicitly if
#' both packages are attached.
#'
#' @param age Numeric vector of predictor values (typically age).
#' @param score Numeric vector of non-negative integer counts, same length as \code{age}.
#' @param weights Optional numeric vector of non-negative observation weights.
#' @param mu_degree Positive integer polynomial degree for \code{log(mu(age))} (default 3).
#' @param nu_degree Non-negative integer polynomial degree for \code{log(nu(age))}
#'   (default 2; \code{0} = constant estimated dispersion), or \code{NULL} to fix
#'   dispersion at \code{nu} (\code{nu = 1} yields Poisson regression).
#' @param nu Fixed dispersion (> 0, default 1), used when \code{nu_degree = NULL}.
#' @param control Optional control list passed to \code{\link[stats]{optim}}
#'   (defaults: \code{factr = 1e3}, \code{maxit = n_param * 200},
#'   \code{lmm = min(n_param, 20)}).
#' @param scale Norm scale: \code{"T"} (default), \code{"IQ"}, \code{"z"},
#'   \code{"percentile"}, or \code{c(M, SD)}.
#' @param max_terms Maximum number of series terms for \eqn{Z(\mu, \nu)}
#'   (default \code{max(2000, 20 * max(score))}).
#' @param tol Relative truncation tolerance for the series (default \code{1e-12}).
#' @param plot Logical; display diagnostic percentile plot (default \code{TRUE}).
#' @param max_score Optional positive integer ceiling for right-truncation
#'   (default \code{NULL}: unbounded counts).
#' @param start Optional list with numeric vectors \code{mu} and (optionally) \code{nu}
#'   for warm-starting the optimizer.
#' @param descend Logical; if \code{TRUE}, lower raw counts (e.g., error or symptom
#'   counts) receive higher norm scores. Default \code{FALSE}.
#'
#' @return An object of class \code{c("cnormCMP", "cnormFit")} containing
#'   \code{mu_est}, \code{nu_est}, \code{nu}, \code{se}, \code{mu_degree},
#'   \code{nu_degree}, \code{max_score}, \code{at_bound}, \code{descend},
#'   \code{vcov}, \code{data}, and \code{result}.
#'
#' @seealso \code{\link{cnorm}}, \code{\link{cnorm.shash}},
#'   \code{\link{autoselect.cmp}}, \code{\link{normTable.cmp}},
#'   \code{\link{dcmp}}, \code{\link{predictMoments}}
#'
#' @examples
#' \dontrun{
#' model <- cnorm.cmp(age = speed$age, score = speed$fluency)
#' summary(model, age = speed$age, score = speed$fluency)
#' AIC(model); BIC(model)
#' normTable.cmp(model, ages = c(8, 9), start = 0, end = 80)
#' }
#'
#' @author Wolfgang Lenhard
#' @references
#' Conway, R. W., & Maxwell, W. L. (1962). A queuing model with state dependent service rates.
#' \emph{Journal of Industrial Engineering}, 12, 132-136.
#'
#' Shmueli, G., Minka, T. P., Kadane, J. B., Borle, S., & Boatwright, P. (2005). A useful
#' distribution for fitting discrete data: revival of the Conway-Maxwell-Poisson distribution.
#' \emph{Journal of the Royal Statistical Society C}, 54(1), 127-142.
#'
#' Sellers, K. F., & Shmueli, G. (2010). A flexible regression model for count data.
#' \emph{The Annals of Applied Statistics}, 4(2), 943-961.
#'
#' Huang, A. (2017). Mean-parametrized Conway-Maxwell-Poisson regression models for dispersed
#' counts. \emph{Statistical Modelling}, 17(6), 359-380.
#'
#' @export
cnorm.cmp <- function(age,
                      score,
                      weights = NULL,
                      mu_degree = 3,
                      nu_degree = 2,
                      nu = 1,
                      control = NULL,
                      scale = "T",
                      max_terms = NULL,
                      tol = 1e-12,
                      plot = TRUE,
                      max_score = NULL,
                      start = NULL,
                      descend = FALSE) {
  # ---- Input validation -------------------------------------------------
  if (!is.numeric(age) || !is.numeric(score)) {
    stop("'age' and 'score' must be numeric vectors.")
  }
  if (length(age) != length(score)) {
    stop("Length of 'age' and 'score' must be the same.")
  }
  if (!is.null(weights)) {
    if (!is.numeric(weights)) stop("'weights' must be a numeric vector.")
    if (length(weights) != length(age)) {
      stop("Length of 'weights' must match length of 'age' and 'score'.")
    }
  }
  if (!is.numeric(mu_degree) || length(mu_degree) != 1L || !is.finite(mu_degree) ||
      mu_degree < 1 || mu_degree != round(mu_degree)) {
    stop("'mu_degree' must be a positive integer.")
  }
  if (!is.null(nu_degree) &&
      (!is.numeric(nu_degree) || length(nu_degree) != 1L || !is.finite(nu_degree) ||
       nu_degree < 0 || nu_degree != round(nu_degree))) {
    stop("'nu_degree' must be NULL (fixed nu) or a non-negative integer (0 = constant nu).")
  }
  if (!is.numeric(nu) || length(nu) != 1L || !is.finite(nu) || nu <= 0) {
    stop("'nu' must be a single positive number.")
  }
  if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol <= 0 || tol >= 1) {
    stop("'tol' must be a single number in (0, 1).")
  }

  max_score <- cmp_check_max_score(max_score)

  if (!is.null(start) && !is.list(start)) {
    stop("'start' must be NULL or a list with elements 'mu' and (optionally) 'nu'.")
  }

  sc <- .cnorm_resolve_scale(scale)
  scaleM  <- sc$M
  scaleSD <- sc$SD

  # Prepare vectors
  vectors_to_check <- list(age = age, score = score)
  if (!is.null(weights)) vectors_to_check$weights <- weights

  needs_filtering <- any(vapply(vectors_to_check, function(x) any(!is.finite(x)), logical(1)))
  if (needs_filtering) {
    message("Vector(s) contained non-finite values (NA, NaN, Inf). These cases will be removed.")
    tmp <- do.call(filter_complete, vectors_to_check)
    age   <- tmp[[1L]]
    score <- tmp[[2L]]
    if (!is.null(weights)) weights <- tmp[[3L]]
  }

  # The CMP model is a model for counts
  if (any(score < 0)) {
    stop("'score' contains negative values. The CMP model requires non-negative integer counts.")
  }
  if (any(abs(score - round(score)) > 1e-8)) {
    stop("'score' contains non-integer values. The CMP model requires integer counts. ",
         "For continuous raw scores, consider cnorm.shash().")
  }
  score <- round(score)

  if (!is.null(weights)) {
    if (any(weights < 0)) stop("'weights' must be non-negative.")
    if (sum(weights) <= 0) stop("'weights' must have a positive sum.")
  }

  if (is.null(max_score)) {
    message("'max_score' not set. Assuming positively unbounded (open-ended) range of score values. Please set 'max_score' if there is an upper limit.")
  }
  if (!is.null(max_score) && any(score > max_score)) {
    stop("'score' contains values above 'max_score' (maximum observed: ", max(score),
         ", max_score: ", max_score, ").")
  }

  # Guard against degenerate input (zero/undefined variance)
  if (length(score) < 2L || !is.finite(stats::sd(score)) || stats::sd(score) <= 0) {
    stop("'score' has zero or undefined variance. The model cannot be fitted.")
  }
  age_sd <- stats::sd(age)
  if (!is.finite(age_sd) || age_sd <= 0) {
    stop("'age' has zero or undefined variance. The model cannot be fitted.")
  }
  k_max <- max(mu_degree, if (is.null(nu_degree)) 0 else nu_degree)
  if (length(unique(age)) <= k_max) {
    stop("Too few distinct age values (", length(unique(age)), ") for a polynomial of degree ",
         k_max, ". Reduce 'mu_degree' / 'nu_degree'.")
  }

  if (is.null(max_terms)) {
    max_terms <- max(2000L, as.integer(ceiling(20 * max(score))))
  }

  # ---- Standardize age ----------------------------------------------------
  age_mean <- mean(age)
  age_std  <- (age - age_mean) / age_sd

  # ---- Design matrices in an orthogonalized (QR) basis --------------------
  X_mu <- cmp_design(age_std, mu_degree)
  b_mu <- cmp_basis(X_mu)
  Z_mu <- b_mu$Z
  if (!is.null(nu_degree)) {
    X_nu <- cmp_design(age_std, nu_degree)
    b_nu <- cmp_basis(X_nu)
    Z_nu <- b_nu$Z
    use_varying_nu <- TRUE
  } else {
    b_nu <- NULL
    Z_nu <- NULL
    use_varying_nu <- FALSE
  }
  fixed_nu <- if (use_varying_nu) NULL else nu
  n_mu <- ncol(Z_mu)

  # ---- Starting values ----------------------------------------------------
  initial_params <- cmp_start_values(Z_mu, Z_nu, score, weights)
  n_param <- length(initial_params)

  starts <- list()
  if (!is.null(start)) {
    s <- initial_params
    if (!is.null(start$mu)) {
      s[seq_len(n_mu)] <- drop(b_mu$T %*% cmp_pad(start$mu, n_mu))
    }
    if (use_varying_nu && !is.null(start$nu)) {
      s[n_mu + seq_len(ncol(Z_nu))] <- drop(b_nu$T %*% cmp_pad(start$nu, ncol(Z_nu)))
    }
    if (all(is.finite(s))) starts[[length(starts) + 1L]] <- s
  }
  starts[[length(starts) + 1L]] <- initial_params

  conservative <- initial_params
  conservative[seq_len(n_mu)] <- c(log(max(stats::median(score), 0.5)), rep(0, n_mu - 1L))
  if (use_varying_nu) conservative[n_mu + seq_len(ncol(Z_nu))] <- 0
  starts[[length(starts) + 1L]] <- conservative

  control_defaults <- list(factr = 1e3, maxit = n_param * 200L, lmm = min(n_param, 20L))
  control <- if (is.null(control)) control_defaults else utils::modifyList(control_defaults, control)

  obj <- cmp_make_objective(Z_mu, Z_nu, score, weights, fixed_nu, tol, max_terms, max_score)

  run_optim <- function(par0, ctrl) {
    tryCatch(
      stats::optim(par0, obj$fn, gr = obj$gr, method = "L-BFGS-B", hessian = TRUE, control = ctrl),
      error = function(e) NULL
    )
  }
  invalid <- function(r) is.null(r) || !is.finite(r$value) || r$value >= 1e9

  result <- NULL
  for (i in seq_along(starts)) {
    ctrl <- control
    if (i > 1L && i == length(starts)) {
      ctrl$factr <- if (is.null(ctrl$factr)) 1e4 else ctrl$factr * 10
      ctrl$maxit <- if (is.null(ctrl$maxit)) 1000L else ctrl$maxit * 2L
    }
    result <- run_optim(starts[[i]], ctrl)
    if (!invalid(result)) break
    if (i < length(starts)) {
      message("Optimization attempt ", i, " failed. Trying with different starting values...")
    }
  }

  if (invalid(result)) {
    stop("Optimization failed: the CMP likelihood could not be evaluated. ",
         "Try reducing the polynomial degrees, fixing nu (nu_degree = NULL) or increasing 'max_terms'.")
  }

  if (result$convergence != 0) {
    warning(
      "Optimization did not converge (code: ", result$convergence,
      "). Consider adjusting control parameters or degrees of the polynomials. Check percentile curves for plausibility."
    )
  }

  # ---- Back-transform coefficients & covariance to raw polynomial scale ---
  bases   <- if (use_varying_nu) list(mu = b_mu, nu = b_nu) else list(mu = b_mu)
  p_names <- c(
    paste0("log(mu)_", 0:mu_degree),
    if (use_varying_nu) paste0("log(nu)_", 0:nu_degree) else NULL
  )
  bt <- .cnorm_qr_backtransform(
    par_Z       = result$par,
    hessian_Z   = result$hessian,
    bases       = bases,
    param_names = p_names
  )
  result$hessian <- bt$hessian_Z
  mu_est   <- bt$est$mu
  nu_est   <- if (use_varying_nu) bt$est$nu else NULL
  se       <- bt$se
  vcov_raw <- bt$vcov

  # ---- Admissible range of nu: check the predictor at observed ages -------
  nu_at_bound <- FALSE
  if (use_varying_nu) {
    nu_Z <- result$par[n_mu + seq_len(ncol(Z_nu))]
    eta_nu_obs <- drop(Z_nu %*% nu_Z)
    nu_at_bound <- any(eta_nu_obs <= CMP_LOG_NU_RANGE[1L] + 1e-6 |
                         eta_nu_obs >= CMP_LOG_NU_RANGE[2L] - 1e-6)
    if (nu_at_bound) {
      warning(
        "The predictor of log(nu) reached the admissible range [",
        round(exp(CMP_LOG_NU_RANGE[1L]), 2), ", ", round(exp(CMP_LOG_NU_RANGE[2L]), 1),
        "] at observed ages. The likelihood is flat there; standard errors and Wald tests ",
        "are not valid. Consider reducing the degree of the dispersion polynomial."
      )
    }
  }

  # ---- Store attributes ---------------------------------------------------
  grad_final <- tryCatch(obj$gr(result$par), error = function(e) NA_real_)
  attr(result, "age_mean")         <- age_mean
  attr(result, "age_sd")           <- age_sd
  attr(result, "ageMin")           <- min(age)
  attr(result, "ageMax")           <- max(age)
  attr(result, "score_mean")       <- mean(score)
  attr(result, "score_sd")         <- stats::sd(score)
  attr(result, "max")              <- max(score)
  attr(result, "min")              <- min(score)
  attr(result, "N")                <- length(score)
  attr(result, "scaleMean")        <- scaleM
  attr(result, "scaleSD")          <- scaleSD
  attr(result, "nu")               <- nu
  attr(result, "max_terms")        <- max_terms
  attr(result, "tol")              <- tol
  attr(result, "max_score")        <- max_score
  attr(result, "weighted")         <- !is.null(weights)
  attr(result, "descend")          <- isTRUE(descend)
  attr(result, "max_abs_gradient") <- if (all(is.na(grad_final))) NA_real_ else max(abs(grad_final), na.rm = TRUE)
  attr(result, "hessian_cond")     <- bt$hessian_cond

  fit_data <- data.frame(age = age, score = score)
  if (!is.null(weights)) fit_data$weights <- weights

  model <- list(
    mu_est    = mu_est,
    nu_est    = nu_est,
    nu        = nu,
    se        = se,
    mu_degree = mu_degree,
    nu_degree = nu_degree,
    max_score = max_score,
    at_bound  = nu_at_bound,
    descend   = isTRUE(descend),
    vcov      = vcov_raw,
    data      = fit_data,
    result    = result
  )
  class(model) <- c("cnormCMP", "cnormFit")

  if (plot) {
    print(plot.cnormCMP(model, age, score, weights = weights))
  }
  model
}


#' Conway-Maxwell-Poisson (CMP) Distribution
#'
#' Probability mass function, distribution function, quantile function and random
#' generation for the Conway-Maxwell-Poisson distribution in the (mu, nu)
#' parameterization used by \code{\link{cnorm.cmp}}:
#' \deqn{P(Y = y) \propto (\mu^y / y!)^\nu .}
#' For \code{nu = 1}, the distribution is the Poisson distribution with mean \code{mu}.
#'
#' @name cmp
#' @aliases dcmp pcmp qcmp rcmp
#'
#' @param x,q Vector of quantiles (non-negative integers for \code{dcmp}).
#' @param p Vector of probabilities.
#' @param n Number of observations.
#' @param mu Location parameter (> 0, default 1).
#' @param nu Dispersion parameter (> 0, default 1). \code{nu < 1}: over-dispersion;
#'   \code{nu > 1}: under-dispersion.
#' @param log,log.p Logical; if TRUE, probabilities are given as log(p).
#' @param lower.tail Logical; if TRUE (default), P[X <= x], otherwise P[X > x].
#' @param max_score Optional ceiling \eqn{M} for right-truncation (default \code{Inf}).
#'
#' @return \code{dcmp} gives the mass, \code{pcmp} the distribution function,
#'   \code{qcmp} the quantile function, and \code{rcmp} generates random deviates.
#'
#' @references
#' Shmueli, G., Minka, T. P., Kadane, J. B., Borle, S., & Boatwright, P. (2005). A useful
#' distribution for fitting discrete data: revival of the Conway-Maxwell-Poisson distribution.
#' \emph{Journal of the Royal Statistical Society C}, 54(1), 127-142.
#'
#' @export
#' @rdname cmp
dcmp <- function(x, mu = 1, nu = 1, log = FALSE, max_score = Inf) {
  if (length(x) == 0L || length(mu) == 0L || length(nu) == 0L)
    return(numeric(0))
  ms <- cmp_check_max_score(max_score)
  n <- max(length(x), length(mu), length(nu))
  x <- rep_len(x, n)
  mu <- rep_len(mu, n)
  nu <- rep_len(nu, n)

  out <- rep(NA_real_, n)
  bad <- is.na(x) | is.na(mu) | is.na(nu)
  nan <- !bad & (mu < 0 | nu <= 0)
  zero <- !bad & !nan & mu == 0
  calc <- !bad & !nan & mu > 0
  out[nan] <- NaN

  if (any(zero)) {
    out[zero] <- as.numeric(x[zero] == 0)
    if (log) out[zero] <- ifelse(x[zero] == 0, 0, -Inf)
  }

  if (any(calc)) {
    xc <- x[calc]
    eta <- base::log(mu[calc])
    nuc <- nu[calc]
    mom <- cmp_engine(eta, nuc, max_terms = cmp_max_terms(mu[calc]), max_score = ms)
    ld <- nuc * (xc * eta - lgamma(xc + 1)) - mom$logZ
    nonint <- abs(xc - round(xc)) > 1e-7 * pmax(1, abs(xc))
    if (any(nonint)) warning("non-integer x in dcmp")
    ld[nonint | xc < 0] <- -Inf
    if (!is.null(ms)) ld[xc > ms] <- -Inf
    if (any(!mom$ok)) {
      warning("CMP series did not converge for some parameter combinations; NaN produced.")
      ld[!mom$ok] <- NaN
    }
    out[calc] <- if (log) ld else exp(ld)
  }
  out
}

#' @export
#' @rdname cmp
pcmp <- function(q, mu = 1, nu = 1, lower.tail = TRUE, log.p = FALSE, max_score = Inf) {
  if (length(q) == 0L || length(mu) == 0L || length(nu) == 0L)
    return(numeric(0))
  ms <- cmp_check_max_score(max_score)
  n <- max(length(q), length(mu), length(nu))
  q <- rep_len(q, n)
  mu <- rep_len(mu, n)
  nu <- rep_len(nu, n)

  out <- rep(NA_real_, n)
  bad <- is.na(q) | is.na(mu) | is.na(nu)
  nan <- !bad & (mu < 0 | nu <= 0)
  zero <- !bad & !nan & mu == 0
  calc <- !bad & !nan & mu > 0
  out[nan] <- NaN

  if (any(zero)) {
    p0 <- as.numeric(q[zero] >= 0)
    out[zero] <- if (lower.tail) p0 else 1 - p0
  }

  if (any(calc)) {
    mom <- cmp_engine(base::log(mu[calc]), nu[calc], q = floor(q[calc]),
                      max_terms = cmp_max_terms(mu[calc]), max_score = ms)
    pr <- if (lower.tail) mom$lower else mom$upper
    if (any(!mom$ok)) {
      warning("CMP series did not converge for some parameter combinations; NaN produced.")
      pr[!mom$ok] <- NaN
    }
    out[calc] <- pr
  }

  if (log.p) base::log(out) else out
}

#' @export
#' @rdname cmp
qcmp <- function(p, mu = 1, nu = 1, lower.tail = TRUE, log.p = FALSE, max_score = Inf) {
  if (length(p) == 0L || length(mu) == 0L || length(nu) == 0L)
    return(numeric(0))
  ms <- cmp_check_max_score(max_score)
  if (log.p) p <- exp(p)
  if (!lower.tail) p <- 1 - p
  n <- max(length(p), length(mu), length(nu))
  p <- rep_len(p, n)
  mu <- rep_len(mu, n)
  nu <- rep_len(nu, n)

  out <- rep(NA_real_, n)
  bad <- is.na(p) | is.na(mu) | is.na(nu)
  nan <- !bad & (mu < 0 | nu <= 0 | p < 0 | p > 1)
  out[nan] <- NaN

  ok_in <- !bad & !nan
  out[ok_in & (mu == 0 | p == 0)] <- 0
  out[ok_in & mu > 0 & p == 1] <- if (is.null(ms)) Inf else ms

  calc <- ok_in & mu > 0 & p > 0 & p < 1
  if (any(calc)) {
    out[calc] <- cmp_quantile(p[calc], mu[calc], nu[calc], max_score = ms)
  }
  out
}

#' @export
#' @rdname cmp
rcmp <- function(n, mu = 1, nu = 1, max_score = Inf) {
  if (length(n) > 1L) n <- length(n)
  if (n == 0L) return(numeric(0))
  u <- stats::runif(n)
  qcmp(u, mu = rep_len(mu, n), nu = rep_len(nu, n), max_score = max_score)
}


# -----------------------------------------------------------------------------
# Internal computing engine
# -----------------------------------------------------------------------------

#' Validate optional ceiling; returns NULL (no ceiling) or integer
#' @keywords internal
#' @noRd
cmp_check_max_score <- function(max_score) {
  if (is.null(max_score)) return(NULL)
  if (!is.numeric(max_score) || length(max_score) != 1L || is.na(max_score) ||
      max_score < 1 || (is.finite(max_score) && max_score != round(max_score))) {
    stop("'max_score' must be NULL, Inf or a single positive integer.")
  }
  if (!is.finite(max_score)) return(NULL)
  as.integer(max_score)
}

#' Polynomial design matrix (delegates to shared parametric core)
#' @keywords internal
#' @noRd
cmp_design <- function(x, degree) {
  .cnorm_poly_design(x, degree)
}

#' Orthogonalized QR basis (delegates to shared parametric core)
#' @keywords internal
#' @noRd
cmp_basis <- function(X) {
  .cnorm_qr_basis(X)
}

#' Pad (or cut) a coefficient vector to a given length
#' @keywords internal
#' @noRd
cmp_pad <- function(v, len) {
  v <- as.numeric(v)
  if (length(v) < len) v <- c(v, rep(0, len - length(v)))
  v[seq_len(len)]
}

#' Default truncation limit for the series, depending on the largest mu
#' @keywords internal
#' @noRd
cmp_max_terms <- function(mu, floor = NULL) {
  mu <- mu[is.finite(mu)]
  top <- if (length(mu)) max(mu) else 0
  mt <- max(2000, min(1e5, ceiling(20 * top)))
  if (!is.null(floor) && is.finite(floor)) mt <- max(mt, floor)
  as.integer(mt)
}

#' Group identical rows of one or more numeric key vectors
#' @keywords internal
#' @noRd
cmp_group <- function(keys) {
  n <- length(keys[[1L]])
  if (n < 2L) return(list(rep = seq_len(n), inv = seq_len(n)))
  ord <- do.call(order, unname(keys))
  newgrp <- c(TRUE, rep(FALSE, n - 1L))
  for (k in keys) {
    ks <- k[ord]
    d <- ks[-1L] != ks[-n]
    d[is.na(d)] <- TRUE
    newgrp[-1L] <- newgrp[-1L] | d
  }
  inv <- integer(n)
  inv[ord] <- cumsum(newgrp)
  list(rep = ord[newgrp], inv = inv)
}

#' Row-wise cumulative sums of a matrix
#' @keywords internal
#' @noRd
cmp_row_cumsum <- function(E) {
  if (nrow(E) == 1L) return(matrix(cumsum(E[1L, ]), nrow = 1L))
  if (nrow(E) <= ncol(E)) return(t(apply(E, 1L, cumsum)))
  for (j in seq_len(ncol(E))[-1L]) E[, j] <- E[, j] + E[, j - 1L]
  E
}

#' Evaluate the CMP series for a block of parameter pairs with common truncation J
#' @keywords internal
#' @noRd
cmp_block <- function(eta, nu, J, q = NULL, p = NULL, second = FALSE, tol = 1e-12,
                      exact = FALSE, full = FALSE) {
  m <- length(eta)
  js <- 0:J
  lg <- lgamma(js + 1)

  A <- outer(eta, js)
  A <- (A - rep(lg, each = m)) * nu

  jstar <- pmin(floor(exp(pmin(eta, 700))), J)
  mx <- nu * (jstar * eta - lgamma(jstar + 1))
  E <- exp(A - mx)
  S <- rowSums(E)

  out <- list(
    logZ = mx + log(S),
    EY   = drop(E %*% js) / S,
    ElgF = drop(E %*% lg) / S
  )
  if (second) out$EY2 <- drop(E %*% (js^2)) / S

  if (exact) {
    out$ok <- is.finite(out$logZ)
  } else {
    r <- exp(nu * (eta - log(J + 1)))
    tail_rel <- E[, J + 1L] * r / pmax(1 - r, 1e-300) / S
    tail_rel[!(r < 1)] <- Inf
    out$ok <- is.finite(out$logZ) & (tail_rel < tol)
  }

  if (!is.null(q)) {
    mask <- matrix(js, nrow = m, ncol = J + 1L, byrow = TRUE) <= q
    out$lower <- rowSums(E * mask) / S
    out$upper <- rowSums(E * (!mask)) / S
  }
  if (!is.null(p) || full) {
    Cm <- cmp_row_cumsum(E) / S
    if (full) {
      out$pmf <- E / S
      out$cdf <- Cm
    }
    if (!is.null(p)) {
      out$quant <- rowSums(Cm < p * (1 - 64 * .Machine$double.eps))
    }
  }
  out
}

#' Vectorized CMP series engine with adaptive truncation
#' @keywords internal
#' @noRd
cmp_engine <- function(eta, nu, q = NULL, p = NULL, second = FALSE,
                       tol = 1e-12, max_terms = 2000L, block_size = 1e6,
                       max_score = NULL) {
  n <- length(eta)
  if (length(nu) == 1L) nu <- rep(nu, n)
  exact <- !is.null(max_score)
  if (exact) max_terms <- as.integer(max_score)

  keys <- list(eta, nu)
  if (!is.null(q)) keys <- c(keys, list(q))
  if (!is.null(p)) keys <- c(keys, list(p))
  g <- cmp_group(keys)

  e  <- eta[g$rep]
  v  <- nu[g$rep]
  qq <- if (!is.null(q)) q[g$rep] else NULL
  pp <- if (!is.null(p)) p[g$rep] else NULL
  m  <- length(e)

  fields <- c("logZ", "EY", "ElgF")
  if (second) fields <- c(fields, "EY2")
  if (!is.null(q)) fields <- c(fields, "lower", "upper")
  if (!is.null(p)) fields <- c(fields, "quant")
  res <- lapply(stats::setNames(fields, fields), function(f) rep(NA_real_, m))
  res$ok <- rep(FALSE, m)

  valid <- is.finite(e) & is.finite(v) & v > 0
  if (!is.null(qq)) valid <- valid & !is.na(qq)
  if (!is.null(pp)) valid <- valid & !is.na(pp)
  pending <- valid

  if (exact) {
    J_bin <- rep(max_terms, m)
  } else {
    mu_a  <- exp(pmin(e, 700))
    J_est <- ceiling(mu_a + 10 * sqrt(mu_a / v) + 30)
    J_bin <- pmin(2^ceiling(log2(pmax(J_est, 64))), max_terms)
  }

  while (any(pending)) {
    for (b in sort(unique(J_bin[pending]))) {
      rows <- which(pending & J_bin == b)
      if (length(rows) == 0L) next
      step <- max(1L, floor(block_size / (b + 1)))
      for (s in seq(1L, length(rows), by = step)) {
        idx <- rows[s:min(s + step - 1L, length(rows))]
        blk <- cmp_block(e[idx], v[idx], b, q = qq[idx], p = pp[idx],
                         second = second, tol = tol, exact = exact)
        for (f in fields) res[[f]][idx] <- blk[[f]]
        good <- blk$ok
        res$ok[idx[good]] <- TRUE
        finished <- good | (b >= max_terms)
        pending[idx[finished]] <- FALSE
        if (any(!finished)) J_bin[idx[!finished]] <- min(2 * b, max_terms)
      }
    }
  }

  lapply(res, function(x) x[g$inv])
}

#' Complete pmf and cdf of ONE CMP distribution (adaptive truncation)
#' @keywords internal
#' @noRd
cmp_table <- function(eta, nu, tol = 1e-12, max_terms = 2000L, max_score = NULL) {
  exact <- !is.null(max_score)
  if (exact) {
    J <- as.integer(max_score)
    max_terms <- J
  } else {
    mu_a <- exp(min(eta, 700))
    J <- min(2^ceiling(log2(max(ceiling(mu_a + 10 * sqrt(mu_a / nu) + 30), 64))), max_terms)
  }
  repeat {
    blk <- cmp_block(eta, nu, J, tol = tol, exact = exact, full = TRUE)
    if (isTRUE(blk$ok[1L]) || J >= max_terms) break
    J <- min(2 * J, max_terms)
  }
  list(pmf = blk$pmf[1L, ], cdf = blk$cdf[1L, ], ok = isTRUE(blk$ok[1L]), J = J)
}

#' Quantile function for vectors of (p, mu, nu) with 0 < p < 1
#' @keywords internal
#' @noRd
cmp_quantile <- function(p, mu, nu, tol = 1e-12, max_terms = NULL, max_score = NULL) {
  n <- length(p)
  res <- rep(NA_real_, n)
  if (n == 0L) return(res)

  grp <- cmp_group(list(mu, nu))
  members <- split(seq_len(n), grp$inv)
  big <- which(lengths(members) >= 3L)
  done <- rep(FALSE, n)
  failed <- FALSE
  p_adj <- p * (1 - 64 * .Machine$double.eps)

  for (k in big) {
    idx <- members[[k]]
    r <- grp$rep[k]
    tab <- cmp_table(base::log(mu[r]), nu[r], tol = tol,
                     max_terms = cmp_max_terms(mu[r], max_terms), max_score = max_score)
    done[idx] <- TRUE
    if (tab$ok) {
      res[idx] <- findInterval(p_adj[idx], tab$cdf, left.open = TRUE)
    } else {
      res[idx] <- NaN
      failed <- TRUE
    }
  }

  rest <- which(!done)
  if (length(rest) > 0L) {
    mom <- cmp_engine(base::log(mu[rest]), nu[rest], p = p[rest], tol = tol,
                      max_terms = cmp_max_terms(mu[rest], max_terms), max_score = max_score)
    qq <- mom$quant
    if (any(!mom$ok)) {
      qq[!mom$ok] <- NaN
      failed <- TRUE
    }
    res[rest] <- qq
  }

  if (failed) {
    warning("CMP series did not converge for some parameter combinations; NaN produced.")
  }
  res
}

#' Continuity-corrected ("mid-p") quantile function
#' @keywords internal
#' @noRd
cmp_quantile_mid <- function(p, mu, nu, tol = 1e-12, max_terms = NULL, max_score = NULL) {
  x <- cmp_quantile(p, mu, nu, tol = tol, max_terms = max_terms, max_score = max_score)
  cp <- cmp_cum_pmf(x, mu, nu, tol = tol, max_terms = max_terms, max_score = max_score)
  pmf <- pmax(cp$pmf, .Machine$double.xmin)
  q <- x - 0.5 + (p - cp$cdf_prev) / pmf
  pmin(pmax(q, x - 0.5), x + 0.5)
}

#' Cumulative and point probabilities in one pass
#' @keywords internal
#' @noRd
cmp_cum_pmf <- function(x, mu, nu, tol = 1e-12, max_terms = NULL, max_score = NULL) {
  eta <- base::log(mu)
  mom <- cmp_engine(eta, nu, q = x - 1, tol = tol,
                    max_terms = cmp_max_terms(mu, max_terms), max_score = max_score)
  pmf <- exp(nu * (x * eta - lgamma(x + 1)) - mom$logZ)
  if (!is.null(max_score)) pmf[x > max_score] <- 0
  cdf_prev <- mom$lower
  list(pmf = pmf, cdf_prev = cdf_prev, cdf = pmin(cdf_prev + pmf, 1), ok = mom$ok)
}

#' Options stored in a fitted CMP model
#' @keywords internal
#' @noRd
cmp_opts <- function(model) {
  r <- model$result
  tol <- attr(r, "tol")
  if (is.null(tol)) tol <- 1e-12
  list(tol = tol,
       max_terms = attr(r, "max_terms"),
       max_score = attr(r, "max_score"))
}

#' Age groups for manifest percentiles and calibration checks
#' @keywords internal
#' @noRd
cmp_age_groups <- function(age) {
  .cnorm_age_groups(age)
}

#' Initial values for the CMP regression
#' @keywords internal
#' @noRd
cmp_start_values <- function(X_mu, X_nu, y, weights) {
  n_mu <- ncol(X_mu)
  w <- if (is.null(weights)) rep(1, length(y)) else weights

  beta <- NULL
  phi <- NA_real_
  fit <- tryCatch(
    suppressWarnings(stats::glm.fit(x = X_mu, y = y, weights = w,
                                    family = stats::poisson(),
                                    control = list(maxit = 50))),
    error = function(e) NULL
  )
  if (!is.null(fit) && isTRUE(fit$converged) && all(is.finite(fit$coefficients))) {
    beta <- unname(fit$coefficients)
    fv <- fit$fitted.values
    pos <- is.finite(fv) & fv > 0
    phi <- sum(w[pos] * (y[pos] - fv[pos])^2 / fv[pos]) / max(sum(w[pos]) - n_mu, 1)
  }
  if (is.null(beta)) {
    beta <- c(log(max(stats::weighted.mean(y, w), 0.1)), rep(0, n_mu - 1L))
  }

  start <- beta
  if (!is.null(X_nu)) {
    nu0 <- if (is.finite(phi) && phi > 0) -log(phi) else 0
    nu0 <- min(max(nu0, -2), 2)
    start <- c(start, nu0, rep(0, ncol(X_nu) - 1L))
  }
  start
}

#' Joint negative log-likelihood and analytic gradient for CMP regression
#' @keywords internal
#' @noRd
cmp_evaluate <- function(params,
                         X_mu,
                         X_nu = NULL,
                         y,
                         weights = NULL,
                         fixed_nu = NULL,
                         tol = 1e-12,
                         max_terms = 2000L,
                         max_score = NULL) {
  n_mu <- ncol(X_mu)
  penalty <- list(nll = 1e10, grad = rep(0, length(params)))

  eta <- drop(X_mu %*% params[seq_len(n_mu)])
  if (!is.null(X_nu)) {
    eta_nu <- drop(X_nu %*% params[n_mu + seq_len(ncol(X_nu))])
    nu_free <- (eta_nu > CMP_LOG_NU_RANGE[1L]) & (eta_nu < CMP_LOG_NU_RANGE[2L])
    nu <- exp(pmin.int(pmax.int(eta_nu, CMP_LOG_NU_RANGE[1L]), CMP_LOG_NU_RANGE[2L]))
  } else {
    nu <- rep(fixed_nu, length(y))
  }

  if (is.null(weights)) weights <- 1
  if (any(!is.finite(eta))) return(penalty)

  mom <- cmp_engine(eta, nu, tol = tol, max_terms = max_terms, max_score = max_score)
  if (!all(mom$ok)) return(penalty)

  lgy <- lgamma(y + 1)
  logdens <- nu * (y * eta - lgy) - mom$logZ
  nll <- -sum(weights * logdens)
  if (!is.finite(nll)) return(penalty)

  resid <- y - mom$EY
  grad <- -drop(crossprod(X_mu, weights * (nu * resid)))
  if (!is.null(X_nu)) {
    d_lognu <- nu * (eta * resid - (lgy - mom$ElgF)) * nu_free
    grad <- c(grad, -drop(crossprod(X_nu, weights * d_lognu)))
  }
  grad[!is.finite(grad)] <- 0

  list(nll = nll, grad = grad)
}

#' Calculate the negative log-likelihood for a CMP regression model
#'
#' @param params Parameter vector (mu coefficients, then nu coefficients).
#' @param X_mu Design matrix for log(mu).
#' @param X_nu Design matrix for log(nu) (or NULL for fixed nu).
#' @param y Response vector (counts).
#' @param weights Observation weights.
#' @param fixed_nu Fixed dispersion when \code{X_nu} is NULL.
#' @param tol,max_terms Tolerance and truncation limit of the series.
#' @param max_score Optional ceiling (right-truncation), or NULL.
#' @return Negative log-likelihood scalar.
#' @keywords internal
log_likelihood_cmp <- function(params, X_mu, X_nu = NULL, y, weights = NULL,
                               fixed_nu = NULL, tol = 1e-12, max_terms = 2000L,
                               max_score = NULL) {
  cmp_evaluate(params, X_mu, X_nu, y, weights, fixed_nu, tol, max_terms, max_score)$nll
}

#' Analytic gradient of the negative log-likelihood for a CMP regression model
#' @inheritParams log_likelihood_cmp
#' @return Numeric gradient vector.
#' @keywords internal
gradient_cmp <- function(params, X_mu, X_nu = NULL, y, weights = NULL,
                         fixed_nu = NULL, tol = 1e-12, max_terms = 2000L,
                         max_score = NULL) {
  cmp_evaluate(params, X_mu, X_nu, y, weights, fixed_nu, tol, max_terms, max_score)$grad
}

#' Build cached objective/gradient closures sharing one series evaluation
#' @keywords internal
#' @noRd
cmp_make_objective <- function(X_mu, X_nu, y, weights, fixed_nu, tol, max_terms,
                               max_score = NULL) {
  last_par <- NULL
  last_val <- NULL
  evaluate <- function(par) {
    if (!is.null(last_par) && identical(par, last_par)) return(last_val)
    val <- cmp_evaluate(par, X_mu, X_nu, y, weights, fixed_nu, tol, max_terms, max_score)
    last_par <<- par
    last_val <<- val
    val
  }
  list(fn = function(par) evaluate(par)$nll,
       gr = function(par) evaluate(par)$grad)
}

#' Predict parameters for a CMP regression model
#'
#' @param model An object of class \code{"cnormCMP"}.
#' @param ages Numeric vector of age points.
#' @return Data frame with \code{age}, \code{mu}, \code{nu}, and \code{lambda = mu^nu}.
#' @keywords internal
predictCoefficients_cmp <- function(model, ages) {
  if (!isCMP(model)) stop("Wrong object. Please provide object from class 'cnormCMP'.")

  ages_std <- (ages - attr(model$result, "age_mean")) / attr(model$result, "age_sd")
  X_mu_new <- cmp_design(ages_std, model$mu_degree)
  mu <- exp(drop(X_mu_new %*% model$mu_est))

  if (!is.null(model$nu_degree)) {
    X_nu_new <- cmp_design(ages_std, model$nu_degree)
    log_nu <- pmin(pmax(drop(X_nu_new %*% model$nu_est), CMP_LOG_NU_RANGE[1L]),
                   CMP_LOG_NU_RANGE[2L])
    nu <- exp(log_nu)
  } else {
    nu <- rep(model$nu, length(ages))
  }

  data.frame(age = ages, mu = mu, nu = nu, lambda = mu^nu)
}


# -----------------------------------------------------------------------------
# S3 methods & downstream functions
# -----------------------------------------------------------------------------

#' Residuals of a CMP continuous norming model
#'
#' Computes residuals on the z-scale for a diagnostic check of the fitted model.
#' When \code{age} and \code{score} are omitted, stored training data
#' (\code{object$data}) are used automatically.
#'
#' @param object A fitted model of class \code{"cnormCMP"}.
#' @param age Optional numeric vector of ages (defaults to \code{object$data$age}).
#' @param score Optional numeric vector of raw scores (defaults to \code{object$data$score}).
#' @param type \code{"quantile"} (randomized, default) or \code{"z"} (mid-p).
#' @param seed Optional RNG seed for randomized quantile residuals.
#' @param ... Not used.
#' @return A numeric vector of residuals.
#' @references Dunn, P. K., & Smyth, G. K. (1996). Randomized quantile residuals.
#'   \emph{Journal of Computational and Graphical Statistics}, 5(3), 236-244.
#' @export
residuals.cnormCMP <- function(object, age = NULL, score = NULL,
                               type = c("quantile", "z"),
                               seed = NULL, ...) {
  if (!isCMP(object)) stop("Wrong object. Please provide object from class 'cnormCMP'.")
  type <- match.arg(type)
  if (is.null(age) && is.null(score) && !is.null(object$data)) {
    age   <- object$data$age
    score <- object$data$score
  }
  if (is.null(age) || is.null(score)) stop("Both 'age' and 'score' must be provided.")
  if (!is.numeric(age) || !is.numeric(score)) stop("'age' and 'score' must be numeric vectors.")
  if (length(age) != length(score)) stop("The lengths of 'age' and 'score' must be the same.")
  score <- round(score)

  pr <- predictCoefficients_cmp(object, age)
  o <- cmp_opts(object)
  cp <- cmp_cum_pmf(score, pr$mu, pr$nu, tol = o$tol, max_terms = o$max_terms,
                    max_score = o$max_score)

  if (type == "quantile") {
    if (!is.null(seed)) set.seed(seed)
    u <- cp$cdf_prev + stats::runif(length(score)) * cp$pmf
  } else {
    u <- cp$cdf_prev + 0.5 * cp$pmf
  }
  u[!cp$ok] <- NA
  stats::qnorm(pmin(pmax(u, 1e-12), 1 - 1e-12))
}

#' Log-likelihood of a CMP model (enables \code{AIC()} and \code{BIC()})
#'
#' @param object A fitted model of class \code{"cnormCMP"}.
#' @param ... Not used.
#' @return An object of class \code{"logLik"}.
#' @export
logLik.cnormCMP <- function(object, ...) {
  structure(-object$result$value,
            df = length(object$result$par),
            nobs = as.integer(attr(object$result, "N")),
            class = "logLik")
}

#' Number of observations used to fit a CMP model
#'
#' @param object A fitted model of class \code{"cnormCMP"}.
#' @param ... Not used.
#' @return Integer.
#' @export
nobs.cnormCMP <- function(object, ...) {
  as.integer(attr(object$result, "N"))
}

#' Plot CMP Model with Data and Percentile Lines
#'
#' @param x A fitted model object of class \code{"cnormCMP"}.
#' @param ... Additional arguments including \code{age}, \code{score},
#'   \code{weights}, \code{percentiles}, \code{points}. If \code{age} and
#'   \code{score} are omitted, stored training data are used.
#' @return A \code{ggplot} object.
#' @export
plot.cnormCMP <- function(x, ...) {
  if (!isCMP(x)) stop("Wrong object. Please provide object from class 'cnormCMP'.")
  o <- cmp_opts(x)
  .cnorm_plot_parametric(
    model = x,
    args  = list(...),
    title = "Percentile Plot (Conway-Maxwell-Poisson Model)",
    quantile_fn = function(pred_ages, q_probs) {
      preds <- predictCoefficients_cmp(x, pred_ages)
      n_pts <- length(pred_ages)
      do.call(cbind, lapply(q_probs, function(p) {
        cmp_quantile_mid(rep(p, n_pts), mu = preds$mu, nu = preds$nu,
                         tol = o$tol, max_terms = o$max_terms, max_score = o$max_score)
      }))
    },
    discrete = FALSE
  )
}

#' Print method for CMP objects
#'
#' @param x A \code{cnormCMP} object.
#' @param ... Additional arguments (unused).
#' @export
print.cnormCMP <- function(x, ...) {
  cat("Conway-Maxwell-Poisson Regression Model for Continuous Norming\n")
  cat("==============================================================\n\n")

  cat("Model Parameters:\n")
  cat("- Location (mu, log link) polynomial degree:", x$mu_degree, "\n")
  if (!is.null(x$nu_degree)) {
    cat("- Dispersion (nu, log link): Polynomial degree",
        x$nu_degree, ifelse(x$nu_degree == 0, "(constant)", ""), "\n")
  } else {
    cat("- Dispersion (nu): Fixed at", x$nu, "\n")
  }
  if (!is.null(x$max_score)) {
    cat("- Right-truncated at max_score =", x$max_score, "\n")
  }
  if (isTRUE(attr(x$result, "descend"))) {
    cat("- Direction: Descending (lower counts = higher norm scores)\n")
  }
  cat("\n")

  cat("Sample size:", attr(x$result, "N"), "\n")
  cat("Age range:", attr(x$result, "ageMin"), "to", attr(x$result, "ageMax"), "\n")
  cat("Score range:", attr(x$result, "min"), "to", attr(x$result, "max"), "\n\n")

  cat("Optimization:\n")
  cat("- Convergence:", ifelse(x$result$convergence == 0, "Successful", "Failed"), "\n")
  cat("- Log-likelihood:", -x$result$value, "\n")
  cat("- AIC:", 2 * length(x$result$par) + 2 * x$result$value, "\n")
  if (isTRUE(x$at_bound)) {
    cat("- WARNING: log(nu) reached its admissible range at observed ages.\n")
  }
  invisible(x)
}

#' Build the worker that fits one chain of candidate models (internal)
#' @keywords internal
#' @noRd
cmp_select_fitter <- function(age, score, weights, nu, control, scale,
                              max_terms, tol, max_score, warm_start,
                              descend = FALSE) {
  force(age); force(score); force(weights); force(nu); force(control)
  force(scale); force(max_terms); force(tol); force(max_score)
  force(warm_start); force(descend)

  fit_once <- function(mu_deg, nu_deg, start) {
    out <- list(mu = mu_deg, nu = nu_deg, model = NULL,
                BIC = Inf, AIC = NA_real_, logLik = NA_real_,
                converged = FALSE, at_bound = NA, status = "error",
                message = NA_character_, warnings = character(0))
    warns <- character(0)
    res <- tryCatch({
      m <- withCallingHandlers(
        suppressMessages(
          cnorm.cmp(age = age, score = score, weights = weights,
                    mu_degree = mu_deg,
                    nu_degree = if (nu_deg < 0) NULL else nu_deg,
                    nu = nu, control = control, scale = scale,
                    max_terms = max_terms, tol = tol, plot = FALSE,
                    max_score = max_score, start = start, descend = descend)
        ),
        warning = function(w) {
          warns <<- c(warns, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
      list(model = m, err = NA_character_)
    }, error = function(e) list(model = NULL, err = conditionMessage(e)))

    out$warnings <- warns
    if (is.null(res$model)) {
      out$message <- res$err
      return(out)
    }
    d <- diagnostics.cmp(res$model)
    out$model <- res$model
    out$BIC <- if (is.finite(d$BIC)) d$BIC else Inf
    out$AIC <- d$AIC
    out$logLik <- d$log_likelihood
    out$converged <- isTRUE(d$converged)
    out$at_bound <- isTRUE(res$model$at_bound)
    out$status <- if (!is.finite(d$BIC)) "error"
    else if (!isTRUE(d$converged)) "not_converged" else "ok"
    out
  }

  quality <- function(r) {
    if (r$status == "error") 2L
    else if (r$status == "ok" && !isTRUE(r$at_bound)) 0L
    else 1L
  }
  better <- function(a, b) {
    qa <- quality(a); qb <- quality(b)
    if (qa != qb) qa < qb else a$BIC < b$BIC
  }

  function(task) {
    out <- vector("list", length(task$mu_degs))
    prev <- NULL
    for (i in seq_along(task$mu_degs)) {
      mu_deg <- task$mu_degs[i]
      nu_deg <- task$nu_deg
      start <- if (warm_start && !is.null(prev)) list(mu = prev$mu_est, nu = prev$nu_est) else NULL
      r <- fit_once(mu_deg, nu_deg, start)
      if (!is.null(start) && quality(r) > 0L) {
        r0 <- fit_once(mu_deg, nu_deg, NULL)
        if (better(r0, r)) r <- r0
      }
      out[[i]] <- r
      if (!is.null(r$model)) prev <- r$model
    }
    out
  }
}

#' Automatic model selection for CMP continuous norming via BIC
#'
#' Selects polynomial degrees for \eqn{\mu} and \eqn{\nu} in
#' \code{\link{cnorm.cmp}} by minimizing BIC over a candidate grid.
#'
#' @param age,score Numeric vectors of predictor and response values (counts).
#' @param weights Optional numeric vector of observation weights.
#' @param max_mu,max_nu Maximum polynomial degrees (defaults: 4, 2).
#' @param min_mu Minimum polynomial degree for log(mu) (default 1).
#' @param min_nu Minimum degree for log(nu) (\code{-1} = fixed nu, \code{0} = constant nu, default 0).
#' @param nu Fixed dispersion value used when degree is \code{-1} (default 1).
#' @param control Optional control list for \code{\link[stats]{optim}}.
#' @param scale Norm scale (default \code{"T"}).
#' @param max_terms,tol Passed to \code{\link{cnorm.cmp}}.
#' @param parallel Logical; attempt parallel execution (default \code{TRUE}).
#' @param n_cores Optional core count (defaults to logical cores minus one).
#' @param plot Logical; plot selected model (default \code{TRUE}).
#' @param verbose Logical; print progress (default \code{TRUE}).
#' @param max_score Optional ceiling for right-truncation.
#' @param warm_start Logical; warm-start along mu chains (default \code{TRUE}).
#' @param descend Logical; descending raw-score scale (default \code{FALSE}).
#' @return Selected \code{cnormCMP} model with \code{$selection} metadata.
#' @seealso \code{\link{cnorm.cmp}}, \code{\link{autoselect.shash}}
#' @export
autoselect.cmp <- function(age,
                           score,
                           weights   = NULL,
                           max_mu    = 4,
                           max_nu    = 2,
                           min_mu    = 1,
                           min_nu    = 0,
                           nu        = 1,
                           control   = NULL,
                           scale     = "T",
                           max_terms = NULL,
                           tol       = 1e-12,
                           parallel  = TRUE,
                           n_cores   = NULL,
                           plot      = TRUE,
                           verbose   = TRUE,
                           max_score = NULL,
                           warm_start = TRUE,
                           descend   = FALSE) {
  if (!is.numeric(age) || !is.numeric(score))
    stop("'age' and 'score' must be numeric vectors.")
  if (length(age) != length(score))
    stop("Length of 'age' and 'score' must be the same.")
  if (!is.null(weights) && (!is.numeric(weights) || length(weights) != length(age)))
    stop("'weights' must be a numeric vector with the same length as 'age' and 'score'.")
  if (!all(is.finite(c(min_mu, max_mu, min_nu, max_nu))) ||
      any(c(min_mu, max_mu, min_nu, max_nu) != round(c(min_mu, max_mu, min_nu, max_nu))))
    stop("The degree limits must be finite integers.")
  if (max_mu < min_mu) stop("'max_mu' must be >= 'min_mu'.")
  if (max_nu < min_nu) stop("'max_nu' must be >= 'min_nu'.")
  if (min_mu < 1) stop("Minimum degree for mu must be >= 1.")
  if (min_nu < -1)
    stop("'min_nu' must be >= -1 (-1 means fixed nu, 0 means constant estimated nu).")
  if (!is.numeric(nu) || length(nu) != 1L || !is.finite(nu) || nu <= 0) stop("'nu' must be > 0.")
  max_score <- cmp_check_max_score(max_score)

  say <- function(...) {
    if (verbose) { cat(..., sep = ""); utils::flush.console() }
  }

  grid <- expand.grid(mu = min_mu:max_mu, nu = min_nu:max_nu, KEEP.OUT.ATTRS = FALSE)
  n_cand <- nrow(grid)
  say(sprintf("Search grid: %d candidate models (mu %d:%d, nu %d:%d).\n",
              n_cand, min_mu, max_mu, min_nu, max_nu))

  tasks <- if (isTRUE(warm_start)) {
    lapply(min_nu:max_nu, function(d) list(nu_deg = d, mu_degs = min_mu:max_mu))
  } else {
    lapply(seq_len(n_cand), function(i) list(nu_deg = grid$nu[i], mu_degs = grid$mu[i]))
  }

  use_parallel <- FALSE
  cl <- NULL
  is_dev_loaded <- "devtools_shims" %in% search() ||
    exists(".__DEVTOOLS__", envir = asNamespace("cNORM"))

  if (isTRUE(parallel) && !is_dev_loaded) {
    avail <- tryCatch(parallel::detectCores(logical = TRUE), error = function(e) 1L)
    if (is.na(avail)) avail <- 1L
    if (is.null(n_cores)) n_cores <- max(1L, avail - 1L)
    n_cores <- max(1L, min(n_cores, length(tasks), avail))

    if (n_cores > 1L && length(tasks) > 1L) {
      cl <- tryCatch(parallel::makeCluster(n_cores), error = function(e) NULL)
      if (!is.null(cl)) {
        worker_ok <- tryCatch({
          res <- parallel::clusterCall(cl, function() {
            requireNamespace("cNORM", quietly = TRUE) &&
              exists("cnorm.cmp",       envir = asNamespace("cNORM")) &&
              exists("diagnostics.cmp", envir = asNamespace("cNORM")) &&
              all(c("start", "max_score", "descend") %in%
                    names(formals(get("cnorm.cmp", envir = asNamespace("cNORM")))))
          })
          all(vapply(res, isTRUE, logical(1)))
        }, error = function(e) FALSE)

        if (worker_ok) {
          use_parallel <- TRUE
          on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
          say(sprintf("Parallel mode: using %d cores (%d tasks).\n", n_cores, length(tasks)))
        } else {
          try(parallel::stopCluster(cl), silent = TRUE); cl <- NULL
          say("Note: the installed cNORM version is not available to the workers. ",
              "Falling back to sequential execution.\n")
        }
      }
    }
  } else if (isTRUE(parallel) && is_dev_loaded && length(tasks) > 1L) {
    say("Note: cNORM is loaded via devtools::load_all(); ",
        "running sequentially to use in-memory code.\n")
  }

  fitter <- cmp_select_fitter(age, score, weights, nu, control, scale,
                              max_terms, tol, max_score, isTRUE(warm_start),
                              descend = descend)

  fmt_nu <- function(d) if (d < 0) "fixed" else as.character(d)

  report <- function(r) {
    tag <- if (r$status == "error") {
      paste0("  [error: ", r$message, "]")
    } else {
      paste0(if (r$status == "not_converged") "  (not strictly converged)" else "",
             if (isTRUE(r$at_bound)) "  (nu at boundary)" else "",
             if (length(r$warnings) > 0L) sprintf("  [%d warning%s]", length(r$warnings),
                                                  if (length(r$warnings) == 1L) "" else "s") else "")
    }
    say(sprintf("  mu=%d, nu=%s : BIC = %s%s\n",
                r$mu, fmt_nu(r$nu), formatC(r$BIC, digits = 3, format = "f"), tag))
  }

  say(sprintf("Evaluating %d model%s ...\n", n_cand, if (n_cand == 1L) "" else "s"))

  all_res <- list()
  if (use_parallel) {
    chains <- parallel::parLapplyLB(cl, tasks, fitter)
    for (ch in chains) {
      for (r in ch) {
        all_res[[length(all_res) + 1L]] <- r
        report(r)
      }
    }
  } else {
    for (tk in tasks) {
      for (r in fitter(tk)) {
        all_res[[length(all_res) + 1L]] <- r
        report(r)
      }
    }
  }

  bics     <- vapply(all_res, function(r) r$BIC, numeric(1))
  status   <- vapply(all_res, function(r) r$status, character(1))
  at_bound <- vapply(all_res, function(r) isTRUE(r$at_bound), logical(1))

  if (all(!is.finite(bics))) {
    stop("Selection failed: no model produced a finite BIC.")
  }

  clean <- which(status == "ok" & !at_bound & is.finite(bics))
  if (length(clean) > 0L) {
    pool <- clean
  } else {
    pool <- which(status != "error" & is.finite(bics))
    warning("No candidate model converged cleanly with log(nu) inside its admissible range. ",
            "The best remaining candidate was selected; inspect $selection$evaluated ",
            "and consider lower degrees.")
  }
  current <- all_res[[pool[which.min(bics[pool])]]]

  evaluated <- do.call(rbind, lapply(all_res, function(r) {
    data.frame(mu = r$mu, nu = r$nu, BIC = r$BIC, AIC = r$AIC,
               logLik = r$logLik, converged = r$converged,
               at_bound = r$at_bound, status = r$status,
               n_warnings = length(r$warnings), message = r$message,
               stringsAsFactors = FALSE)
  }))
  cand_warnings <- lapply(all_res, function(r) r$warnings)
  names(cand_warnings) <- vapply(all_res, function(r) sprintf("mu=%d,nu=%s", r$mu, fmt_nu(r$nu)), character(1))

  evaluated <- evaluated[order(evaluated$BIC), , drop = FALSE]
  rownames(evaluated) <- NULL

  say(sprintf("\nSelected model: mu=%d, nu=%s (BIC = %.3f)\n",
              current$mu, fmt_nu(current$nu), current$BIC))

  final_model <- current$model
  if (is.null(final_model)) {
    stop("Selection failed: the best candidate did not produce a usable model.")
  }

  final_model$selection <- list(
    evaluated = evaluated,
    warnings  = cand_warnings,
    selected  = list(
      mu_degree = current$mu,
      nu_degree = if (current$nu < 0) NULL else current$nu,
      nu        = nu,
      BIC       = current$BIC
    )
  )

  if (plot) print(plot(final_model, age = age, score = score, weights = weights))
  final_model
}

#' Calculate Norm Tables for the Conway-Maxwell-Poisson Distribution
#'
#' Generates norm tables for specific ages based on a fitted \code{cnormCMP} model.
#'
#' @param model Fitted CMP model object of class \code{"cnormCMP"} (also accepts
#'   reversed order \code{(ages, model)}).
#' @param ages Numeric vector of age points.
#' @param start Minimum raw score count (default 0).
#' @param end Maximum raw score count (defaults to \code{max_score} or observed max).
#' @param step Integer step size >= 1 (default 1).
#' @param CI Confidence coefficient (0-1, default 0.90).
#' @param reliability Optional reliability coefficient (0-1) for Kelley CIs.
#' @param mid_p Logical; use mid-p adjusted percentiles (default TRUE).
#' @param minRaw,maxRaw Optional aliases for \code{start} and \code{end}.
#' @param range Range of norm scores in standard deviations (default 3; \code{Inf} disables).
#' @param ... Additional arguments.
#' @return Named list of data frames (one per age).
#' @export
#' @family normTable
normTable.cmp <- function(model,
                          ages,
                          start = NULL,
                          end = NULL,
                          step = 1,
                          CI = .9,
                          reliability = NULL,
                          mid_p = TRUE,
                          minRaw = NULL,
                          maxRaw = NULL,
                          range = 3,
                          ...) {
  if (is.numeric(model) && inherits(ages, "cnormCMP")) {
    tmp <- model; model <- ages; ages <- tmp
  }
  if (!isCMP(model)) stop("Wrong object. Please provide an object of class 'cnormCMP'.")
  if (!is.numeric(ages) || length(ages) == 0L || any(!is.finite(ages))) {
    stop("'ages' must be a non-empty vector of finite numbers.")
  }
  if (is.null(range)) range <- Inf
  if (!is.numeric(range) || length(range) != 1L || is.na(range) || range <= 0) {
    stop("'range' must be a single positive number (or Inf).")
  }

  o <- cmp_opts(model)
  if (is.null(start) && !is.null(minRaw)) start <- minRaw
  if (is.null(end)   && !is.null(maxRaw)) end   <- maxRaw

  start <- if (is.null(start)) 0L else max(0L, as.integer(ceiling(start)))
  if (is.null(end)) {
    end <- if (!is.null(o$max_score)) o$max_score else as.integer(ceiling(attr(model$result, "max") %||% 100))
  } else {
    end <- as.integer(floor(end))
    if (!is.null(o$max_score)) end <- min(end, o$max_score)
  }
  if (start >= end) {
    stop("'start' value (", start, ") must be strictly less than 'end' value (", end, ").")
  }
  step <- if (is.null(step) || step < 1) 1L else max(1L, as.integer(round(step)))

  ci_info     <- .cnorm_ci_setup(CI = CI, reliability = reliability)
  predictions <- predictCoefficients_cmp(model, ages)
  x           <- seq(from = start, to = end, by = step)

  mScale  <- attr(model$result, "scaleMean")
  sdScale <- attr(model$result, "scaleSD")
  if (is.null(mScale))  mScale  <- 50
  if (is.null(sdScale)) sdScale <- 10
  descend <- isTRUE(attr(model$result, "descend"))

  result <- vector("list", length(ages))
  for (k in seq_along(ages)) {
    mu_k <- predictions$mu[k]
    nu_k <- predictions$nu[k]

    tab <- cmp_table(
      eta       = base::log(mu_k),
      nu        = nu_k,
      tol       = o$tol,
      max_terms = cmp_max_terms(mu_k, o$max_terms),
      max_score = o$max_score
    )
    if (!tab$ok) {
      warning("CMP series did not converge for age ", ages[k],
              "; results may be unreliable. Consider increasing 'max_terms'.")
    }

    J_max <- tab$J
    idx   <- x + 1L
    in_range <- idx <= length(tab$pmf)

    Px <- rep(0, length(x))
    Px[in_range] <- tab$pmf[idx[in_range]]

    Pcum <- rep(1, length(x))
    Pcum[in_range] <- tab$cdf[idx[in_range]]

    Pprev <- rep(0, length(x))
    has_prev <- x > 0L & x <= length(tab$cdf)
    Pprev[has_prev] <- tab$cdf[x[has_prev]]
    Pprev[x > J_max] <- 1

    perc <- if (mid_p) {
      p_asc <- Pprev + 0.5 * Px
      if (descend) 1 - p_asc else p_asc
    } else {
      if (descend) 1 - Pprev else Pcum
    }
    if (!tab$ok) perc[] <- NA_real_

    z <- stats::qnorm(pmin(pmax(perc, 1e-12), 1 - 1e-12))
    z <- pmin(pmax(z, -range), range)
    norm <- if (!is.na(mScale) && !is.na(sdScale)) mScale + sdScale * z else rep(NA_real_, length(z))

    df <- data.frame(
      x = x, Px = Px, Pcum = Pcum,
      Percentile = perc * 100, z = z, norm = norm
    )
    result[[k]] <- .cnorm_add_ci(df, z, mScale, sdScale, ci_info)
  }

  names(result) <- as.character(ages)
  result
}

#' Summarize a CMP Continuous Norming Model
#'
#' @param object An object of class \code{"cnormCMP"}.
#' @param ... Optional \code{age}, \code{score}, \code{weights} for manifest fit
#'   and per-age-group calibration table.
#' @return Invisibly returns the diagnostics list.
#' @seealso \code{\link{cnorm.cmp}}, \code{\link{diagnostics.cmp}}
#' @export
summary.cnormCMP <- function(object, ...) {
  args <- list(...)
  age     <- if ("age"     %in% names(args)) args$age     else if (length(args) >= 1L) args[[1L]] else NULL
  score   <- if ("score"   %in% names(args)) args$score   else if (length(args) >= 2L) args[[2L]] else NULL
  weights <- if ("weights" %in% names(args)) args$weights else if (length(args) >= 3L) args[[3L]] else NULL

  diag <- diagnostics.cmp(object, age, score, weights)

  cat("Conway-Maxwell-Poisson Continuous Norming Model\n")
  cat("-----------------------------------------------\n")
  cat("Polynomial degrees:\n")
  cat("  Location (log mu):", diag$mu_degree, "\n")
  if (!is.null(diag$nu_degree)) {
    cat("  Dispersion (log nu):", diag$nu_degree,
        ifelse(diag$nu_degree == 0, "(constant)", ""), "\n")
  } else {
    cat("  Dispersion (nu): Fixed at", diag$nu, "\n")
  }
  if (!is.null(diag$max_score)) {
    cat("  Right-truncated at max_score =", diag$max_score, "\n")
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
  cat("  Message:", diag$message, "\n")
  if (!is.null(diag$optim_message) && !is.na(diag$optim_message) && nzchar(diag$optim_message)) {
    cat("  Optimizer message:", diag$optim_message, "\n")
  }
  if (isTRUE(diag$nu_at_bound)) {
    cat("  WARNING: log(nu) reached its admissible range at observed ages;\n",
        "          standard errors and Wald tests are not valid.\n")
  }
  if (!is.null(diag$note)) cat("  Note:", diag$note, "\n")
  cat("\n")

  cat("Parameter Estimates:\n")
  cat("Location (mu) parameters (log scale):\n")
  mu_table <- data.frame(
    Estimate = diag$mu_estimates, `Std. Error` = diag$mu_se,
    `z value` = diag$mu_z_values, `Pr(>|z|)` = diag$mu_p_values,
    check.names = FALSE
  )
  rownames(mu_table) <- paste0("log(mu)_", seq_along(diag$mu_estimates) - 1L)
  print(mu_table, digits = 4)

  if (!is.null(diag$nu_estimates)) {
    cat("\nDispersion (nu) parameters (log scale):\n")
    nu_table <- data.frame(
      Estimate = diag$nu_estimates, `Std. Error` = diag$nu_se,
      `z value` = diag$nu_z_values, `Pr(>|z|)` = diag$nu_p_values,
      check.names = FALSE
    )
    rownames(nu_table) <- paste0("log(nu)_", seq_along(diag$nu_estimates) - 1L)
    print(nu_table, digits = 4)
  }

  if (!is.null(diag$calibration)) {
    cat("\nCalibration by age group (z-residuals; expected: mean 0, SD 1):\n")
    print(diag$calibration, digits = 3, row.names = FALSE)
  }

  invisible(diag)
}

#' Diagnostic Statistics for CMP Continuous Norming Model
#'
#' @param object An object of class \code{"cnormCMP"}.
#' @param age Optional numeric vector of ages.
#' @param score Optional numeric vector of raw scores.
#' @param weights Optional numeric vector of observation weights.
#' @return List of diagnostic statistics.
#' @export
diagnostics.cmp <- function(object, age = NULL, score = NULL, weights = NULL) {
  if (!isCMP(object)) stop("Wrong object. Please provide object from class 'cnormCMP'.")

  n_obs          <- attr(object$result, "N")
  n_params       <- length(object$result$par)
  log_likelihood <- -object$result$value
  AIC            <- 2 * n_params - 2 * log_likelihood
  BIC            <- n_params * log(n_obs) - 2 * log_likelihood

  mu_estimates <- object$mu_est
  nu_estimates <- object$nu_est
  n_mu <- length(mu_estimates)
  n_nu <- length(nu_estimates)

  se <- object$se
  if (is.null(se) || length(se) != n_mu + n_nu) {
    se <- rep(NA_real_, n_mu + n_nu)
  }
  mu_se <- se[seq_len(n_mu)]
  nu_se <- if (n_nu > 0L) se[n_mu + seq_len(n_nu)] else NULL

  zfun <- function(est, s) ifelse(is.na(s) | s == 0, NA_real_, est / s)
  pfun <- function(z) ifelse(is.na(z), NA_real_, 2 * stats::pnorm(-abs(z)))

  mu_z_values <- zfun(mu_estimates, mu_se)
  mu_p_values <- pfun(mu_z_values)
  nu_z_values <- if (n_nu > 0L) zfun(nu_estimates, nu_se) else NULL
  nu_p_values <- if (n_nu > 0L) pfun(nu_z_values) else NULL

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
  optim_message <- object$result$message %||% NA_character_
  max_abs_gradient <- attr(object$result, "max_abs_gradient") %||% NA_real_

  hessian_cond <- attr(object$result, "hessian_cond")
  if (is.null(hessian_cond) && !is.null(object$result$hessian)) {
    hessian_cond <- tryCatch({
      ev <- eigen(object$result$hessian, symmetric = TRUE, only.values = TRUE)$values
      if (min(ev) > 0) max(ev) / min(ev) else Inf
    }, error = function(e) NA_real_)
  }
  if (is.null(hessian_cond)) hessian_cond <- NA_real_

  R2 <- NA_real_; rmse <- NA_real_; bias <- NA_real_
  note <- NULL; calibration <- NULL

  if (!is.null(age) && !is.null(score)) {
    mf   <- .cnorm_manifest_fit(object, age, score, weights)
    R2   <- mf$R2; rmse <- mf$rmse; bias <- mf$bias

    keep <- is.finite(age) & is.finite(score)
    if (!is.null(weights)) keep <- keep & is.finite(weights)
    age_c   <- age[keep]
    score_c <- score[keep]

    res <- residuals.cnormCMP(object, age_c, score_c, type = "z")
    grp <- cmp_age_groups(age_c)
    calibration <- do.call(rbind, lapply(split(seq_along(res), grp), function(ix) {
      data.frame(age = mean(age_c[ix]),
                 n = length(ix),
                 mean_z = mean(res[ix], na.rm = TRUE),
                 sd_z = stats::sd(res[ix], na.rm = TRUE))
    }))
    rownames(calibration) <- NULL
  } else {
    note <- "No age and raw scores provided. Cannot calculate R2, RMSE, bias and calibration."
  }

  list(
    mu_degree = object$mu_degree, nu_degree = object$nu_degree,
    nu = object$nu, max_score = object$max_score,
    n_obs = n_obs, n_params = n_params,
    log_likelihood = log_likelihood, AIC = AIC, BIC = BIC,
    R2 = R2, rmse = rmse, bias = bias, calibration = calibration,
    mu_estimates = mu_estimates, nu_estimates = nu_estimates,
    mu_se = mu_se, nu_se = nu_se,
    mu_z_values = mu_z_values, nu_z_values = nu_z_values,
    mu_p_values = mu_p_values, nu_p_values = nu_p_values,
    converged = converged, n_evaluations = n_evaluations,
    max_abs_gradient = max_abs_gradient, hessian_cond = hessian_cond,
    nu_at_bound = isTRUE(object$at_bound),
    message = message, optim_message = optim_message, note = note
  )
}

#' Predict Norm Scores from Raw Scores (CMP model)
#'
#' Calculates norm scores, z-scores, or percentile ranks from raw scores, age,
#' and a fitted \code{cnormCMP} model. Supports \code{(age, score)},
#' \code{newdata}, or zero arguments (in-sample).
#'
#' @param object A fitted model object of class \code{"cnormCMP"}.
#' @param ... Additional arguments: \code{age}, \code{score}, \code{newdata},
#'   \code{range} (default 3), \code{mid_p} (default TRUE), and \code{type}
#'   (\code{"norm"}, \code{"z"}, or \code{"percentile"}).
#' @return Numeric vector of norm scores, z-scores, or percentile ranks.
#' @export
#' @family predict
predict.cnormCMP <- function(object, ...) {
  model <- object
  if (!isCMP(model)) stop("Wrong object. Please provide object from class 'cnormCMP'.")

  args   <- list(...)
  parsed <- .cnorm_extract_predict_args(model, args)
  age    <- parsed$age
  score  <- parsed$score
  range  <- parsed$range
  type   <- parsed$type
  mid_p  <- if ("mid_p" %in% names(args)) isTRUE(args$mid_p) else TRUE

  if (is.null(age) || is.null(score)) {
    stop("Both 'age' and 'score' must be provided (or supply 'newdata').")
  }
  if (!is.numeric(age) || !is.numeric(score)) {
    stop("'age' and 'score' must be numeric vectors.")
  }
  if (length(age) != length(score)) {
    stop("The lengths of 'age' and 'score' must be the same.")
  }
  if (any(score < 0, na.rm = TRUE)) {
    stop("'score' contains negative values. Raw scores must be non-negative counts.")
  }
  if (is.null(range) || !is.numeric(range) || length(range) != 1L || is.na(range) || range <= 0) {
    stop("'range' must be a single positive number (or Inf).")
  }

  if (any(abs(score - round(score)) > 1e-8, na.rm = TRUE)) {
    warning("Non-integer raw scores were rounded; the CMP model is defined for counts.")
  }
  score <- round(score)

  o <- cmp_opts(model)
  if (!is.null(o$max_score) && any(score > o$max_score, na.rm = TRUE)) {
    warning("Some raw scores exceed 'max_score' (", o$max_score,
            ") of the right-truncated model; they receive the highest percentile.")
  }

  predictions <- predictCoefficients_cmp(model, age)
  cp <- cmp_cum_pmf(score, mu = predictions$mu, nu = predictions$nu,
                    tol = o$tol, max_terms = o$max_terms, max_score = o$max_score)

  descend <- isTRUE(attr(model$result, "descend"))
  percentiles <- if (mid_p) {
    p_asc <- cp$cdf_prev + 0.5 * cp$pmf
    if (descend) 1 - p_asc else p_asc
  } else {
    if (descend) 1 - cp$cdf_prev else cp$cdf
  }
  percentiles[!cp$ok] <- NA_real_

  failed <- !cp$ok & is.finite(age) & is.finite(score)
  if (any(failed)) {
    warning("The CMP series did not converge for ", sum(failed),
            " case(s); NA returned. Consider increasing 'max_terms' in cnorm.cmp().")
  }

  if (type == "percentile") return(percentiles * 100)

  percentiles_c <- pmin(pmax(percentiles, 1e-12), 1 - 1e-12)
  z_scores <- pmin(pmax(stats::qnorm(percentiles_c), -range), range)
  if (type == "z") return(z_scores)

  mScale  <- attr(model$result, "scaleMean")
  sdScale <- attr(model$result, "scaleSD")
  if (!is.na(mScale) && !is.na(sdScale)) mScale + sdScale * z_scores else percentiles * 100
}
