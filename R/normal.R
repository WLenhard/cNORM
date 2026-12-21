# ===========================================================================
# Normal (Gaussian) regression for continuous norming (parametric cNORM)
# ===========================================================================

#' Fit a Normal (Gaussian) Regression Model for Continuous Norming
#'
#' Fits a parametric two-parameter Normal (Gaussian) regression model for
#' continuous norm score modeling, where the location parameter \eqn{\mu} (mean)
#' and scale parameter \eqn{\sigma} (standard deviation, log link) vary smoothly
#' as polynomial functions of age or another continuous predictor.
#'
#' @param age Numeric vector of predictor values (typically age).
#' @param score Numeric vector of response values (raw test scores), same length
#'   as \code{age}. Unrestricted range (may include zeros and negative values).
#' @param weights Optional numeric vector of non-negative observation weights.
#' @param mu_degree Non-negative integer polynomial degree for \code{mu(age)} (default 3).
#' @param sigma_degree Non-negative integer (or NULL for 0 / homoscedastic) polynomial
#'   degree for \code{log(sigma(age))} (default 2).
#' @param control Optional control list passed to \code{\link[stats]{optim}}
#'   (defaults: \code{factr = 1e4}, \code{maxit = n_param * 200},
#'   \code{lmm = min(n_param, 20)}).
#' @param scale Norm scale specification: \code{"T"} (default), \code{"IQ"},
#'   \code{"z"}, \code{"percentile"}, or \code{c(M, SD)}.
#' @param plot Logical; display diagnostic percentile plot (default \code{TRUE}).
#' @param descend Logical; if \code{TRUE}, lower raw scores receive higher norm
#'   scores (e.g., reaction times or error scales). Default \code{FALSE}.
#'
#' @return An object of class \code{c("cnormNormal", "cnormFit")} containing
#'   \code{mu_est}, \code{sigma_est}, \code{se}, \code{vcov}, \code{mu_degree},
#'   \code{sigma_degree}, \code{at_bound}, \code{descend}, \code{data}, and
#'   \code{result}.
#'
#' @details
#' Parameters are estimated via maximum likelihood using L-BFGS-B with analytic
#' gradients in a QR-orthogonalized polynomial basis for numerical stability;
#' returned coefficients (\code{mu_est}, \code{sigma_est}), standard errors
#' (\code{se}), and covariance matrix (\code{vcov}) are mapped back onto the
#' standard raw polynomial scale in standardized age.
#'
#' @seealso \code{\link{cnorm}}, \code{\link{autoselect.normal}},
#'   \code{\link{cnorm.shash}}, \code{\link{normTable.normal}}
#' @examples
#' \dontrun{
#' model <- cnorm.normal(age = ppvt$age, score = ppvt$raw)
#' summary(model)
#' }
#' @author Wolfgang Lenhard
#' @export
cnorm.normal <- function(age,
                         score,
                         weights = NULL,
                         mu_degree = 3,
                         sigma_degree = 2,
                         control = NULL,
                         scale = "T",
                         plot = TRUE,
                         descend = FALSE) {
  if (is.null(mu_degree) || !is.numeric(mu_degree) || length(mu_degree) != 1L ||
      !is.finite(mu_degree) || mu_degree < 0 || mu_degree != round(mu_degree)) {
    stop("'mu_degree' must be a non-negative integer.")
  }
  mu_degree <- as.integer(mu_degree)

  if (is.null(sigma_degree)) {
    sigma_degree <- 0L
  } else if (!is.numeric(sigma_degree) || length(sigma_degree) != 1L ||
             !is.finite(sigma_degree) || sigma_degree < 0 ||
             sigma_degree != round(sigma_degree)) {
    stop("'sigma_degree' must be a non-negative integer or NULL.")
  } else {
    sigma_degree <- as.integer(sigma_degree)
  }

  sc <- .cnorm_resolve_scale(scale)
  cleaned <- .cnorm_prepare_parametric(
    age = age, score = score, weights = weights,
    max_degree = max(mu_degree, sigma_degree)
  )
  age     <- cleaned$age
  score   <- cleaned$score
  weights <- cleaned$weights

  age_mean <- mean(age)
  age_sd   <- stats::sd(age)
  age_std  <- if (is.finite(age_sd) && age_sd > 0) (age - age_mean) / age_sd else rep(0, length(age))

  # QR-orthogonalized design matrices
  b_mu    <- .cnorm_qr_basis(.cnorm_poly_design(age_std, mu_degree))
  b_sigma <- .cnorm_qr_basis(.cnorm_poly_design(age_std, sigma_degree))
  Z_mu    <- b_mu$Z
  Z_sigma <- b_sigma$Z

  # Constant start in raw basis is identical in QR basis (first col of Z is 1)
  initial_params <- c(
    mean(score), rep(0, mu_degree),
    log(stats::sd(score)), rep(0, sigma_degree)
  )

  n_param <- length(initial_params)
  control_defaults <- list(factr = 1e4, maxit = n_param * 200L, lmm = min(n_param, 20L))
  control <- if (is.null(control)) control_defaults else utils::modifyList(control_defaults, control)

  # Optimize in QR basis; log(sigma) is clamped to [-10, 10] inside likelihood/gradient
  result <- tryCatch({
    stats::optim(
      initial_params,
      log_likelihood_normal,
      gr      = gradient_normal,
      X_mu    = Z_mu,
      X_sigma = Z_sigma,
      y       = score,
      weights = weights,
      method  = "L-BFGS-B",
      hessian = TRUE,
      control = control
    )
  }, error = function(e) {
    message("First optimization attempt failed. Trying with different parameters...")
    s_robust <- stats::mad(score)
    if (!is.finite(s_robust) || s_robust <= 0) s_robust <- stats::sd(score)
    retry_par <- c(stats::median(score), rep(0, mu_degree),
                   log(s_robust), rep(0, sigma_degree))
    retry_ctrl <- control
    retry_ctrl$factr <- if (is.null(retry_ctrl$factr)) 1e5 else retry_ctrl$factr * 10
    retry_ctrl$maxit <- if (is.null(retry_ctrl$maxit)) 1000L else retry_ctrl$maxit * 2L
    stats::optim(
      retry_par,
      log_likelihood_normal,
      gr      = gradient_normal,
      X_mu    = Z_mu,
      X_sigma = Z_sigma,
      y       = score,
      weights = weights,
      method  = "L-BFGS-B",
      hessian = TRUE,
      control = retry_ctrl
    )
  })

  if (result$convergence != 0) {
    warning("Optimization did not converge (code: ", result$convergence,
            "). Consider adjusting control parameters or polynomial degrees.")
  }

  # Back-transform coefficients & covariance to raw standardized-age polynomial scale
  p_names <- c(
    paste0("mu_", 0:mu_degree),
    paste0("log(sigma)_", 0:sigma_degree)
  )
  bt <- .cnorm_qr_backtransform(
    par_Z       = result$par,
    hessian_Z   = result$hessian,
    bases       = list(mu = b_mu, sigma = b_sigma),
    param_names = p_names
  )
  result$hessian <- bt$hessian_Z
  result$gradient <- gradient_normal(
    result$par, X_mu = Z_mu, X_sigma = Z_sigma, y = score, weights = weights
  )

  # Check whether log(sigma) predictor reached clamp bounds at observed ages
  n_mu <- ncol(Z_mu)
  eta_sigma_obs <- drop(Z_sigma %*% result$par[n_mu + seq_len(ncol(Z_sigma))])
  at_bound <- any(eta_sigma_obs <= -10 + 1e-6 | eta_sigma_obs >= 10 - 1e-6)
  if (at_bound) {
    warning("The predictor of log(sigma) reached its admissible bounds [-10, 10] at observed ages. ",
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
  attr(result, "descend")          <- isTRUE(descend)
  attr(result, "max_abs_gradient") <- max(abs(result$gradient), na.rm = TRUE)
  attr(result, "hessian_cond")     <- bt$hessian_cond

  model <- list(
    mu_est       = bt$est$mu,
    sigma_est    = bt$est$sigma,
    se           = bt$se,
    vcov         = bt$vcov,
    mu_degree    = mu_degree,
    sigma_degree = sigma_degree,
    at_bound     = at_bound,
    descend      = isTRUE(descend),
    data         = cleaned$data,
    result       = result
  )
  class(model) <- c("cnormNormal", "cnormFit")

  if (plot) {
    print(plot.cnormNormal(model, age, score, weights = weights))
  }
  model
}

#' Negative log-likelihood for a Normal regression model
#' @param params Parameter vector (mu coefficients followed by log-sigma coefficients).
#' @param X_mu Design matrix for location parameter.
#' @param X_sigma Design matrix for log-scale parameter.
#' @param y Response vector.
#' @param weights Optional observation weights.
#' @return Negative log-likelihood scalar.
#' @keywords internal
log_likelihood_normal <- function(params, X_mu, X_sigma, y, weights = NULL) {
  n_mu    <- ncol(X_mu)
  n_sigma <- ncol(X_sigma)

  mu        <- drop(X_mu %*% params[seq_len(n_mu)])
  log_sigma <- pmin.int(pmax.int(drop(X_sigma %*% params[n_mu + seq_len(n_sigma)]), -10), 10)
  sigma     <- exp(log_sigma)

  if (is.null(weights)) weights <- 1

  z <- (y - mu) / sigma
  log_densities <- -log_sigma - 0.918938533204673 - 0.5 * z * z

  bad <- !is.finite(log_densities)
  if (any(bad)) {
    if (anyNA(log_densities)) return(1e10)
    log_densities[bad] <- -1e6
  }

  loglik <- sum(weights * log_densities)
  if (!is.finite(loglik)) return(1e10)
  -loglik
}

#' Analytic gradient of the negative log-likelihood for a Normal regression model
#' @inheritParams log_likelihood_normal
#' @return Numeric gradient vector.
#' @keywords internal
gradient_normal <- function(params, X_mu, X_sigma, y, weights = NULL) {
  n_mu    <- ncol(X_mu)
  n_sigma <- ncol(X_sigma)

  mu         <- drop(X_mu %*% params[seq_len(n_mu)])
  eta_sigma  <- drop(X_sigma %*% params[n_mu + seq_len(n_sigma)])
  sigma_free <- (eta_sigma > -10) & (eta_sigma < 10)
  sigma      <- exp(pmin.int(pmax.int(eta_sigma, -10), 10))

  if (is.null(weights)) weights <- 1

  z      <- (y - mu) / sigma
  d_mu   <- z / sigma
  d_lsig <- z * z - 1

  ok <- is.finite(d_mu) & is.finite(d_lsig)
  d_mu[!ok]   <- 0
  d_lsig[!ok] <- 0
  d_lsig <- d_lsig * sigma_free

  grad <- c(
    -drop(crossprod(X_mu, weights * d_mu)),
    -drop(crossprod(X_sigma, weights * d_lsig))
  )
  grad[!is.finite(grad)] <- 0
  grad
}

#' Predict parameters for a Normal regression model
#' @param model An object of class "cnormNormal".
#' @param ages Numeric vector of ages.
#' @return Data frame with columns \code{age}, \code{mu}, \code{sigma}.
#' @keywords internal
predictCoefficients_normal <- function(model, ages) {
  if (!isNormal(model)) {
    stop("Wrong object. Please provide object from class 'cnormNormal'.")
  }
  age_sd <- attr(model$result, "age_sd")
  ages_std <- if (is.finite(age_sd) && age_sd > 0) {
    (ages - attr(model$result, "age_mean")) / age_sd
  } else {
    rep(0, length(ages))
  }

  X_mu_new    <- .cnorm_poly_design(ages_std, model$mu_degree)
  X_sigma_new <- .cnorm_poly_design(ages_std, model$sigma_degree)

  mu        <- drop(X_mu_new %*% model$mu_est)
  log_sigma <- pmin(pmax(drop(X_sigma_new %*% model$sigma_est), -10), 10)
  sigma     <- exp(log_sigma)

  data.frame(age = ages, mu = as.vector(mu), sigma = as.vector(sigma))
}

#' Plot Normal Regression Model with Data and Percentile Lines
#'
#' @param x A fitted model object of class \code{"cnormNormal"}.
#' @param ... Additional arguments including \code{age}, \code{score},
#'   \code{weights}, \code{percentiles}, \code{points}. If \code{age} and
#'   \code{score} are omitted, stored training data are used.
#' @return A \code{ggplot} object.
#' @export
plot.cnormNormal <- function(x, ...) {
  if (!isNormal(x)) {
    stop("Wrong object. Please provide object from class 'cnormNormal'.")
  }
  .cnorm_plot_parametric(
    model = x,
    args  = list(...),
    title = "Percentile Plot (Normal Model)",
    quantile_fn = function(pred_ages, q_probs) {
      preds <- predictCoefficients_normal(x, pred_ages)
      do.call(cbind, lapply(q_probs, function(p) stats::qnorm(p, mean = preds$mu, sd = preds$sigma)))
    },
    discrete = FALSE
  )
}

#' Print method for Normal model objects
#' @param x A \code{cnormNormal} object.
#' @param ... Additional arguments (unused).
#' @export
print.cnormNormal <- function(x, ...) {
  cat("Normal Regression Model for Continuous Norming\n")
  cat("==============================================\n\n")
  cat("Model Parameters:\n")
  cat("- Location (mu) polynomial degree:", x$mu_degree, "\n")
  if (is.null(x$sigma_degree) || x$sigma_degree == 0L) {
    cat("- Scale (sigma): Constant across age (degree 0)\n")
  } else {
    cat("- Scale (sigma) polynomial degree:", x$sigma_degree, "\n")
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

#' Automatic model selection for Normal continuous norming via BIC
#'
#' Selects polynomial degrees for \eqn{\mu} and \eqn{\sigma} in
#' \code{\link{cnorm.normal}} by minimizing BIC over the candidate grid.
#'
#' @param age,score Numeric vectors of predictor and response values.
#' @param weights Optional numeric vector of observation weights.
#' @param max_mu,max_sigma Maximum polynomial degrees (defaults: 5, 3).
#' @param min_mu,min_sigma Minimum polynomial degrees (defaults: 1, 0).
#' @param control Optional control list passed to \code{\link[stats]{optim}}.
#' @param scale Norm scale (default \code{"T"}).
#' @param parallel Logical; attempt parallel execution (default \code{TRUE}).
#' @param n_cores Optional number of cores (defaults to logical cores minus one).
#' @param plot Logical; plot the selected model (default \code{TRUE}).
#' @param verbose Logical; print progress (default \code{TRUE}).
#' @param descend Logical; descending raw-score scale (default \code{FALSE}).
#' @return Selected \code{cnormNormal} model with \code{$selection} metadata.
#' @seealso \code{\link{cnorm.normal}}, \code{\link{autoselect.shash}}, \code{\link{autoselect.betabinomial}}
#' @export
autoselect.normal <- function(age,
                              score,
                              weights   = NULL,
                              max_mu    = 5,
                              max_sigma = 3,
                              min_mu    = 1,
                              min_sigma = 0,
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
  if (!all(is.finite(c(min_mu, max_mu, min_sigma, max_sigma))) ||
      any(c(min_mu, max_mu, min_sigma, max_sigma) != round(c(min_mu, max_mu, min_sigma, max_sigma))))
    stop("The degree limits must be finite integers.")
  if (max_mu < min_mu) stop("'max_mu' must be >= 'min_mu'.")
  if (max_sigma < min_sigma) stop("'max_sigma' must be >= 'min_sigma'.")
  if (min_mu < 0 || min_sigma < 0) stop("Minimum degrees must be >= 0.")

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

  grid <- expand.grid(mu = min_mu:max_mu, sigma = min_sigma:max_sigma, KEEP.OUT.ATTRS = FALSE)
  pairs <- lapply(seq_len(nrow(grid)), function(i) c(grid$mu[i], grid$sigma[i]))

  if (verbose) {
    cat(sprintf("Search grid: %d candidate models (mu %d:%d, sigma %d:%d).\n",
                length(pairs), min_mu, max_mu, min_sigma, max_sigma))
    utils::flush.console()
  }

  fmt_sigma <- function(s) if (s == 0L) "0 (const)" else as.character(s)

  fit_worker <- function(p) {
    cnorm_fn <- if (exists("cnorm.normal", mode = "function")) get("cnorm.normal", mode = "function")
    else get("cnorm.normal", envir = asNamespace("cNORM"))
    diag_fn  <- if (exists("diagnostics.normal", mode = "function")) get("diagnostics.normal", mode = "function")
    else get("diagnostics.normal", envir = asNamespace("cNORM"))

    tryCatch({
      m <- suppressMessages(suppressWarnings(
        cnorm_fn(age = age, score = score, weights = weights,
                 mu_degree = p[1L], sigma_degree = p[2L],
                 control = control, scale = scale, plot = FALSE, descend = descend)
      ))
      d <- diag_fn(m)
      list(mu = p[1L], sigma = p[2L], model = m,
           BIC = if (is.finite(d$BIC)) d$BIC else Inf,
           AIC = d$AIC, logLik = d$log_likelihood,
           converged = isTRUE(d$converged),
           at_bound  = isTRUE(m$at_bound),
           status = if (!is.finite(d$BIC)) "error"
           else if (!isTRUE(d$converged)) "not_converged" else "ok",
           message = NA_character_)
    }, error = function(e) {
      list(mu = p[1L], sigma = p[2L], model = NULL,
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
        if (isTRUE(r$at_bound)) "  (sigma at boundary)" else ""
      )
    }
    cat(sprintf("  mu=%d, sigma=%s : BIC = %s%s\n",
                r$mu, fmt_sigma(r$sigma), formatC(r$BIC, digits = 3, format = "f"), tag))
    utils::flush.console()
  }

  all_res <- .cnorm_grid_search(
    pairs       = pairs,
    fit_worker  = fit_worker,
    report_fn   = report_fn,
    check_fns   = c("cnorm.normal", "diagnostics.normal"),
    export_vars = c("age", "score", "weights", "control", "scale", "descend"),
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
      warning("No candidate model converged cleanly with log(sigma) inside its admissible range. ",
              "The best converged candidate was selected; inspect $selection$evaluated and consider lower degrees.")
    } else {
      pool <- which(status != "error" & is.finite(bics))
      warning("No candidate model converged strictly. ",
              "The best remaining candidate was selected; inspect $selection$evaluated and consider lower degrees.")
    }
  }
  current <- all_res[[pool[which.min(bics[pool])]]]

  evaluated <- do.call(rbind, lapply(all_res, function(r) {
    data.frame(mu = r$mu, sigma = r$sigma, BIC = r$BIC, AIC = r$AIC,
               logLik = r$logLik, converged = r$converged, at_bound = r$at_bound,
               status = r$status, message = r$message, stringsAsFactors = FALSE)
  }))
  evaluated <- evaluated[order(evaluated$BIC), , drop = FALSE]
  rownames(evaluated) <- NULL

  if (verbose) {
    cat(sprintf("\nSelected model: mu=%d, sigma=%s (BIC = %.3f)\n",
                current$mu, fmt_sigma(current$sigma), current$BIC))
  }

  final_model <- current$model
  final_model$selection <- list(
    evaluated = evaluated,
    selected  = list(mu_degree = current$mu, sigma_degree = current$sigma, BIC = current$BIC)
  )

  if (plot) print(plot(final_model, age = age, score = score, weights = weights))
  final_model
}

#' Calculate Norm Tables for Normal Regression Model
#'
#' Generates norm tables for specific ages based on a fitted \code{cnormNormal} model.
#'
#' @param model Fitted model object of class \code{"cnormNormal"} (also accepts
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
normTable.normal <- function(model,
                             ages,
                             start = NULL,
                             end = NULL,
                             step = 1,
                             CI = .9,
                             reliability = NULL,
                             range = 3,
                             minRaw = NULL,
                             maxRaw = NULL) {
  if (is.numeric(model) && isNormal(ages)) {
    tmp <- model; model <- ages; ages <- tmp
  }
  if (!isNormal(model)) stop("Wrong object. Please provide object from class 'cnormNormal'.")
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
  predictions <- predictCoefficients_normal(model, ages)
  x <- seq(from = start, to = end, by = step)

  mScale  <- attr(model$result, "scaleMean")
  sdScale <- attr(model$result, "scaleSD")
  descend <- isTRUE(attr(model$result, "descend"))
  z_max   <- stats::qnorm(1 - 1e-12)

  result <- vector("list", length(ages))
  for (k in seq_along(ages)) {
    mu_k    <- predictions$mu[k]
    sigma_k <- predictions$sigma[k]

    Px  <- stats::dnorm(x, mean = mu_k, sd = sigma_k) * step
    cum <- stats::pnorm(x, mean = mu_k, sd = sigma_k)
    z_raw <- (x - mu_k) / sigma_k
    if (descend) {
      perc <- stats::pnorm(x, mean = mu_k, sd = sigma_k, lower.tail = FALSE)
      z    <- pmin(pmax(-z_raw, -z_max), z_max)
    } else {
      perc <- cum
      z    <- pmin(pmax(z_raw, -z_max), z_max)
    }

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


#' Diagnostic Statistics for Normal Continuous Norming Model
#'
#' @param object An object of class \code{"cnormNormal"}.
#' @param age Optional numeric vector of ages.
#' @param score Optional numeric vector of raw scores.
#' @param weights Optional numeric vector of observation weights.
#' @return List of diagnostic statistics.
#' @export
diagnostics.normal <- function(object, age = NULL, score = NULL, weights = NULL) {
  if (!isNormal(object)) stop("Wrong object. Please provide object from class 'cnormNormal'.")

  n_obs          <- attr(object$result, "N")
  n_params       <- length(object$result$par)
  log_likelihood <- -object$result$value
  AIC            <- 2 * n_params - 2 * log_likelihood
  BIC            <- n_params * log(n_obs) - 2 * log_likelihood

  mu_estimates    <- object$mu_est
  sigma_estimates <- object$sigma_est
  n_mu    <- length(mu_estimates)
  n_sigma <- length(sigma_estimates)

  se <- object$se
  if (is.null(se) || length(se) != n_mu + n_sigma) {
    se <- rep(NA_real_, n_mu + n_sigma)
  }
  mu_se    <- se[seq_len(n_mu)]
  sigma_se <- se[n_mu + seq_len(n_sigma)]

  zfun <- function(est, s) ifelse(is.na(s) | s == 0, NA_real_, est / s)
  pfun <- function(z) ifelse(is.na(z), NA_real_, 2 * stats::pnorm(-abs(z)))

  mu_z_values    <- zfun(mu_estimates, mu_se)
  sigma_z_values <- zfun(sigma_estimates, sigma_se)
  mu_p_values    <- pfun(mu_z_values)
  sigma_p_values <- pfun(sigma_z_values)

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
    n_obs = n_obs, n_params = n_params,
    log_likelihood = log_likelihood, AIC = AIC, BIC = BIC,
    R2 = R2, rmse = rmse, bias = bias,
    mu_estimates = mu_estimates, sigma_estimates = sigma_estimates,
    mu_se = mu_se, sigma_se = sigma_se,
    mu_z_values = mu_z_values, sigma_z_values = sigma_z_values,
    mu_p_values = mu_p_values, sigma_p_values = sigma_p_values,
    converged = converged, n_evaluations = n_evaluations,
    max_gradient = max_abs_gradient, max_abs_gradient = max_abs_gradient,
    hessian_cond = hessian_cond, message = message, note = note
  )
}


#' Summarize a Normal Continuous Norming Model
#'
#' @param object An object of class \code{"cnormNormal"}.
#' @param ... Optional \code{age}, \code{score}, \code{weights} for manifest fit metrics.
#' @return Invisibly returns the diagnostics list.
#' @seealso \code{\link{cnorm.normal}}, \code{\link{diagnostics.normal}}
#' @export
summary.cnormNormal <- function(object, ...) {
  args <- list(...)
  age     <- if ("age"     %in% names(args)) args$age     else if (length(args) >= 1L) args[[1L]] else NULL
  score   <- if ("score"   %in% names(args)) args$score   else if (length(args) >= 2L) args[[2L]] else NULL
  weights <- if ("weights" %in% names(args)) args$weights else if (length(args) >= 3L) args[[3L]] else NULL

  diag <- diagnostics.normal(object, age, score, weights)

  cat("Normal Continuous Norming Model\n")
  cat("-------------------------------\n")
  cat("Polynomial degrees:\n")
  cat("  Location (mu):", diag$mu_degree, "\n")
  if (is.null(diag$sigma_degree) || diag$sigma_degree == 0L) {
    cat("  Scale (sigma): 0 (constant across age)\n")
  } else {
    cat("  Scale (sigma):", diag$sigma_degree, "\n")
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

  cat("Parameter Estimates:\n")
  cat("Location (mu) parameters:\n")
  mu_table <- data.frame(
    Estimate = diag$mu_estimates, `Std. Error` = diag$mu_se,
    `z value` = diag$mu_z_values, `Pr(>|z|)` = diag$mu_p_values,
    check.names = FALSE
  )
  rownames(mu_table) <- paste0("mu_", seq_along(diag$mu_estimates) - 1L)
  print(mu_table, digits = 4)
  cat("\nScale (sigma) parameters:\n")
  sigma_table <- data.frame(
    Estimate = diag$sigma_estimates, `Std. Error` = diag$sigma_se,
    `z value` = diag$sigma_z_values, `Pr(>|z|)` = diag$sigma_p_values,
    check.names = FALSE
  )
  rownames(sigma_table) <- paste0("log(sigma)_", seq_along(diag$sigma_estimates) - 1L)
  print(sigma_table, digits = 4)

  invisible(diag)
}

#' Predict Norm Scores from Raw Scores for a Normal Model
#'
#' Calculates norm scores, z-scores, or percentile ranks from raw scores, age,
#' and a fitted \code{cnormNormal} model. Supports \code{(age, score)},
#' \code{newdata}, or zero arguments (in-sample).
#'
#' @param object A fitted model object of class \code{"cnormNormal"}.
#' @param ... Additional arguments: \code{age}, \code{score}, \code{newdata},
#'   \code{range} (default 3), and \code{type} (\code{"norm"}, \code{"z"},
#'   or \code{"percentile"}).
#' @return Numeric vector of norm scores, z-scores, or percentile ranks.
#' @export
#' @family predict
predict.cnormNormal <- function(object, ...) {
  if (!isNormal(object)) stop("Wrong object. Please provide object from class 'cnormNormal'.")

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

  predictions <- predictCoefficients_normal(object, age)
  z_raw <- (score - predictions$mu) / predictions$sigma
  if (isTRUE(attr(object$result, "descend"))) z_raw <- -z_raw

  if (type == "percentile") return(stats::pnorm(z_raw) * 100)

  z_scores <- pmin(pmax(z_raw, -range), range)
  if (type == "z") return(z_scores)

  mScale  <- attr(object$result, "scaleMean")
  sdScale <- attr(object$result, "scaleSD")
  if (!is.na(mScale) && !is.na(sdScale)) mScale + sdScale * z_scores else stats::pnorm(z_raw) * 100
}
