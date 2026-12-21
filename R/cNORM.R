#' cNORM: Continuous Norming
#'
#' The package provides methods for generating regression-based continuous standard
#' scores, e.g., for psychometric test development, biometrics (such as physiological
#' growth curves), and screenings in the medical domain. It includes a distribution-free
#' approach based on Taylor polynomials as well as parametric modeling with
#' beta-binomial, Conway-Maxwell-Poisson (CMP), Poisson, Normal (Gaussian), and
#' Sinh-Arcsinh (SHASH) distributions. All approaches can be accessed through the
#' unified \code{\link{cnorm}} interface using formula notation (\code{raw ~ age}).
#'
#' Conventional methods for producing test norm score tables are often plagued with
#' "jumps" or "gaps" (i.e., discontinuities) in norm tables and low confidence for
#' assessing extreme scores. The continuous norming method introduced by A. Lenhard et
#' al. (2016, <doi:10.1177/1073191116656437>; 2019, <doi:10.1371/journal.pone.0222279>)
#' addresses these problems and also has the added advantage of not requiring assumptions
#' about the distribution of the raw data: The norm scores are established from raw data
#' by modeling the latter as a function of both percentile scores and an explanatory
#' variable (e.g., age). The method minimizes bias arising from sampling and measurement
#' error, while handling marked deviations from normality — such as are commonplace in
#' clinical samples.
#'
#' Conducting distribution-free analysis consists of four steps (functions in brackets):
#' \enumerate{
#'   \item Data preparation (\code{\link{rankByGroup}}, \code{\link{rankBySlidingWindow}},
#'   \code{\link{computePowers}})
#'   \item Establishing the regression model and selecting the parameters (\code{\link{bestModel}},
#'   \code{\link{printSubset}}, \code{\link{plotSubset}}, \code{\link{regressionFunction}},
#'   \code{\link{derive}})
#'   \item Validating the model (\code{\link{checkConsistency}}, \code{\link{plotPercentiles}},
#'   \code{\link{plotPercentileSeries}}, \code{\link{plotRaw}}, \code{\link{plotNorm}},
#'   \code{\link{derivationTable}}, \code{\link{plotDerivative}})
#'   \item Generating norm tables and predicting scores (\code{\link{predictNorm}},
#'   \code{\link{predictRaw}}, \code{\link{normTable}}, \code{\link{getNormCurve}},
#'   \code{\link{plotNormCurves}})
#' }
#'
#' For an easy start, you can use the graphical user interface by typing
#' \code{cNORM.GUI()} or \code{cNORM.GUI2()} on the console.
#' Example datasets with large cohorts are available for demonstration purposes
#' (\code{elfe}, \code{ppvt}, \code{speed}, and \code{CDC}). Use
#' \code{model <- cnorm(raw ~ group, data = elfe)} to get a first impression.
#'
#' @references
#' \enumerate{
#'   \item Center for Disease Control and Prevention (2012).
#'   National Health and Nutrition Examination Survey: Questionnaires,
#'   datasets and related documentation. U.S. Department of Health and Human Services
#'   (original source not available anymore).
#'   \item Gary, S., Lenhard, W., Lenhard, A., & Herzberg, D. (2023). A tutorial on automatic post-stratification and weighting in conventional and regression-based norming of psychometric tests. Behavior Research Methods. https://doi.org/10.3758/s13428-023-02207-0
#'   \item Gary, S., Lenhard, A., Lenhard, W., & Herzberg, D. S. (2023). Reducing the Bias of Norm Scores in Non-Representative Samples: Weighting as an Adjunct to Continuous Norming Methods. Assessment, 30(8), 2491-2509. https://doi.org/10.1177/10731911231153832
#'   \item Lenhard, W., & Lenhard, A. (2021). Improvement of Norm Score Quality via Regression-Based
#'   Continuous Norming. Educational and Psychological Measurement, 81(2), 229-261.
#'   doi: 10.1177/0013164420928457
#'   \item Lenhard, A., Lenhard, W., Gary, S. (2019). Continuous norming of psychometric tests:
#'   A simulation study of parametric and semi-parametric approaches.
#'   PLoS ONE, 14(9), e0222279. doi: 10.1371/journal.pone.0222279
#'   \item Lenhard, A., Lenhard, W., Suggate, S. & Segerer, R. (2016). A continuous solution to
#'   the norming problem. Assessment, 25(1), 112-125. doi: 10.1177/1073191116656437
#'   \item Lenhard, A., Lenhard, W., Segerer, R. & Suggate, S. (2015). Peabody Picture Vocabulary
#'   Test - Revision IV (German Adaption). Frankfurt a. M.: Pearson Assessment.
#'   \item Lenhard, W. & Schneider, W. (2006). ELFE 1-6 - Ein Leseverstaendnistest fuer Erst- bis
#'   Sechstklaessler. Goettingen: Hogrefe.
#' }
#' @author Wolfgang Lenhard, Alexandra Lenhard and Sebastian Gary
#' @keywords Psychometrics Biometrics Test Development Regression Based Norming
#' @seealso \code{\link{cnorm}}, \code{\link{cNORM.GUI}}, \code{\link{cNORM.GUI2}}
#' @examples
#' \dontrun{
#' # Distribution-free model via formula notation
#' results <- cnorm(raw ~ group, data = elfe)
#'
#' # Parametric models via the unified family parameter
#' m_bb   <- cnorm(raw ~ group, data = elfe, family = "betabinomial", n = 28)
#' m_sh   <- cnorm(raw ~ age, data = ppvt, family = "shash", mu_degree = 3)
#' m_cmp  <- cnorm(fluency ~ age, data = speed, family = "cmp", max_score = 75)
#' m_pois <- cnorm(fluency ~ age, data = speed, family = "poisson", max_score = 75)
#' m_norm <- cnorm(raw ~ age, data = ppvt, family = "normal")
#'
#' # Show model fit and plot percentiles
#' print(results)
#' plot(results, "subset")
#' checkConsistency(results)
#'
#' # Generate norm tables
#' normTable(3.75, results, minNorm = 25, maxNorm = 75, step = 0.5)
#' }
"_PACKAGE"


#' Launcher for the graphical user interface of cNORM for distribution free
#' continuous norming
#'
#' @param launch.browser Default TRUE; automatically open browser for GUI
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Launch graphical user interface
#' cNORM.GUI()
#' }
cNORM.GUI <- function(launch.browser = TRUE) {
  packageList <- c("shiny",
                   "shinycssloaders",
                   "foreign",
                   "readxl",
                   "markdown",
                   "rmarkdown")

  missing <- packageList[!sapply(packageList, requireNamespace, quietly = TRUE)]

  if (length(missing) > 0) {
    cat("Additional packages are needed to start the user interface:\n")
    cat(paste("-", missing, collapse = "\n"), "\n")
    cat("\nWould you like to try to install them now?\n")
    installChoice <- menu(c("yes", "no"))

    if (installChoice == 1) {
      utils::install.packages(missing)
    } else {
      stop("Required packages are missing. Unable to start the GUI")
    }
  }

  appDir <- system.file("shiny", "app1", package = "cNORM")
  shiny::runApp(appDir, display.mode = "normal", launch.browser = launch.browser)
}

#' Launch the cNORM Parametric Modeling Shiny Application
#'
#' @param launch.browser Logical, whether to launch browser automatically (default: TRUE)
#' @examples
#' \dontrun{
#' # Launch graphical user interface
#' cNORM.GUI2()
#' }
#' @export
cNORM.GUI2 <- function(launch.browser = TRUE) {
  packageList <- c("shiny",
                   "shinycssloaders",
                   "DT",
                   "ggplot2",
                   "foreign",
                   "readxl",
                   "haven")

  missing <- packageList[!sapply(packageList, requireNamespace, quietly = TRUE)]

  if (length(missing) > 0) {
    cat("Additional packages are needed to start the parametric modeling interface:\n")
    cat(paste("-", missing, collapse = "\n"), "\n")
    cat("\nWould you like to try to install them now?\n")
    installChoice <- utils::menu(c("Yes", "No"))

    if (installChoice == 1) {
      cat("\nInstalling packages...\n")
      utils::install.packages(missing)

      still_missing <- missing[!sapply(missing, requireNamespace, quietly = TRUE)]
      if (length(still_missing) > 0) {
        stop(
          "Failed to install: ",
          paste(still_missing, collapse = ", "),
          "\nPlease install manually and try again."
        )
      }
      cat("Installation complete!\n\n")
    } else {
      stop("Required packages are missing. Unable to start the GUI.")
    }
  }

  appDir <- system.file("shiny", "app2", package = "cNORM")

  if (appDir == "") {
    stop("Could not find app directory. Try re-installing `cNORM`.",
         call. = FALSE)
  }

  message("Launching cNORM Parametric Modeling GUI...")
  shiny::runApp(appDir, display.mode = "normal", launch.browser = launch.browser)
}


# ---------------------------------------------------------------------------
# Internal helpers for unified cnorm() interface
# ---------------------------------------------------------------------------

#' Resolve and normalize a cnorm family specification
#' @noRd
.resolve_cnorm_family <- function(family) {
  if (missing(family) || is.null(family)) {
    return("poly")
  }
  if (!is.character(family) || length(family) == 0L) {
    stop("'family' must be a character string naming a supported model family.",
         call. = FALSE)
  }
  # Handle default vector c("poly", "taylor", ...) when passed unmodified
  f <- tolower(trimws(family[1L]))
  aliases <- c(
    poly         = "poly",
    polynomial   = "poly",
    taylor       = "poly",
    betabinomial = "betabinomial",
    `beta-binomial` = "betabinomial",
    bb           = "betabinomial",
    normal       = "normal",
    gaussian     = "normal",
    cmp          = "cmp",
    compoisson   = "cmp",
    poisson      = "poisson",
    shash        = "shash",
    sinharcsinh  = "shash"
  )
  if (!(f %in% names(aliases))) {
    stop(
      "Unknown family '", family[1L], "'. Supported families are: ",
      "'poly' (or 'taylor'), 'betabinomial', 'normal', 'cmp', 'poisson', and 'shash'.",
      call. = FALSE
    )
  }
  unname(aliases[f])
}

#' Parse a cnorm formula (raw ~ age or raw ~ 1) and optional weights
#' @noRd
.parse_cnorm_formula <- function(formula, data = NULL, weights_expr = NULL, env = parent.frame()) {
  if (!is.null(data) && !is.data.frame(data)) {
    data <- as.data.frame(data)
  }


  # Restrict formulas to simple variable names
  if (length(formula) != 3L) {
    stop(
      "Formula must have the form response ~ predictor or response ~ 1.",
      call. = FALSE
    )
  }

  lhs_expr <- formula[[2L]]
  rhs_expr <- formula[[3L]]

  # A variable name must be a symbol, not a function call.
  # Exclude '.' because it has special meaning in R formulas.
  is_simple_name <- function(x) {
    is.symbol(x) && !identical(x, as.name("."))
  }

  # Response must be a simple variable name.
  if (!is_simple_name(lhs_expr)) {
    stop(
      "The response must be a simple variable name ",
      "(e.g., raw ~ age). Transformations are not supported.",
      call. = FALSE
    )
  }

  # Allow either one predictor variable or intercept-only formula raw ~ 1.
  rhs_is_one <- is.numeric(rhs_expr) &&
    length(rhs_expr) == 1L &&
    isTRUE(rhs_expr == 1)

  if (!is_simple_name(rhs_expr) && !rhs_is_one) {
    stop(
      "The right-hand side must be a single variable name ",
      "(e.g., raw ~ age) or 1 for conventional norming. ",
      "Transformations, interactions, and multiple predictors ",
      "are not supported.",
      call. = FALSE
    )
  }

  tt <- stats::terms(formula, data = data)
  if (attr(tt, "response") == 0L) {
    stop("Formula must have a response variable on the left-hand side (e.g., raw ~ age).",
         call. = FALSE)
  }

  term_labels <- attr(tt, "term.labels")
  if (length(term_labels) > 1L) {
    stop(
      "cNORM formulas currently support at most one explanatory variable on the ",
      "right-hand side (e.g., raw ~ age or raw ~ 1). Found: ",
      paste(term_labels, collapse = ", "), ".",
      call. = FALSE
    )
  }

  mf <- stats::model.frame(formula, data = data, na.action = stats::na.pass)
  y <- stats::model.response(mf)
  if (!is.numeric(y)) {
    stop("Response variable '", colnames(mf)[1L], "' must be numeric.", call. = FALSE)
  }

  has_predictor <- length(term_labels) == 1L
  if (has_predictor) {
    x <- mf[[2L]]
    if (!is.numeric(x)) {
      stop("Explanatory variable '", colnames(mf)[2L], "' must be numeric.", call. = FALSE)
    }
    pred_name <- colnames(mf)[2L]
  } else {
    x <- NULL
    pred_name <- NULL
  }

  # Evaluate weights in data (like lm/glm), falling back to caller env,
  # and also accepting a column-name string for legacy cNORM consistency.
  w <- NULL
  if (!is.null(weights_expr)) {
    w <- if (!is.null(data)) {
      eval(weights_expr, envir = data, enclos = env)
    } else {
      eval(weights_expr, envir = env)
    }
    if (is.character(w) && length(w) == 1L) {
      if (!is.null(data) && w %in% colnames(data)) {
        w <- data[[w]]
      } else {
        stop("Weight column '", w, "' not found in 'data'.", call. = FALSE)
      }
    }
  }

  list(
    y = as.numeric(y),
    x = if (is.null(x)) NULL else as.numeric(x),
    weights = w,
    has_predictor = has_predictor,
    var_names = list(response = colnames(mf)[1L], predictor = pred_name)
  )
}

#' Validate and map family-specific ... arguments before dispatching
#' @noRd
.dispatch_parametric <- function(family, fn, age, score, weights, scale,
                                 descend, plot, autoselect, dots) {
  if (is.null(age)) {
    stop(
      "Family '", family, "' requires an explanatory variable (e.g., raw ~ age). ",
      "For single-group conventional norming (raw ~ 1), use family = 'poly'.",
      call. = FALSE
    )
  }

  allowed <- names(formals(fn))
  if (isTRUE(descend) && !("descend" %in% allowed)) {
    stop(
      "'descend = TRUE' is not yet supported for family = '", family, "'.",
      call. = FALSE
    )
  }

  # Normalize convenient cross-family aliases
  if (family == "betabinomial") {
    if ("max_score" %in% names(dots) && !("n" %in% names(dots))) {
      dots$n <- dots$max_score
      dots$max_score <- NULL
    }
    if (!autoselect) {
      if ("alpha_degree" %in% names(dots) && !("alpha" %in% names(dots))) {
        dots$alpha <- dots$alpha_degree
        dots$alpha_degree <- NULL
      }
      if ("beta_degree" %in% names(dots) && !("beta" %in% names(dots))) {
        dots$beta <- dots$beta_degree
        dots$beta_degree <- NULL
      }
    }
  } else if (family %in% c("cmp", "poisson")) {
    if ("n" %in% names(dots) && !("max_score" %in% names(dots))) {
      dots$max_score <- dots$n
      dots$n <- NULL
    }
  }

  # Enforce fixed nu = 1 for family = "poisson"
  if (family == "poisson") {
    if (!autoselect) {
      if ("nu_degree" %in% names(dots) && !is.null(dots$nu_degree)) {
        stop("For family = 'poisson', 'nu_degree' is fixed to NULL (nu = 1). ",
             "Use family = 'cmp' to model dispersion.", call. = FALSE)
      }
      if ("nu" %in% names(dots) && !isTRUE(all.equal(dots$nu, 1))) {
        stop("For family = 'poisson', 'nu' is fixed to 1. ",
             "Use family = 'cmp' for non-Poisson dispersion.", call. = FALSE)
      }
      dots$nu_degree <- NULL
      dots$nu <- 1
    } else {
      if (any(c("min_nu", "max_nu", "nu") %in% names(dots))) {
        stop("For family = 'poisson' with autoselect = TRUE, dispersion is fixed at nu = 1. ",
             "Use family = 'cmp' to select dispersion degrees.", call. = FALSE)
      }
      dots$min_nu <- -1L
      dots$max_nu <- -1L
      dots$nu <- 1
    }
  }

  # Validate all remaining ... argument names against target backend formals
  allowed <- names(formals(fn))
  if (length(dots) > 0L) {
    nms <- names(dots)
    if (is.null(nms) || any(!nzchar(nms))) {
      stop("All family-specific arguments passed via '...' must be named.", call. = FALSE)
    }
    unknown <- setdiff(nms, allowed)
    if (length(unknown) > 0L) {
      valid_extra <- setdiff(allowed, c("age", "score", "weights", "scale", "plot"))
      stop(
        "Unused argument(s) for family = '", family, "'",
        if (autoselect) " (autoselect = TRUE)" else "", ": ",
        paste(unknown, collapse = ", "), ".\n",
        "Valid family-specific arguments: ", paste(valid_extra, collapse = ", "), ".",
        call. = FALSE
      )
    }
  }

  call_args <- c(
    list(age = age, score = score, weights = weights, scale = scale, plot = plot),
    if ("descend" %in% allowed) list(descend = descend) else list(),
    dots
  )
  # Special case: ensure NULL entries (like nu_degree = NULL for poisson) survive
  if (family == "poisson" && !autoselect) {
    call_args["nu_degree"] <- list(NULL)
  }

  do.call(fn, call_args)
}


#' Continuous Norming
#'
#' Unified entry point for continuous and conventional test norming. Supports both
#' distribution-free Taylor polynomial modeling (\code{family = "poly"}, default) and
#' parametric distributional modeling (\code{"betabinomial"}, \code{"normal"},
#' \code{"cmp"}, \code{"poisson"}, and \code{"shash"}) using standard R formula
#' notation (\code{raw ~ age} or \code{raw ~ group}), while remaining fully
#' backwards compatible with the classical vector interface
#' (\code{cnorm(raw = ..., group = ...)} or \code{cnorm(raw = ..., age = ..., width = ...)}).
#'
#' @param formula Optional model formula. Only simple numeric variable names
#'   are supported, e.g., \code{raw ~ age} or \code{raw ~ group}.
#'   Conventional single-group norming uses \code{raw ~ 1}.
#'   Transformations, interactions, and multiple explanatory variables
#'   are not supported.
#' @param data Optional data frame containing the variables referenced in \code{formula}
#'   (and optionally \code{weights}).
#' @param family Modeling family:
#'   \itemize{
#'     \item \code{"poly"} (or \code{"taylor"}, default): Distribution-free Taylor
#'       polynomials (\code{\link{bestModel}}).
#'     \item \code{"betabinomial"} (or \code{"bb"}): Parametric beta-binomial
#'       regression for bounded accuracy/item-count scores (\code{\link{cnorm.betabinomial}}).
#'     \item \code{"normal"} (or \code{"gaussian"}): Parametric Normal regression
#'       with polynomial mean and log-SD (\code{\link{cnorm.normal}}).
#'     \item \code{"cmp"}: Conway-Maxwell-Poisson regression for count/speeded test
#'       scores with over-, equi-, or under-dispersion (\code{\link{cnorm.cmp}}).
#'     \item \code{"poisson"}: Poisson regression (equi-dispersed special case of CMP
#'       with \code{nu = 1} fixed; supports \code{max_score} right-truncation).
#'     \item \code{"shash"}: Sinh-Arcsinh four-parameter regression for skewed and
#'       heavy-/light-tailed continuous scores (\code{\link{cnorm.shash}}).
#'   }
#' @param weights Optional numeric vector of case weights (or unquoted/quoted column
#'   name inside \code{data} when using \code{formula}) for post-stratification.
#' @param scale Type of norm scale, either \code{"T"} (default), \code{"IQ"},
#'   \code{"z"}, or \code{"percentile"}; a numeric vector of length 2 specifying
#'   mean and SD can also be provided, e.g., \code{c(10, 3)} for Wechsler scale
#'   index points.
#' @param descend If \code{TRUE}, inverts the ranking / percentile direction so that
#'   lower raw scores receive higher norm scores (e.g., error counts, symptom counts,
#'   or reaction times). Supported across all model families.
#' @param autoselect Logical; for parametric families, if \code{TRUE}, runs
#'   BIC-based automatic degree selection (\code{\link{autoselect.betabinomial}},
#'   \code{\link{autoselect.normal}}, \code{\link{autoselect.cmp}}, or
#'   \code{\link{autoselect.shash}}). Ignored for \code{family = "poly"}, which
#'   performs automatic term selection by default when \code{terms = 0}.
#' @param plot If \code{TRUE} (default), displays a diagnostic percentile plot
#'   (and report for \code{family = "poly"}).
#' @param raw Legacy vector interface: numeric vector of raw scores.
#' @param group Legacy vector interface: numeric vector of grouping variable (e.g., grade).
#'   If neither \code{group} nor \code{age} is provided, conventional norming is applied.
#' @param age Legacy vector interface: numeric vector with chronological age. If used
#'   without \code{group} in \code{family = "poly"}, specify \code{width} for sliding
#'   window ranking (otherwise age is discretized automatically).
#' @param width Size of the sliding window (\code{family = "poly"} only).
#' @param method Ranking method in case of ties (\code{family = "poly"} only);
#'   integer from 1 (Blom 1958) through 7 (Yu & Huang 2001). Default is 4 (Rankit).
#' @param k Power degree for the location dimension (\code{family = "poly"}, max 6).
#' @param t Power degree for the age dimension (\code{family = "poly"}, max 6).
#' @param terms If > 0, fixes the Taylor model to this number of terms (\code{family = "poly"}).
#' @param R2 Stopping criterion (adjusted R-squared) for Taylor model selection (\code{family = "poly"}).
#' @param extensive If \code{TRUE} (default), screens Taylor models for monotonic
#'   consistency (\code{family = "poly"}).
#' @param averaging If \code{TRUE} (default \code{FALSE}), applies BIC-weighted model
#'   averaging across consistency-screened Taylor candidates (\code{family = "poly"}).
#' @param minDip Tolerance for Taylor monotonicity check (default \code{0.01}, i.e., 1\%
#'   of the raw score range; \code{family = "poly"}).
#' @param ... Additional family-specific arguments forwarded and validated against the
#'   chosen parametric backend (e.g., \code{n} or \code{max_score}, \code{alpha},
#'   \code{beta}, \code{mode} for \code{"betabinomial"}; \code{mu_degree},
#'   \code{sigma_degree}, \code{epsilon_degree}, \code{delta_degree}, \code{delta}
#'   for \code{"shash"}; \code{mu_degree}, \code{nu_degree}, \code{nu}, \code{max_score},
#'   \code{max_terms}, \code{tol} for \code{"cmp"}/\code{"poisson"}; \code{mu_degree},
#'   \code{sigma_degree} for \code{"normal"}; \code{control}, or grid limits such as
#'   \code{max_mu}, \code{parallel}, \code{n_cores} when \code{autoselect = TRUE}).
#' @return A fitted model object carrying both its family-specific S3 class
#'   (\code{"cnorm"}, \code{"cnormBetaBinomial"}, \code{"cnormBetaBinomial2"},
#'   \code{"cnormNormal"}, \code{"cnormCMP"}, or \code{"cnormShash"}) and the
#'   shared parent class \code{"cnormFit"}, along with metadata fields \code{call},
#'   \code{family}, \code{formula}, and \code{var_names}.
#'
#' @seealso \code{\link{cnorm.betabinomial}}, \code{\link{cnorm.normal}},
#'   \code{\link{cnorm.cmp}}, \code{\link{cnorm.shash}}, \code{\link{rankByGroup}},
#'   \code{\link{rankBySlidingWindow}}, \code{\link{computePowers}}, \code{\link{bestModel}}
#' @examples
#' \dontrun{
#' # Unified formula interface across families
#' m_poly <- cnorm(raw ~ group, data = elfe)
#' m_win  <- cnorm(raw ~ age, data = ppvt, width = 1)
#' m_conv <- cnorm(raw ~ 1, data = elfe)
#' m_bb   <- cnorm(raw ~ group, data = elfe, family = "betabinomial", n = 28)
#' m_norm <- cnorm(raw ~ age, data = ppvt, family = "normal", mu_degree = 3)
#' m_cmp  <- cnorm(fluency ~ age, data = speed, family = "cmp", max_score = 75)
#' m_pois <- cnorm(fluency ~ age, data = speed, family = "poisson", max_score = 75)
#' m_sh   <- cnorm(raw ~ age, data = ppvt, family = "shash", mu_degree = 3)
#'
#' # Legacy vector interface (fully preserved)
#' m_leg1 <- cnorm(raw = elfe$raw, group = elfe$group)
#' m_leg2 <- cnorm(raw = ppvt$raw, age = ppvt$age, width = 1)
#'
#' # Norm tables with confidence intervals
#' normTable(c(2.125, 2.375, 2.625), m_poly, CI = .9, reliability = .95)
#' rawTable(c(2.125, 2.375, 2.625), m_poly, CI = .9, reliability = .95)
#' }
#' @export
#' @references
#' \enumerate{
#'   \item Gary, S. & Lenhard, W. (2021). In norming we trust. Diagnostica.
#'   \item Gary, S., Lenhard, W. & Lenhard, A. (2021). Modelling Norm Scores with the cNORM Package in R. Psych, 3(3), 501-521. https://doi.org/10.3390/psych3030033
#'   \item Gary, S., Lenhard, W., Lenhard, A., & Herzberg, D. (2023). A tutorial on automatic post-stratification and weighting in conventional and regression-based norming of psychometric tests. Behavior Research Methods. https://doi.org/10.3758/s13428-023-02207-0
#'   \item Gary, S., Lenhard, A., Lenhard, W., & Herzberg, D. S. (2023). Reducing the Bias of Norm Scores in Non-Representative Samples: Weighting as an Adjunct to Continuous Norming Methods. Assessment, 30(8), 2491-2509. https://doi.org/10.1177/10731911231153832
#'   \item Lenhard, A., Lenhard, W., Suggate, S. & Segerer, R. (2016). A continuous solution to the norming problem. Assessment, 25(1), 112-125. doi:10.1177/1073191116656437
#'   \item Lenhard, A., Lenhard, W., Gary, S. (2019). Continuous norming of psychometric tests: A simulation study of parametric and semi-parametric approaches. PLoS ONE, 14(9), e0222279. doi:10.1371/journal.pone.0222279
#'   \item Lenhard, W., & Lenhard, A. (2021). Improvement of Norm Score Quality via Regression-Based Continuous Norming. Educational and Psychological Measurement, 81(2), 229-261. https://doi.org/10.1177/0013164420928457
#' }
cnorm <- function(formula = NULL,
                  group = NULL,
                  age = NULL,
                  width = NA,
                  weights = NULL,
                  scale = "T",
                  method = 4,
                  descend = FALSE,
                  k = NULL,
                  t = NULL,
                  terms = 0,
                  R2 = NULL,
                  plot = TRUE,
                  extensive = TRUE,
                  averaging = FALSE,
                  minDip = .01,
                  ...,
                  data = NULL,
                  family = c("poly", "taylor", "betabinomial", "normal",
                             "cmp", "poisson", "shash"),
                  autoselect = FALSE,
                  raw = NULL) {
  mc <- match.call()
  family_resolved <- .resolve_cnorm_family(family)
  dots <- list(...)

  used_formula <- NULL
  var_names <- list(response = "raw", predictor = NULL)

  # ---- Disambiguate formula vs. legacy vector interface ---------------------
  if (inherits(formula, "formula")) {
    used_formula <- formula

    # cnorm(raw ~ age, mydata): the second positional argument is the data
    if (is.data.frame(group)) {
      data  <- group
      group <- NULL
    }
    if (!is.null(group) || !is.null(age) || !is.null(raw)) {
      stop("With a formula, do not supply 'raw', 'group' or 'age'. ",
           "Please name further arguments, e.g. family = \"betabinomial\".",
           call. = FALSE)
    }
    parsed <- .parse_cnorm_formula(
      formula      = formula,
      data         = data,
      weights_expr = mc$weights,
      env          = parent.frame()
    )
    raw       <- parsed$y
    weights   <- parsed$weights
    var_names <- parsed$var_names

    if (parsed$has_predictor) {
      if (family_resolved == "poly") {
        x_fin <- parsed$x[is.finite(parsed$x)]
        if (is.na(width) &&
            length(x_fin) > 0L &&
            length(unique(x_fin)) <= 20L &&
            min(table(x_fin)) >= 2L) {
          group <- parsed$x
          age   <- NULL
        } else {
          age   <- parsed$x
          group <- NULL
        }
      } else {
        age <- parsed$x
      }
    } else {
      group <- NULL
      age   <- NULL
    }
  } else {
    # Legacy positional calls: cnorm(elfe$raw) or cnorm(elfe$raw, elfe$group)
    if (!is.null(formula)) {
      if (!is.numeric(formula) || !is.null(raw)) {
        stop("'formula' must be a model formula (e.g., raw ~ age) or a numeric ",
             "vector (legacy 'raw').", call. = FALSE)
      }
      raw <- formula
    }
    var_names <- list(
      response  = "raw",
      predictor = if (!is.null(age)) "age" else if (!is.null(group)) "group" else NULL
    )
  }

  # ---- Dispatch to parametric family backends -------------------------------
  if (family_resolved != "poly") {
    ignored <- intersect(names(mc), c("width", "method", "k", "t", "terms", "R2",
                                      "extensive", "averaging", "minDip"))
    if (length(ignored) > 0L) {
      stop("Argument(s) only available for family = 'poly': ",
           paste(ignored, collapse = ", "), ".", call. = FALSE)
    }

    pred_vec <- if (!is.null(age)) age else group
    backend <- switch(
      family_resolved,
      betabinomial = if (isTRUE(autoselect)) autoselect.betabinomial else cnorm.betabinomial,
      normal       = if (isTRUE(autoselect)) autoselect.normal       else cnorm.normal,
      cmp          = if (isTRUE(autoselect)) autoselect.cmp          else cnorm.cmp,
      poisson      = if (isTRUE(autoselect)) autoselect.cmp          else cnorm.cmp,
      shash        = if (isTRUE(autoselect)) autoselect.shash        else cnorm.shash
    )

    result <- .dispatch_parametric(
      family     = family_resolved,
      fn         = backend,
      age        = pred_vec,
      score      = raw,
      weights    = weights,
      scale      = scale,
      descend    = descend,
      plot       = plot,
      autoselect = isTRUE(autoselect),
      dots       = dots
    )

    result$call      <- mc
    result$family    <- family_resolved
    result$formula   <- used_formula
    result$var_names <- var_names
    if (!inherits(result, "cnormFit")) {
      class(result) <- c(class(result), "cnormFit")
    }
    return(result)
  }

  # ---- Distribution-free Taylor polynomial family ("poly") ------------------
  if (length(dots) > 0L) {
    stop(
      "Unused argument(s) for family = 'poly': ",
      paste(names(dots), collapse = ", "), ".",
      call. = FALSE
    )
  }

  # Input validation
  if (is.null(raw) || !is.numeric(raw))
    stop("Please provide a numeric vector for the raw scores.")
  if (!is.null(group) && !is.numeric(group))
    stop("`group` must be a numeric vector.")
  if (!is.null(age) && !is.numeric(age))
    stop("`age` must be a numeric vector.")
  if (!is.null(weights) && !is.numeric(weights))
    stop("`weights` must be a numeric vector.")
  if (!is.null(group) && length(group) != length(raw))
    stop("`raw` and `group` must have the same length.")
  if (!is.null(age) && length(age) != length(raw))
    stop("`raw` and `age` must have the same length.")
  if (!is.null(weights) && length(weights) != length(raw))
    stop("`weights` must have the same length as `raw`.")

  silent <- !plot

  if (!is.null(group) && !is.null(age) && !silent) {
    message("Both 'group' and 'age' supplied: ranking within 'group' and ",
            "modelling on the continuous 'age' variable.")
  }

  # Default smoothing parameters
  t_user_provided <- !is.null(t)
  if (is.null(k) && is.null(t)) {
    k <- 5; t <- 3
  } else if (is.null(t)) {
    t <- k
  } else if (is.null(k)) {
    k <- 5
  }

  # Assemble & clean (single source of NA removal, weights kept aligned)
  df_in <- data.frame(raw = raw)
  if (!is.null(group))   df_in$group   <- group
  if (!is.null(age))     df_in$age     <- age
  if (!is.null(weights)) df_in$weights <- weights
  df_in <- df_in[stats::complete.cases(df_in), , drop = FALSE]
  if (nrow(df_in) == 0L)
    stop("After removing missing values no observations remain.")

  # Remove observations with non-positive weights
  if (!is.null(weights)) {
    keep <- .cnorm_weight_keep(df_in$weights)
    df_in <- df_in[keep, , drop = FALSE]
    if (nrow(df_in) == 0L) {
      stop(
        "No observations remain after removing cases with non-positive weights.",
        call. = FALSE
      )
    }
  }

  weights_name <- if (!is.null(weights)) "weights" else NULL

  conventional <- is.null(group) && is.null(age)
  use_window   <- is.null(group) && !is.null(age) && !is.na(width)

  # Helper to clamp t to identifiable degree for a given time variable
  check_t_identifiable <- function(t_cur, n_distinct, label = "groups") {
    t_max <- n_distinct - 1L
    if (t_cur > t_max) {
      if (!t_user_provided) {
        if (!silent) {
          message(sprintf(
            "Default time power t exceeds max identifiable degree for %d %s. Automatically setting t = %d.",
            n_distinct, label, t_max
          ))
        }
      } else {
        warning(
          sprintf(
            "Requested age power (t) exceeds mathematical identifiability for %d distinct %s. To prevent severe percentile breakdown, t has been automatically reduced to %d.",
            n_distinct, label, t_max
          ),
          call. = FALSE
        )
      }
      return(t_max)
    }
    t_cur
  }

  # Initial plausibility check on supplied time variable
  time_var <- if (!is.null(group)) df_in$group else df_in$age
  if (!is.null(time_var)) {
    k.groups <- length(unique(time_var))
    if (k.groups <= 1L) {
      if (!silent) message("Only one distinct age/group present. Deactivating continuous norming over time.")
      conventional <- TRUE
    } else {
      t <- check_t_identifiable(t, k.groups, label = "groups")
    }
  }

  # ============================ CONVENTIONAL =================================
  if (conventional) {
    ranked <- rankByGroup(data = df_in, group = FALSE, raw = "raw",
                          scale = scale, weights = weights_name,
                          descend = descend, method = method, silent = silent)
    ranked <- computePowers(ranked, k = k, t = t, silent = silent)

    model <- bestModel(ranked, k = k, t = t, terms = terms, R2 = R2,
                       weights = ranked$weights, plot = FALSE,
                       extensive = extensive, averaging = averaging, minDip = minDip)

    result <- structure(
      list(
        data      = ranked,
        model     = model,
        call      = mc,
        family    = "poly",
        formula   = used_formula,
        var_names = var_names
      ),
      class = c("cnorm", "cnormFit")
    )
    if (plot) {
      cat(model$report, sep = "\n")
      print(rawTable(0, result))
      plotPercentiles(result)
    }
    return(result)
  }

  # ============================ SLIDING WINDOW ===============================
  if (use_window) {
    if (!silent) message("Ranking data with sliding window ...")

    if (is.null(df_in$group)) df_in$group <- getGroups(df_in$age)

    ranked <- rankBySlidingWindow(data = df_in, age = "age", raw = "raw",
                                  group = "group", width = width, scale = scale,
                                  weights = weights_name, descend = descend,
                                  method = method, silent = silent)
    ranked <- ranked[!is.na(ranked$normValue), , drop = FALSE]
    k.eff <- length(unique(ranked$age))
    if (k.eff > 1L) {
      t <- check_t_identifiable(t, k.eff, label = "age values")
    }
    ranked <- computePowers(ranked, k = k, t = t, age = "age", silent = silent)

    # ============================ BY GROUP =====================================
  } else {
    group_was_synthesised <- is.null(group)

    if (group_was_synthesised) {
      if (length(df_in$age) / length(unique(df_in$age)) > 50 &&
          min(table(df_in$age)) > 30) {
        if (!silent) message("Width missing. Using age directly as grouping variable.")
        df_in$group <- df_in$age
      } else {
        if (!silent) message("Width missing. Discretising age via getGroups().")
        df_in$group <- getGroups(df_in$age)
      }
    }

    ranked <- rankByGroup(data = df_in, group = "group", raw = "raw",
                          scale = scale, weights = weights_name,
                          descend = descend, method = method, silent = silent)
    ranked <- ranked[!is.na(ranked$normValue), , drop = FALSE]

    model_on_age <- (!group_was_synthesised) && !is.null(df_in$age)
    age_model_var <- if (model_on_age) ranked$age else ranked$group
    k.eff <- length(unique(age_model_var))

    if (k.eff <= 1L) {
      if (!silent) message("Only one distinct group remains after discretisation. Switching to conventional norming.")
      ranked <- rankByGroup(data = df_in, group = FALSE, raw = "raw",
                            scale = scale, weights = weights_name,
                            descend = descend, method = method, silent = silent)
      ranked <- computePowers(ranked, k = k, t = t, silent = silent)
    } else {
      t <- check_t_identifiable(
        t, k.eff,
        label = if (group_was_synthesised) "discretised groups" else "groups"
      )
      if (model_on_age) {
        ranked <- computePowers(ranked, k = k, t = t, age = "age", silent = silent)
      } else {
        ranked <- computePowers(ranked, k = k, t = t, silent = silent)
      }
    }
  }

  # ---- model, assemble, report ----------------------------------------------
  model <- bestModel(ranked, k = k, t = t, terms = terms, R2 = R2,
                     weights = ranked$weights, plot = FALSE,
                     extensive = extensive, averaging = averaging, minDip = minDip)

  result <- structure(
    list(
      data      = ranked,
      model     = model,
      call      = mc,
      family    = "poly",
      formula   = used_formula,
      var_names = var_names
    ),
    class = c("cnorm", "cnormFit")
  )
  if (plot) {
    cat(model$report, sep = "\n")
    plotPercentiles(result)
  }
  return(result)
}


#' Swiftly compute Taylor regression models for distribution-free continuous norming
#'
#' Alias for \code{\link{cnorm}} (defaulting to \code{family = "poly"}). Conducts
#' distribution-free continuous norming by modeling raw data as a Taylor polynomial
#' of powers of age and location and their interactions.
#'
#' @inheritParams cnorm
#' @return A fitted \code{cnorm} object including the ranked raw data and the
#'   regression model.
#' @seealso \code{\link{cnorm}}, \code{\link{rankByGroup}},
#'   \code{\link{rankBySlidingWindow}}, \code{\link{computePowers}},
#'   \code{\link{bestModel}}
#' @examples
#' \dontrun{
#' model <- taylorSwift(raw ~ group, data = ppvt)
#' normTable(c(5, 15), model, CI = .90, reliability = .95)
#' rawTable(c(8, 12), model, CI = .90, reliability = .95)
#' }
#' @export
taylorSwift <- cnorm

#' Automatic Model Selection Across All cNORM Families
#'
#' Unified entry point for automatic model selection across both parametric
#' families (BIC grid search via \code{\link{autoselect.betabinomial}},
#' \code{\link{autoselect.normal}}, \code{\link{autoselect.cmp}}, and
#' \code{\link{autoselect.shash}}) and distribution-free Taylor polynomials
#' (\code{family = "poly"}, automatic consistency-screened subset selection via
#' \code{\link{cnorm}}).
#'
#' Accepts standard R formula notation (\code{raw ~ age} or \code{raw ~ group}),
#' named vectors (\code{age}/\code{score} or \code{raw}/\code{group}), or
#' positional \code{(age, score)} vectors matching the family-specific
#' \code{autoselect.*} functions. Both \code{max_score} and \code{n} are
#' accepted as unified aliases for the upper score bound (forwarded to \code{n}
#' for \code{"betabinomial"} and \code{max_score} for \code{"cmp"}/\code{"poisson"}).
#'
#' @param formula Optional model formula of the form \code{raw ~ age} or
#'   \code{raw ~ group} (or \code{raw ~ 1} for conventional norming with
#'   \code{family = "poly"}). For convenience, two positional numeric vectors
#'   \code{(age, score)} are also accepted, matching \code{autoselect.*(age, score)}.
#' @param data Optional data frame containing the variables in \code{formula}
#'   (and optionally \code{weights}).
#' @param family Modeling family: \code{"poly"} (or \code{"taylor"}, default),
#'   \code{"betabinomial"} (or \code{"bb"}), \code{"normal"} (or \code{"gaussian"}),
#'   \code{"cmp"}, \code{"poisson"} (CMP with fixed \code{nu = 1}), or
#'   \code{"shash"}.
#' @param max_score Optional positive integer specifying the maximum attainable
#'   raw score (e.g., number of items). Routed to \code{n} for
#'   \code{family = "betabinomial"} and to \code{max_score} for
#'   \code{family = "cmp"} and \code{"poisson"}.
#' @param n Alias for \code{max_score}.
#' @param weights Optional numeric vector of case weights, or unquoted/quoted
#'   column name in \code{data} when using \code{formula}.
#' @param scale Norm scale: \code{"T"} (default), \code{"IQ"}, \code{"z"},
#'   \code{"percentile"}, or a numeric vector \code{c(M, SD)}.
#' @param descend Logical; if \code{TRUE}, lower raw scores receive higher norm
#'   scores (e.g., error counts, symptom counts, or reaction times). Default \code{FALSE}.
#' @param parallel Logical; attempt parallel execution across candidate models
#'   for parametric families (default \code{TRUE}).
#' @param n_cores Optional number of cores for parallel execution (defaults to
#'   logical cores minus one).
#' @param plot Logical; display a percentile plot of the selected model
#'   (default \code{TRUE}).
#' @param verbose Logical; print grid-search progress for parametric families
#'   (default \code{TRUE}).
#' @param age Optional numeric predictor vector (vector interface).
#' @param score Optional numeric response vector (vector interface).
#' @param raw Optional numeric response vector (alternative \code{cnorm}-style
#'   vector interface).
#' @param group Optional numeric grouping vector (alternative \code{cnorm}-style
#'   vector interface).
#' @param ... Additional family-specific arguments forwarded and validated
#'   against the chosen backend (e.g., \code{min_alpha}, \code{max_alpha},
#'   \code{min_beta}, \code{max_beta}, \code{mode} for \code{"betabinomial"};
#'   \code{min_mu}, \code{max_mu}, \code{min_sigma}, \code{max_sigma} for
#'   \code{"normal"}; \code{min_mu}, \code{max_mu}, \code{min_nu}, \code{max_nu},
#'   \code{nu}, \code{warm_start}, \code{max_terms}, \code{tol} for \code{"cmp"};
#'   \code{min_mu}, \code{max_mu}, \code{min_sigma}, \code{max_sigma},
#'   \code{min_epsilon}, \code{max_epsilon}, \code{min_delta}, \code{max_delta},
#'   \code{delta} for \code{"shash"}; \code{width}, \code{k}, \code{t}, \code{R2},
#'   \code{extensive}, \code{averaging}, \code{minDip} for \code{"poly"}; or
#'   \code{control}).
#'
#' @return The selected fitted model object carrying both its family-specific
#'   class and \code{"cnormFit"} (plus \code{$selection} for parametric families,
#'   as well as \code{$call}, \code{$family}, \code{$formula}, and \code{$var_names}).
#'
#' @seealso \code{\link{cnorm}}, \code{\link{autoselect.betabinomial}},
#'   \code{\link{autoselect.normal}}, \code{\link{autoselect.cmp}},
#'   \code{\link{autoselect.shash}}
#'
#' @examples
#' \dontrun{
#' # Beta-binomial automatic selection (both max_score and n are accepted)
#' m_bb   <- autoselect(raw ~ group, data = elfe, family = "betabinomial", max_score = 28)
#'
#' # CMP and Poisson automatic selection on speeded count data
#' m_cmp  <- autoselect(fluency ~ age, data = speed, family = "cmp", max_score = 75)
#' m_pois <- autoselect(fluency ~ age, data = speed, family = "poisson", max_score = 75)
#'
#' # Continuous distributions (SHASH & Normal)
#' m_norm <- autoselect(raw ~ age, data = ppvt, family = "normal")
#' m_sh   <- autoselect(raw ~ age, data = ppvt, family = "shash")
#'
#' # Distribution-free Taylor polynomial automatic selection
#' m_poly <- autoselect(raw ~ group, data = elfe, family = "poly")
#' }
#' @export
autoselect <- function(formula = NULL,
                       data = NULL,
                       family = c("poly", "taylor", "betabinomial", "normal",
                                  "cmp", "poisson", "shash"),
                       max_score = NULL,
                       n = NULL,
                       weights = NULL,
                       scale = "T",
                       descend = FALSE,
                       parallel = TRUE,
                       n_cores = NULL,
                       plot = TRUE,
                       verbose = TRUE,
                       age = NULL,
                       score = NULL,
                       raw = NULL,
                       group = NULL,
                       ...) {
  mc <- match.call()
  family_resolved <- .resolve_cnorm_family(family)
  dots <- list(...)

  # Reconcile max_score and n aliases
  if (!is.null(max_score) && !is.null(n) && !isTRUE(all.equal(max_score, n))) {
    stop("Both 'max_score' and 'n' were supplied with different values. ",
         "Please specify only one.", call. = FALSE)
  }
  upper_bound <- if (!is.null(max_score)) max_score else n

  used_formula <- NULL
  var_names <- list(response = "score", predictor = NULL)

  # ---- Disambiguate formula vs. named vector inputs -------------------------
  if (inherits(formula, "formula")) {
    used_formula <- formula
    parsed <- .parse_cnorm_formula(
      formula      = formula,
      data         = data,
      weights_expr = mc$weights,
      env          = parent.frame()
    )
    y_vec     <- parsed$y
    x_vec     <- parsed$x
    w_vec     <- parsed$weights
    var_names <- parsed$var_names
  } else if (!is.null(formula)) {
    if (is.numeric(formula)) {
      stop(
        "Unnamed positional numeric vectors are not supported in autoselect() ",
        "because cnorm(raw, group) and autoselect.*(age, score) use opposite ",
        "argument orders. Please use a formula (e.g., autoselect(raw ~ age, data = ...)) ",
        "or pass named vectors (age = ..., score = ... or raw = ..., group = ...).",
        call. = FALSE
      )
    }
    stop(
      "'formula' must be a model formula (e.g., raw ~ age), ",
      "or omit it and pass named vectors (age = ..., score = ... or raw = ..., group = ...).",
      call. = FALSE
    )
  } else {
    y_vec <- if (!is.null(score)) score else raw
    x_vec <- if (!is.null(age)) age else group
    w_vec <- weights
    var_names <- list(
      response  = if (!is.null(score)) "score" else "raw",
      predictor = if (!is.null(age)) "age" else if (!is.null(group)) "group" else NULL
    )
  }

  # ---- Distribution-free Taylor family ("poly") -----------------------------
  if (family_resolved == "poly") {
    if (!is.null(upper_bound)) {
      message("Note: 'max_score' / 'n' is not used during fitting for family = 'poly'; ",
              "supply 'maxRaw' in normTable() or predictRaw() to clip predictions.")
    }
    if (!is.null(used_formula)) {
      call_args <- c(
        list(
          formula = used_formula,
          data    = data,
          family  = "poly",
          weights = w_vec,
          scale   = scale,
          descend = descend,
          plot    = plot
        ),
        dots
      )
    } else {
      call_args <- c(
        list(
          raw     = y_vec,
          group   = group,
          age     = if (!is.null(age)) age else if (is.null(group)) x_vec else NULL,
          family  = "poly",
          weights = w_vec,
          scale   = scale,
          descend = descend,
          plot    = plot
        ),
        dots
      )
    }
    result <- do.call(cnorm, call_args)
    result$call <- mc
    return(result)
  }

  # ---- Parametric families --------------------------------------------------
  if (!is.null(upper_bound)) {
    if (family_resolved == "betabinomial") {
      dots$n <- upper_bound
    } else if (family_resolved %in% c("cmp", "poisson")) {
      dots$max_score <- upper_bound
    } else {
      message("Note: 'max_score' / 'n' is ignored for continuous unbounded family '",
              family_resolved, "'.")
    }
  }

  dots$parallel <- parallel
  dots$n_cores  <- n_cores
  dots$verbose  <- verbose

  backend <- switch(
    family_resolved,
    betabinomial = autoselect.betabinomial,
    normal       = autoselect.normal,
    cmp          = autoselect.cmp,
    poisson      = autoselect.cmp,
    shash        = autoselect.shash
  )

  result <- .dispatch_parametric(
    family     = family_resolved,
    fn         = backend,
    age        = x_vec,
    score      = y_vec,
    weights    = w_vec,
    scale      = scale,
    descend    = descend,
    plot       = plot,
    autoselect = TRUE,
    dots       = dots
  )

  result$call      <- mc
  result$family    <- family_resolved
  result$formula   <- used_formula
  result$var_names <- var_names
  if (!inherits(result, "cnormFit")) {
    class(result) <- c(class(result), "cnormFit")
  }
  result
}
