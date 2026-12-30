# Classical and Bayesian True Value Estimation
# (`auditClassicalEstimation`, `auditBayesianEstimation`).
# Implements Direct (MPU), Difference, Ratio, and Regression estimators with
# exact finite-population correction (Classical) and conjugate Normal-Inverse-Gamma
# Student-t posteriors via `extraDistr::qlst`/`dlst` (Bayesian).

# ── Option Schemas ───────────────────────────────────────────────────────────

AuditClassicalEstimationOptions <- jaspNg::jasp_options(
  book_values                = jaspNg::opt_var(default = NULL, alias = "bookValues"),
  audit_values               = jaspNg::opt_var(default = NULL, alias = "auditValues"),
  confidence                 = jaspNg::opt_ci(default = 0.95),
  population_size            = jaspNg::opt_int(default = 0L, min = 0L, alias = "populationSize"),
  population_value           = jaspNg::opt_number(default = 0.0, min = 0.0, alias = "populationValue"),
  estimator                  = jaspNg::opt_enum(c("mpu", "difference", "ratio", "regression"), default = "mpu"),
  explanatory_text           = jaspNg::opt_bool(default = FALSE, alias = "explanatoryText"),
  required_sample_size_table = jaspNg::opt_bool(default = FALSE, alias = "requiredSampleSizeTable"),
  required_uncertainty       = jaspNg::opt_number(default = 1000.0, min = 0.0, alias = "requiredUncertainty"),
  correlation_plot           = jaspNg::opt_bool(default = FALSE, alias = "correlationPlot")
)

AuditBayesianEstimationOptions <- jaspNg::jasp_options(
  book_values              = jaspNg::opt_var(default = NULL, alias = "bookValues"),
  audit_values             = jaspNg::opt_var(default = NULL, alias = "auditValues"),
  confidence               = jaspNg::opt_ci(default = 0.95),
  population_size          = jaspNg::opt_int(default = 0L, min = 0L, alias = "populationSize"),
  population_value         = jaspNg::opt_number(default = 0.0, min = 0.0, alias = "populationValue"),
  estimator                = jaspNg::opt_enum(c("mpu", "difference", "ratio", "regression"), default = "mpu"),
  explanatory_text         = jaspNg::opt_bool(default = FALSE, alias = "explanatoryText"),
  prior_setup              = jaspNg::opt_enum(c("priorDefault", "priorCustom"), default = "priorDefault", alias = "priorSetup"),
  prior_mu                 = jaspNg::opt_number(default = 0.0, alias = "priorMu"),
  prior_kappa              = jaspNg::opt_number(default = 0.0, min = 0.0, alias = "priorKappa"),
  prior_sigma2             = jaspNg::opt_number(default = 0.0, min = 0.0, alias = "priorSigma2"),
  prior_nu                 = jaspNg::opt_number(default = -1.0, alias = "priorNu"),
  correlation_plot         = jaspNg::opt_bool(default = FALSE, alias = "correlationPlot"),
  prior_and_posterior_plot = jaspNg::opt_bool(default = FALSE, alias = "priorAndPosteriorPlot")
)

# ── Cached Compute Steps ─────────────────────────────────────────────────────

.step_classical_estimation <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  view, book_col, audit_col, N_pop, B_pop, confidence, estimator
) {
  df <- view$to_data_frame(include_row_id = TRUE)
  w_raw <- jaspNg::jasp_to_numeric(df[[audit_col]])
  if (identical(estimator, "mpu")) {
    keep <- is.finite(w_raw)
    w <- w_raw[keep]
    b <- NULL
    rids <- as.integer(df[["__row_id"]][keep])
  } else {
    b_raw <- jaspNg::jasp_to_numeric(df[[book_col]])
    keep <- is.finite(w_raw) & is.finite(b_raw)
    w <- w_raw[keep]
    b <- b_raw[keep]
    rids <- as.integer(df[["__row_id"]][keep])
  }
  n <- length(w)
  if (n < 3L) stop("At least 3 valid sample observations are required for true value estimation.", call. = FALSE)
  if (stats::sd(w) == 0 && identical(estimator, "mpu")) {
    stop("Audit values have zero variance.", call. = FALSE)
  }

  N <- as.numeric(N_pop)
  B <- as.numeric(B_pop)
  t_crit <- stats::qt(p = 1.0 - (1.0 - confidence) / 2.0, df = n - 1L)
  fpc <- if (N > 1 && N >= n) sqrt((N - n) / (N - 1)) else NA_real_

  mean_w <- mean(w)
  s_w <- stats::sd(w)
  mean_b <- if (!is.null(b)) mean(b) else NA_real_
  s_b    <- if (!is.null(b)) stats::sd(b) else NA_real_
  r_bw   <- if (!is.null(b) && s_b > 0 && s_w > 0) stats::cor(b, w) else NA_real_

  if (identical(estimator, "mpu")) {
    est <- N * mean_w
    s_eff <- s_w
    extra <- list(mean_w = mean_w, s_w = s_w)
  } else if (identical(estimator, "difference")) {
    e <- b - w
    mean_e <- mean(e)
    s_e <- stats::sd(e)
    est <- B - N * mean_e
    s_eff <- s_e
    extra <- list(mean_e = mean_e, s_e = s_e)
  } else if (identical(estimator, "ratio")) {
    if (mean_b == 0) stop("Mean of sample book values is zero; ratio estimator is undefined.", call. = FALSE)
    q <- mean_w / mean_b
    s_eff <- sqrt(max(0.0, s_w^2 - 2.0 * q * r_bw * s_b * s_w + q^2 * s_b^2))
    est <- q * B
    extra <- list(mean_b = mean_b, s_b = s_b, mean_w = mean_w, s_w = s_w, r = r_bw, q = q, s = s_eff)
  } else {
    denom_b <- sum(b^2) - (sum(b)^2) / n
    if (denom_b <= 0) stop("Book values have zero variance; regression estimator is undefined.", call. = FALSE)
    b1 <- (sum(b * w) - n * mean_b * mean_w) / denom_b
    s_eff <- s_w * sqrt(max(0.0, 1.0 - r_bw^2))
    est <- N * mean_w + b1 * (B - N * mean_b)
    extra <- list(mean_b = mean_b, mean_w = mean_w, s_w = s_w, r = r_bw, b1 = b1, s = s_eff)
  }

  unc <- t_crit * s_eff * (N / sqrt(n)) * fpc
  list(
    n            = n,
    N            = N,
    B            = B,
    t_crit       = t_crit,
    s_eff        = s_eff,
    estimate     = est,
    uncertainty  = unc,
    lower        = est - unc,
    upper        = est + unc,
    sum_book     = if (!is.null(b)) sum(b) else NA_real_,
    book_vals    = b,
    audit_vals   = w,
    row_ids      = rids,
    extra        = extra
  )
}

.step_bayesian_estimation <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  view, book_col, audit_col, N_pop, B_pop, confidence, estimator,
  prior_setup, prior_mu, prior_kappa, prior_sigma2, prior_nu
) {
  df <- view$to_data_frame(include_row_id = TRUE)
  y_raw <- jaspNg::jasp_to_numeric(df[[audit_col]])
  if (identical(estimator, "mpu")) {
    keep <- is.finite(y_raw)
    y <- y_raw[keep]
    x <- NULL
    rids <- as.integer(df[["__row_id"]][keep])
  } else {
    x_raw <- jaspNg::jasp_to_numeric(df[[book_col]])
    keep <- is.finite(y_raw) & is.finite(x_raw)
    y <- y_raw[keep]
    x <- x_raw[keep]
    rids <- as.integer(df[["__row_id"]][keep])
  }
  n <- length(y)
  if (n < 3L) stop("At least 3 valid sample observations are required for Bayesian true value estimation.", call. = FALSE)

  N <- as.numeric(N_pop)
  X <- as.numeric(B_pop)
  alpha_tail <- (1.0 - confidence) / 2.0

  if (identical(prior_setup, "priorDefault")) {
    mu_0     <- 0.0
    kappa_0  <- 0.0
    nu_0     <- if (identical(estimator, "regression")) -2.0 else -1.0
    sigma2_0 <- 0.0
  } else {
    mu_0     <- as.numeric(prior_mu)
    kappa_0  <- as.numeric(prior_kappa)
    nu_0     <- as.numeric(prior_nu)
    sigma2_0 <- as.numeric(prior_sigma2)
  }

  .audit_with_null_pdf({
    if (identical(estimator, "mpu")) {
      mu_n     <- (kappa_0 * mu_0 + n * mean(y)) / (kappa_0 + n)
      kappa_n  <- kappa_0 + n
      nu_n     <- nu_0 + n
      sigma2_n <- (1.0 / nu_n) * (nu_0 * sigma2_0 + (n - 1.0) * stats::var(y) +
                                    (kappa_0 * n) / (kappa_0 + n) * (mean(y) - mu_0)^2)
      mu_Y     <- N * mu_n
      sigma_Y  <- sqrt(max(0.0, sigma2_n * (N + N^2 / kappa_n)))
      pr_mu    <- if (kappa_0 == 0 || nu_0 <= 0) NULL else N * mu_0
      pr_sig   <- if (kappa_0 == 0 || nu_0 <= 0) NULL else sqrt(max(0.0, sigma2_0 * (N + N^2 / kappa_0)))
    } else if (identical(estimator, "difference")) {
      e        <- y - x
      mu_n     <- (kappa_0 * mu_0 + n * mean(e)) / (kappa_0 + n)
      kappa_n  <- kappa_0 + n
      nu_n     <- nu_0 + n
      sigma2_n <- (1.0 / nu_n) * (nu_0 * sigma2_0 + (n - 1.0) * stats::var(e) +
                                    (kappa_0 * n) / (kappa_0 + n) * (mean(e) - mu_0)^2)
      mu_Y     <- X + N * mu_n
      sigma_Y  <- sqrt(max(0.0, sigma2_n * (N + N^2 / kappa_n)))
      pr_mu    <- if (kappa_0 == 0 || nu_0 <= 0) NULL else X + N * mu_0
      pr_sig   <- if (kappa_0 == 0 || nu_0 <= 0) NULL else sqrt(max(0.0, sigma2_0 * (N + N^2 / kappa_0)))
    } else if (identical(estimator, "ratio")) {
      if (any(x == 0)) stop("Book values contain zero; ratio estimator is undefined.", call. = FALSE)
      q        <- y / x
      mu_n     <- (kappa_0 * mu_0 + n * mean(q)) / (kappa_0 + n)
      kappa_n  <- kappa_0 + n
      nu_n     <- nu_0 + n
      sigma2_n <- (1.0 / nu_n) * (nu_0 * sigma2_0 + (n - 1.0) * stats::var(q) +
                                    (kappa_0 * n) / (kappa_0 + n) * (mean(q) - mu_0)^2)
      mu_Y     <- mu_n * X
      sigma_Y  <- sqrt(max(0.0, sigma2_n * (X + X^2 / kappa_n)))
      pr_mu    <- if (kappa_0 == 0 || nu_0 <= 0) NULL else mu_0 * X
      pr_sig   <- if (kappa_0 == 0 || nu_0 <= 0) NULL else sqrt(max(0.0, sigma2_0 * (N + N^2 / kappa_0)))
    } else {
      D   <- cbind(1.0, x)
      DtD <- crossprod(D)
      Dty <- crossprod(D, y)
      mu0_v   <- rep(mu_0, 2L)
      Lambda0 <- diag(2L) * kappa_0
      if (all(Lambda0 == 0)) {
        Lambda_n  <- DtD
        mu_n      <- solve(Lambda_n, Dty)
        quad_term <- 0.0
      } else {
        Lambda_n  <- DtD + Lambda0
        mu_n      <- solve(Lambda_n, Dty + Lambda0 %*% mu0_v)
        diff_m    <- mu0_v - as.numeric(mu_n)
        quad_term <- as.numeric(t(diff_m) %*% Lambda0 %*% diff_m)
      }
      nu_n     <- nu_0 + n
      resid    <- y - as.numeric(D %*% mu_n)
      sigma2_n <- (1.0 / nu_n) * (nu_0 * sigma2_0 + sum(resid^2) + quad_term)
      a_vec    <- c(N, X)
      mu_Y     <- as.numeric(sum(a_vec * as.numeric(mu_n)))
      sigma_Y  <- sqrt(max(0.0, sigma2_n * (as.numeric(t(a_vec) %*% solve(Lambda_n, a_vec)) + N)))
      if (all(Lambda0 == 0) || nu_0 <= 0) {
        pr_mu  <- NULL
        pr_sig <- NULL
      } else {
        pr_mu  <- sum(a_vec * mu0_v)
        pr_sig <- sqrt(max(0.0, sigma2_0 * (as.numeric(t(a_vec) %*% solve(Lambda0, a_vec)) + 1.0)))
      }
    }

    lb <- extraDistr::qlst(alpha_tail, df = nu_n, mu = mu_Y, sigma = sigma_Y)
    ub <- extraDistr::qlst(1.0 - alpha_tail, df = nu_n, mu = mu_Y, sigma = sigma_Y)

    list(
      n          = n,
      est        = mu_Y,
      lb         = lb,
      ub         = ub,
      unc        = ub - mu_Y,
      sum_book   = if (!is.null(x)) sum(x) else NA_real_,
      book_vals  = x,
      audit_vals = y,
      row_ids    = rids,
      prior      = list(nu = nu_0, sigma = pr_sig, mu = pr_mu),
      posterior  = list(nu = nu_n, sigma = sigma_Y, mu = mu_Y)
    )
  })
}

# ── Entry Points ─────────────────────────────────────────────────────────────

#' Classical True Value Estimation
#' @export
auditClassicalEstimation <- jaspNg::jasp_analysis(
  "auditClassicalEstimation",
  options    = AuditClassicalEstimationOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  est_title <- switch(opts$estimator,
    "mpu"        = "Direct Estimator",
    "difference" = "Difference Estimator",
    "ratio"      = "Ratio Estimator",
    "regression" = "Regression Estimator"
  )
  ci_ov <- sprintf("%g%% Confidence interval", round(opts$confidence * 100, 2))
  main_cols <- list(
    jaspNg::jasp_col("estimate",    "Point estimate", "number"),
    jaspNg::jasp_col("uncertainty", "Precision",      "number"),
    jaspNg::jasp_col("lower",       "Lower",          "number", overtitle = ci_ov),
    jaspNg::jasp_col("upper",       "Upper",          "number", overtitle = ci_ov)
  )

  ready <- if (identical(opts$estimator, "mpu")) {
    !.audit_null_or_empty(opts$audit_values) && opts$population_size > 0L
  } else {
    !.audit_null_or_empty(opts$book_values) && !.audit_null_or_empty(opts$audit_values) &&
      opts$population_size > 0L && opts$population_value > 0
  }

  if (!ready) {
    fn <- if (identical(opts$estimator, "mpu")) {
      "Please specify the population size and your audit values."
    } else {
      "Please specify the population size, population value, and your sample variables."
    }
    report$table("estimation_table", est_title, columns = main_cols, rows = list(), footnotes = c(fn))
    return(report)
  }

  cols_sel <- unique(c(
    opts$audit_values,
    if (!identical(opts$estimator, "mpu")) opts$book_values
  ))
  view <- data$select(cols_sel)
  res_try <- tryCatch(
    .step_classical_estimation(
      view       = view,
      book_col   = opts$book_values,
      audit_col  = opts$audit_values,
      N_pop      = opts$population_size,
      B_pop      = opts$population_value,
      confidence = opts$confidence,
      estimator  = opts$estimator
    ),
    error = function(e) e
  )

  if (inherits(res_try, "error")) {
    report$callout("estimation_error", .audit_clean_error(res_try, data = data), level = "error", title = "Estimation Error")
    return(report)
  }
  res <- res_try

  if (isTRUE(opts$explanatory_text)) {
    .audit_section(report, "calculations", "Calculations", function(sec) {
      sec$text(
        "calc_summary",
        sprintf(
          "Using the **%s** (N = %d, n = %d, t = %.3f), the estimated true population value is **%.2f** with precision **%.2f** (%g%% CI: [%.2f, %.2f]).",
          tolower(est_title), as.integer(res$N), as.integer(res$n), res$t_crit,
          res$estimate, res$uncertainty, round(opts$confidence * 100, 2), res$lower, res$upper
        )
      )
    })
  }

  fns <- character(0)
  if (isTRUE(opts$explanatory_text)) {
    fns <- c(fns, "The displayed numbers are exact and may differ slightly from rounded numbers in the explanatory text.")
  }
  if (res$n > opts$population_size) {
    fns <- c(fns, "Warning: The number of items in the population is lower than the number of items in the sample.")
  }
  if (!identical(opts$estimator, "mpu") && is.finite(res$sum_book) && res$sum_book > opts$population_value) {
    fns <- c(fns, "Warning: The sum of sample book values exceeds the total population book value.")
  }

  report$table(
    "estimation_table",
    est_title,
    columns   = main_cols,
    rows      = list(list(
      estimate    = .audit_safe_num(res$estimate),
      uncertainty = .audit_safe_num(res$uncertainty),
      lower       = .audit_safe_num(res$lower),
      upper       = .audit_safe_num(res$upper)
    )),
    footnotes = if (length(fns) > 0L) fns else NULL
  )

  # Required Sample Size Table
  if (isTRUE(opts$required_sample_size_table)) {
    E <- as.numeric(opts$required_uncertainty)
    denom <- (res$t_crit^2) * as.numeric(opts$population_size) * (res$s_eff^2)
    n2 <- if (is.finite(denom) && denom > 0) {
      gamma_val <- (E^2) / denom
      as.integer(ceiling(as.numeric(opts$population_size) / (1.0 + gamma_val)))
    } else {
      0L
    }
    n_extra <- max(0L, n2 - as.integer(res$n))
    report$table(
      "required_sample_size_table",
      "Required Sample Size",
      columns = list(
        jaspNg::jasp_col("realUncertainty", "Achieved precision", "number"),
        jaspNg::jasp_col("ncurrent",        "Current n",          "int"),
        jaspNg::jasp_col("uncertainty",     "Required precision", "number"),
        jaspNg::jasp_col("n",               "Required n",         "int"),
        jaspNg::jasp_col("nextra",          "Additional n",       "int")
      ),
      rows = list(list(
        realUncertainty = .audit_safe_num(res$uncertainty),
        ncurrent        = .audit_safe_int(res$n),
        uncertainty     = .audit_safe_num(E),
        n               = .audit_safe_int(n2),
        nextra          = .audit_safe_int(n_extra)
      ))
    )
  }

  # Scatter Plot (non-MPU)
  if (isTRUE(opts$correlation_plot) && !identical(opts$estimator, "mpu") && !is.null(res$book_vals)) {
    p_sc <- .plot_book_audit_scatter(
      book_values      = res$book_vals,
      audit_values     = res$audit_vals,
      row_ids          = res$row_ids,
      show_correlation = TRUE,
      show_ids         = FALSE,
      book_label       = .audit_disp(data, opts$book_values),
      audit_label      = .audit_disp(data, opts$audit_values)
    )
    if (!is.null(p_sc)) {
      report$plot("correlation_plot", "Scatter Plot", p_sc, width = 460L, height = 340L)
    }
  }

  report
}

#' Bayesian True Value Estimation
#' @export
auditBayesianEstimation <- jaspNg::jasp_analysis(
  "auditBayesianEstimation",
  options    = AuditBayesianEstimationOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  est_title <- switch(opts$estimator,
    "mpu"        = "Bayesian Direct Estimator",
    "difference" = "Bayesian Difference Estimator",
    "ratio"      = "Bayesian Ratio Estimator",
    "regression" = "Bayesian Regression Estimator"
  )
  ci_ov <- sprintf("%g%% Credible interval", round(opts$confidence * 100, 2))
  main_cols <- list(
    jaspNg::jasp_col("estimate",    "Posterior mode", "number"),
    jaspNg::jasp_col("uncertainty", "Precision",      "number"),
    jaspNg::jasp_col("lower",       "Lower",          "number", overtitle = ci_ov),
    jaspNg::jasp_col("upper",       "Upper",          "number", overtitle = ci_ov)
  )

  ready <- if (identical(opts$estimator, "mpu")) {
    !.audit_null_or_empty(opts$audit_values) && opts$population_size > 0L
  } else {
    !.audit_null_or_empty(opts$book_values) && !.audit_null_or_empty(opts$audit_values) &&
      opts$population_size > 0L && opts$population_value > 0
  }

  if (!ready) {
    fn <- if (identical(opts$estimator, "mpu")) {
      "Please specify the population size and your audit values."
    } else {
      "Please specify the population size, population value, and your sample variables."
    }
    report$table("estimation_table", est_title, columns = main_cols, rows = list(), footnotes = c(fn))
    return(report)
  }

  cols_sel <- unique(c(
    opts$audit_values,
    if (!identical(opts$estimator, "mpu")) opts$book_values
  ))
  view <- data$select(cols_sel)
  res_try <- tryCatch(
    .step_bayesian_estimation(
      view         = view,
      book_col     = opts$book_values,
      audit_col    = opts$audit_values,
      N_pop        = opts$population_size,
      B_pop        = opts$population_value,
      confidence   = opts$confidence,
      estimator    = opts$estimator,
      prior_setup  = opts$prior_setup,
      prior_mu     = opts$prior_mu,
      prior_kappa  = opts$prior_kappa,
      prior_sigma2 = opts$prior_sigma2,
      prior_nu     = opts$prior_nu
    ),
    error = function(e) e
  )

  if (inherits(res_try, "error")) {
    report$callout("estimation_error", .audit_clean_error(res_try, data = data), level = "error", title = "Bayesian Estimation Error")
    return(report)
  }
  res <- res_try

  fns <- character(0)
  if (res$n > opts$population_size) {
    fns <- c(fns, "Warning: The number of items in the population is lower than the number of items in the sample.")
  }
  if (!identical(opts$estimator, "mpu") && is.finite(res$sum_book) && res$sum_book > opts$population_value) {
    fns <- c(fns, "Warning: The sum of sample book values exceeds the total population book value.")
  }

  report$table(
    "estimation_table",
    est_title,
    columns   = main_cols,
    rows      = list(list(
      estimate    = .audit_safe_num(res$est),
      uncertainty = .audit_safe_num(res$unc),
      lower       = .audit_safe_num(res$lb),
      upper       = .audit_safe_num(res$ub)
    )),
    footnotes = if (length(fns) > 0L) fns else NULL
  )

  # Scatter Plot (non-MPU)
  if (isTRUE(opts$correlation_plot) && !identical(opts$estimator, "mpu") && !is.null(res$book_vals)) {
    p_sc <- .plot_book_audit_scatter(
      book_values      = res$book_vals,
      audit_values     = res$audit_vals,
      row_ids          = res$row_ids,
      show_correlation = TRUE,
      show_ids         = FALSE,
      book_label       = .audit_disp(data, opts$book_values),
      audit_label      = .audit_disp(data, opts$audit_values)
    )
    if (!is.null(p_sc)) {
      report$plot("correlation_plot", "Scatter Plot", p_sc, width = 460L, height = 340L)
    }
  }

  # Prior and Posterior Distribution Plot
  if (isTRUE(opts$prior_and_posterior_plot)) {
    p_pp <- .plot_estimation_prior_posterior(res)
    if (!is.null(p_pp)) {
      report$plot("prior_posterior_plot", "Prior and Posterior Distribution", p_pp, width = 480L, height = 320L)
    }
  }

  report
}
