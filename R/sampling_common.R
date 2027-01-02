# Shared cached compute steps and report emitters for the 7 Audit Sampling
# analyses (`auditClassicalPlanning`, `auditBayesianPlanning`, `auditSelection`,
# `auditClassicalEvaluation`, `auditBayesianEvaluation`,
# `auditClassicalWorkflow`, `auditBayesianWorkflow`).

# ── Shared Option Field Constructors ─────────────────────────────────────────

.audit_sampling_objective_fields <- function() {
  list(
    materiality_test      = jaspNg::opt_bool(default = TRUE),
    materiality_type      = jaspNg::opt_enum(c("materiality_rel", "materiality_abs"), default = "materiality_rel"),
    materiality_rel_val   = jaspNg::opt_proportion(default = 0.01),
    materiality_abs_val   = jaspNg::opt_number(default = 0.0, min = 0.0),
    min_precision_test    = jaspNg::opt_bool(default = FALSE),
    min_precision_rel_val = jaspNg::opt_proportion(default = 0.02),
    conf_level            = jaspNg::opt_ci(default = 0.95)
  )
}

.audit_arm_fields <- function() {
  list(
    ir         = jaspNg::opt_enum(c("high", "medium", "low", "custom"), default = "high"),
    ir_custom  = jaspNg::opt_proportion(default = 1.0, alias = "irCustom"),
    cr         = jaspNg::opt_enum(c("high", "medium", "low", "custom"), default = "high"),
    cr_custom  = jaspNg::opt_proportion(default = 1.0, alias = "crCustom"),
    car        = jaspNg::opt_enum(c("high", "medium", "low", "custom"), default = "high"),
    car_custom = jaspNg::opt_proportion(default = 1.0, alias = "carCustom")
  )
}

.audit_prior_fields <- function(default_method = "default") {
  list(
    prior_method      = jaspNg::opt_enum(c("default", "param", "sample", "impartial", "arm", "strict"), default = default_method),
    alpha             = jaspNg::opt_number(default = 1.0, min = 0.0),
    beta              = jaspNg::opt_number(default = 1.0, min = 0.0),
    n_prior           = jaspNg::opt_int(default = 1L, min = 1L),
    x_prior           = jaspNg::opt_number(default = 0.0, min = 0.0),
    expected_pop_rate = jaspNg::opt_proportion(default = 0.0)
  )
}

# Workaround for CRAN `jfa` 0.7.5 infinite loop in `jfa::auditPrior()` when
# `method == "impartial"`, `likelihood == "hypergeometric"`, and `expected > 0`.
# Inside `jfa::auditPrior()`, `.comp_ub_bayes("less", 0.5, "hypergeometric", ...)`
# returns an integer count in `0..N.units` instead of a proportion, so the
# `while (median > materiality)` loop never terminates whenever `expected * N >= 1`.
# Solve the exact impartial Beta-Binomial condition
#   P(K < ceiling(materiality * N)) = 0.5
# along `jfa`'s mode-preserving parameterization
#   alpha = 1 + k * expected, beta = 1 + k * (1 - expected)
# via `stats::uniroot()` and construct the canonical `jfaPrior` object via
# `jfa::auditPrior(method = "param", ...)`.
.audit_make_impartial_hypergeom_prior <- function(conf_level, materiality, expected_rate, N_units) {
  N_int <- ceiling(as.numeric(N_units))
  mat   <- as.numeric(materiality)
  exp_r <- as.numeric(expected_rate)
  K_M   <- max(1, ceiling(mat * N_int))

  k_star <- 0.0
  if (K_M - 1 < N_int) {
    f_bb <- function(k) {
      extraDistr::pbbinom(
        q     = K_M - 1,
        size  = N_int,
        alpha = 1.0 + k * exp_r,
        beta  = 1.0 + k * (1.0 - exp_r)
      ) - 0.5
    }
    lo <- 1e-8
    f_lo <- f_bb(lo)
    if (!is.finite(f_lo) || f_lo < 0.0) {
      hi <- 1.0
      f_hi <- f_bb(hi)
      while (is.finite(f_hi) && f_hi < 0.0 && hi < 1e7) {
        hi <- hi * 2.0
        f_hi <- f_bb(hi)
      }
      if (is.finite(f_hi) && f_hi >= 0.0) {
        k_star <- stats::uniroot(f_bb, interval = c(lo, hi), tol = 1e-10)$root
      } else {
        # Discrete boundary fallback: if even the Binomial(N, exp_r) limit has
        # P(K < K_M) < 0.5, solve the continuous Beta impartial condition.
        f_beta <- function(k) {
          stats::pbeta(mat, shape1 = 1.0 + k * exp_r, shape2 = 1.0 + k * (1.0 - exp_r)) - 0.5
        }
        hi_b <- 1.0
        while (f_beta(hi_b) < 0.0 && hi_b < 1e7) hi_b <- hi_b * 2.0
        if (f_beta(lo) < 0.0 && f_beta(hi_b) >= 0.0) {
          k_star <- stats::uniroot(f_beta, interval = c(lo, hi_b), tol = 1e-10)$root
        }
      }
    }
  }

  prior_x <- k_star * exp_r
  prior_n <- 1.0 + k_star
  a_star  <- 1.0 + prior_x
  b_star  <- prior_n - prior_x

  pr <- jfa::auditPrior(
    method      = "param",
    conf.level  = conf_level,
    materiality = mat,
    expected    = exp_r,
    likelihood  = "hypergeometric",
    N.units     = N_int,
    alpha       = a_star,
    beta        = b_star
  )
  pr$method                 <- "impartial"
  pr$description$implicit.x <- prior_x
  pr$description$implicit.n <- prior_n
  pr$specifics              <- list(p.h1 = 0.5, p.h0 = 0.5)
  pr
}

# Shared helper constructing a `jfa::auditPrior` object with normalized N.units
.audit_make_jfa_prior <- function(prior_method, conf_level, materiality, expected_rate,
                                  likelihood, N_units, ir_val, cr_val, car_val,
                                  n_prior, x_prior, alpha_p, beta_p) {
  nu <- if (!is.null(N_units) && length(N_units) > 0L && all(is.finite(N_units)) && sum(N_units) > 0) {
    sum(as.numeric(N_units))
  } else {
    NULL
  }
  exp_r <- as.numeric(expected_rate)
  if (identical(prior_method, "impartial") &&
      identical(likelihood, "hypergeometric") &&
      !is.null(nu) && is.finite(nu) && nu > 0 &&
      !is.null(materiality) && is.numeric(materiality) && length(materiality) == 1L &&
      is.finite(materiality) && materiality > 0 && materiality < 1 &&
      length(exp_r) == 1L && is.finite(exp_r) && exp_r > 0 && exp_r < materiality) {
    return(.audit_make_impartial_hypergeom_prior(conf_level, materiality, exp_r, nu))
  }
  jfa::auditPrior(
    method      = prior_method,
    conf.level  = conf_level,
    materiality = materiality,
    expected    = exp_r,
    likelihood  = likelihood,
    N.units     = nu,
    ir          = ir_val,
    cr          = cr_val * car_val,
    n           = as.integer(n_prior),
    x           = as.numeric(x_prior),
    alpha       = as.numeric(alpha_p),
    beta        = as.numeric(beta_p)
  )
}

# ── Cached Compute Steps (Mode A BLAKE3 CAS) ─────────────────────────────────

.step_audit_planning <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  bayesian, materiality_test, materiality_val, min_precision_test,
  min_precision_rel_val, expected_type, expected_val, likelihood,
  N_units, conf_level, by_step, max_n, prior_method, expected_pop_rate,
  ir_val, cr_val, car_val, n_prior, x_prior, alpha_p, beta_p
) {
  mat <- if (isTRUE(materiality_test)) as.numeric(materiality_val) else NULL
  mpr <- if (isTRUE(min_precision_test)) as.numeric(min_precision_rel_val) else NULL
  nu  <- if (!is.null(N_units) && is.finite(N_units) && N_units > 0) as.numeric(N_units) else NULL

  .audit_with_jfa_options({
    eff_conf <- if (isTRUE(bayesian)) conf_level else 1.0 - ((1.0 - conf_level) / (ir_val * cr_val * car_val))
    prior <- if (isTRUE(bayesian)) {
      .audit_make_jfa_prior(
        prior_method, conf_level, mat, expected_pop_rate, likelihood, nu,
        ir_val, cr_val, car_val, n_prior, x_prior, alpha_p, beta_p
      )
    } else {
      FALSE
    }
    res <- jfa::planning(
      materiality   = mat,
      min.precision = mpr,
      expected      = as.numeric(expected_val),
      likelihood    = likelihood,
      N.units       = nu,
      conf.level    = eff_conf,
      prior         = prior,
      by            = as.integer(by_step),
      max           = as.integer(max_n)
    )
    res$N.units <- as.numeric(N_units %||% 0)
    res
  })
}

# Separated known/unknown misstatement Bayesian planning (exact Classic algorithm)
.step_audit_separated_planning <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  view, values_col, materiality_test, materiality_val, min_precision_test,
  min_precision_rel_val, expected_type, expected_val, conf_level, by_step,
  max_n, prior_method, expected_pop_rate, ir_val, cr_val, car_val,
  n_prior, x_prior, alpha_p, beta_p
) {
  df <- view$to_data_frame()
  bv <- jaspNg::jasp_coerce_numeric(df[[values_col]], label = values_col, allow_na = TRUE, allow_inf = TRUE)
  bv <- bv[is.finite(bv)]
  N_units <- sum(bv)
  N_items <- length(bv)
  mat <- if (isTRUE(materiality_test)) as.numeric(materiality_val) else NULL

  .audit_with_jfa_options({
    prior <- .audit_make_jfa_prior(
      prior_method, conf_level, mat, expected_pop_rate, "binomial", N_units,
      ir_val, cr_val, car_val, n_prior, x_prior, alpha_p, beta_p
    )
    a0 <- prior$description$alpha
    b0 <- prior$description$beta
    cs_bv <- cumsum(bv)
    sufficient <- FALSE
    chosen_n <- NA_integer_
    chosen_start <- 1L
    chosen_m_seen <- 0.0

    for (n_try in seq.int(as.integer(by_step), as.integer(max_n), by = as.integer(by_step))) {
      jaspNg::jasp_check_cancelled()
      interval <- N_units / n_try
      top_idx <- which(bv > interval)
      m_seen <- sum(bv[top_idx])

      seed_val <- as.integer(round(abs(-0.4083114 + by_step + N_units)))
      upper_sp <- max(1L, as.integer(floor(interval - 1)))
      sp <- jaspNg::jasp_with_optional_seed(TRUE, seed_val, sample.int(upper_sp, size = 1L))

      sel_pts <- sp + seq.int(0L, n_try - 1L) * interval
      idx <- vapply(sel_pts, function(pt) {
        w <- which(pt < cs_bv)
        if (length(w) > 0L) w[1L] else N_items
      }, integer(1L))
      u_idx <- unique(idx)
      bot_vals <- bv[u_idx]
      bot_vals <- bot_vals[bot_vals <= interval]
      m_seen <- m_seen + sum(bot_vals)
      m_seen_pct <- m_seen / N_units

      if (identical(expected_type, "expected_all")) {
        ks <- seq.int(0L, n_try)
      } else if (identical(expected_type, "expected_rel")) {
        ks <- seq.int(0L, as.integer(ceiling(n_try * expected_val)))
      } else {
        ks <- seq.int(0L, as.integer(ceiling(expected_val)))
      }
      a <- a0 + ks
      b <- b0 + n_try - ks
      v95 <- stats::qbeta(conf_level, a, b)
      v_mode <- (a - 1) / (a + b - 2)
      rel_inacc <- v95 - v_mode
      corr_inacc <- min_precision_rel_val * (1 / max(1e-12, 1 - m_seen_pct))
      adj_mat <- if (!is.null(mat)) mat / max(1e-12, 1 - m_seen_pct) else Inf

      ok_prec <- !isTRUE(min_precision_test) || all(rel_inacc <= corr_inacc)
      ok_mat  <- !isTRUE(materiality_test) || all(v95 < adj_mat)
      if (ok_prec && ok_mat) {
        sufficient <- TRUE
        chosen_n <- n_try
        chosen_start <- sp
        chosen_m_seen <- m_seen
        break
      }
    }

    if (!sufficient) {
      stop("the sample size is larger than 'max'", call. = FALSE)
    }
    adj_mat <- if (!is.null(mat)) mat / max(1e-12, 1 - (chosen_m_seen / N_units)) else NA_real_
    exp_err <- if (identical(expected_type, "expected_abs")) ceiling(expected_val) else ceiling(chosen_n * expected_val)
    a_po <- a0 + exp_err
    b_po <- b0 + chosen_n - exp_err
    ub_po <- stats::qbeta(conf_level, a_po, b_po)
    mode_po <- (a_po - 1) / (a_po + b_po - 2)
    hyp <- if (!is.null(mat) && is.finite(adj_mat)) {
      p1 <- stats::pbeta(adj_mat, a_po, b_po)
      p0 <- stats::pbeta(adj_mat, a_po, b_po, lower.tail = FALSE)
      o1 <- p1 / max(1e-300, p0)
      list(p.h1 = p1, p.h0 = p0, odds.h1 = o1, bf.h1 = o1 / prior$hypotheses$odds.h1)
    } else {
      list(p.h1 = NA_real_, p.h0 = NA_real_, odds.h1 = NA_real_, bf.h1 = NA_real_)
    }
    post <- list(
      likelihood = "binomial",
      description = list(density = "beta", alpha = a_po, beta = b_po),
      statistics = list(
        mean = a_po / (a_po + b_po),
        median = stats::qbeta(0.5, a_po, b_po),
        mode = mode_po,
        lb = 0.0,
        ub = ub_po,
        precision = ub_po - mode_po
      ),
      hypotheses = hyp
    )
    list(
      n = chosen_n,
      x = if (identical(expected_type, "expected_abs")) expected_val else expected_val * chosen_n,
      conf.level = conf_level,
      materiality = mat,
      adjustedMateriality = adj_mat,
      N.units = N_units,
      N.items = N_items,
      expected = exp_err,
      likelihood = "binomial",
      prior = prior,
      posterior = post,
      start = chosen_start
    )
  })
}

.step_audit_planning_comparisons <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  bayesian, materiality_test, materiality_val, min_precision_test,
  min_precision_rel_val, expected_val, likelihood, N_units, conf_level,
  by_step, max_n, prior_method, expected_pop_rate, ir_val, cr_val, car_val,
  n_prior, x_prior, alpha_p, beta_p
) {
  mat <- if (isTRUE(materiality_test)) as.numeric(materiality_val) else NULL
  mpr <- if (isTRUE(min_precision_test)) as.numeric(min_precision_rel_val) else NULL
  N_int <- if (!is.null(N_units) && is.finite(N_units) && N_units > 0) ceiling(as.numeric(N_units)) else 0
  nu <- if (N_int > 0) N_int else NULL
  eff_conf <- if (isTRUE(bayesian)) conf_level else 1.0 - ((1.0 - conf_level) / (ir_val * cr_val * car_val))

  .audit_with_jfa_options({
    # 1. Across probability distributions
    liks <- if (N_int > 0) c("poisson", "binomial", "hypergeometric") else c("poisson", "binomial")
    dist_names <- if (isTRUE(bayesian)) {
      if (N_int > 0) c("Gamma", "Beta", "Beta-binomial") else c("Gamma", "Beta")
    } else {
      if (N_int > 0) c("Poisson", "Binomial", "Hypergeometric") else c("Poisson", "Binomial")
    }
    dist_res <- tryCatch({
      ns <- numeric(length(liks))
      ks <- numeric(length(liks))
      for (i in seq_along(liks)) {
        jaspNg::jasp_check_cancelled()
        pr <- if (isTRUE(bayesian)) {
          .audit_make_jfa_prior(
            prior_method, conf_level, mat, expected_pop_rate, liks[i], nu,
            ir_val, cr_val, car_val, n_prior, x_prior, alpha_p, beta_p
          )
        } else {
          FALSE
        }
        r <- jfa::planning(
          conf.level = eff_conf, materiality = mat, min.precision = mpr,
          expected = as.numeric(expected_val), likelihood = liks[i],
          N.units = nu, by = as.integer(by_step), max = as.integer(max_n), prior = pr
        )
        ns[i] <- r$n
        ks[i] <- r$x
      }
      list(ok = TRUE, names = dist_names, n = ns, k = ks)
    }, error = function(e) list(ok = FALSE, error = conditionMessage(e)))

    # 2. Across expected errors (0, 1, 2, 3)
    err_res <- tryCatch({
      pr <- if (isTRUE(bayesian)) {
        .audit_make_jfa_prior(
          prior_method, conf_level, mat, expected_pop_rate, likelihood, nu,
          ir_val, cr_val, car_val, n_prior, x_prior, alpha_p, beta_p
        )
      } else {
        FALSE
      }
      ns <- numeric(4L)
      for (k_err in 0:3) {
        jaspNg::jasp_check_cancelled()
        r <- jfa::planning(
          conf.level = eff_conf, materiality = mat, min.precision = mpr,
          likelihood = likelihood, expected = k_err,
          N.units = nu, by = as.integer(by_step), max = as.integer(max_n), prior = pr
        )
        ns[k_err + 1L] <- r$n
      }
      list(ok = TRUE, errors = 0:3, n = ns)
    }, error = function(e) list(ok = FALSE, error = conditionMessage(e)))

    list(distributions = dist_res, errors = err_res)
  })
}

# Cached book value descriptive summary (used in Workflow Procedure stage)
.step_book_descriptives <- jaspNg::jasp_step(cache = "auto") %jasp% function(view, id_col, values_col) {
  df <- view$to_data_frame()
  keep <- !is.na(df[[id_col]])
  if (!.audit_null_or_empty(values_col)) {
    bv_raw <- jaspNg::jasp_coerce_numeric(df[[values_col]], label = values_col, allow_na = TRUE, allow_inf = TRUE)
    keep <- keep & is.finite(bv_raw)
  }
  df <- df[keep, , drop = FALSE]
  n_items <- nrow(df)
  n_unique <- length(unique(as.character(df[[id_col]])))

  if (!.audit_null_or_empty(values_col)) {
    bv <- jaspNg::jasp_coerce_numeric(df[[values_col]], label = values_col, allow_na = TRUE, allow_inf = TRUE)
    ms <- jaspStatsNg::js_safe_mean_and_std(bv)
    qs <- as.numeric(stats::quantile(bv, probs = c(0.25, 0.50, 0.75), na.rm = TRUE, names = FALSE))
    list(
      N.items        = n_items,
      N.items.unique = n_unique,
      N.units        = sum(bv),
      N.units.abs    = sum(abs(bv)),
      mean           = ms$mean,
      sd             = ms$sd,
      quantile       = qs,
      values         = bv
    )
  } else {
    list(
      N.items        = n_items,
      N.items.unique = n_unique,
      N.units        = as.numeric(n_items),
      N.units.abs    = as.numeric(n_items),
      mean           = NA_real_,
      sd             = NA_real_,
      quantile       = c(NA_real_, NA_real_, NA_real_),
      values         = numeric(0)
    )
  }
}

# Cached selection compute step using CRAN alias bridge
.step_audit_selection <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  view, id_col, values_col, rank_col, add_cols,
  size_n, units, sampling_method, start_method, start_val,
  seed, randomize, override_start = NULL
) {
  df <- view$to_data_frame(include_row_id = TRUE)
  cols_used <- unique(c(
    id_col,
    if (!.audit_null_or_empty(values_col)) values_col,
    if (!.audit_null_or_empty(rank_col)) rank_col,
    add_cols
  ))
  # Listwise NA exclusion across selected columns (matches Classic)
  keep <- rep(TRUE, nrow(df))
  for (cn in cols_used) {
    keep <- keep & !is.na(df[[cn]])
  }
  df <- df[keep, , drop = FALSE]
  if (nrow(df) < 1L) stop("No valid observations remain after excluding missing values.", call. = FALSE)
  if (length(unique(as.character(df[[id_col]]))) != nrow(df)) {
    stop("You must specify unique item ID's. The row numbers of the data set are sufficient.", call. = FALSE)
  }

  # Rename to safe CRAN aliases so D11 tokens never leak into jfa internals
  amap <- jaspNg::jasp_alias_map(cols_used, prefix = "c")
  safe_df <- jaspNg::jasp_rename_to_safe(df[, cols_used, drop = FALSE], amap)
  id_s  <- unname(amap$to_safe[id_col])
  val_s <- if (!.audit_null_or_empty(values_col)) unname(amap$to_safe[values_col]) else NULL
  rnk_s <- if (!.audit_null_or_empty(rank_col)) unname(amap$to_safe[rank_col]) else NULL

  safe_df[[id_s]] <- as.character(safe_df[[id_s]])
  if (!is.null(val_s)) safe_df[[val_s]] <- jaspNg::jasp_coerce_numeric(safe_df[[val_s]], label = values_col, allow_na = TRUE, allow_inf = TRUE)
  if (!is.null(rnk_s)) safe_df[[rnk_s]] <- jaspNg::jasp_coerce_numeric(safe_df[[rnk_s]], label = rank_col, allow_na = TRUE, allow_inf = TRUE)

  eff_units <- if (identical(units, "values") && !is.null(val_s)) "values" else "items"
  N_units <- if (identical(eff_units, "items")) nrow(safe_df) else sum(safe_df[[val_s]])
  n_req <- as.integer(size_n)

  if (!identical(sampling_method, "random") && n_req > N_units) {
    stop(sprintf(
      "You cannot use an interval-based selection method because the sample size exceeds the population size of %s. Please change the selection method to random sampling.",
      format(N_units, scientific = FALSE)
    ), call. = FALSE)
  }

  interval <- N_units / max(1L, n_req)
  if (identical(sampling_method, "interval") && is.null(override_start) &&
      identical(start_method, "fixedStart") && start_val > interval) {
    stop(sprintf(
      "Starting point is outside the range of the selection interval of 1 to %s. Please choose a starting point < %s.",
      round(interval, 3), round(interval, 3)
    ), call. = FALSE)
  }

  eff_start <- if (!is.null(override_start)) as.integer(override_start) else as.integer(start_val)
  need_seed <- !identical(sampling_method, "interval") || isTRUE(randomize) ||
    (identical(sampling_method, "interval") && identical(start_method, "randomStart") && is.null(override_start))

  res <- .audit_with_jfa_options(
    set_seed = need_seed,
    seed     = as.integer(seed),
    expr     = {
      if (is.null(override_start) && identical(sampling_method, "interval") &&
          identical(start_method, "randomStart")) {
        eff_start <- sample.int(max(1L, as.integer(floor(interval))), size = 1L)
      }
      jfa::selection(
        data      = safe_df,
        size      = n_req,
        units     = eff_units,
        method    = sampling_method,
        values    = val_s,
        order     = rnk_s,
        start     = eff_start,
        replace   = FALSE,
        randomize = isTRUE(randomize)
      )
    }
  )

  # Map sample columns back to original (token) names + capture base row IDs
  samp <- as.data.frame(res$sample, stringsAsFactors = FALSE)
  inv_map <- amap$to_orig
  for (sc in names(inv_map)) {
    if (sc %in% names(samp)) {
      names(samp)[names(samp) == sc] <- inv_map[[sc]]
    }
  }
  # Full-dataset indicator aligned with df[["__row_id"]]
  indicator_vec <- integer(nrow(df))
  r_idx <- as.integer(samp$row)
  indicator_vec[r_idx] <- as.integer(samp$times)

  # Compute interval strata table data when MUS + interval/cell
  interval_info <- NULL
  if (identical(eff_units, "values") && !(sampling_method %in% c("random", "sieve")) && !is.null(val_s)) {
    iv_thresh <- if (identical(sampling_method, "cell")) res$interval * 2.0 else res$interval
    bv_all <- safe_df[[val_s]]
    bv_sel <- as.numeric(samp[[values_col]])
    top_pop <- bv_all[bv_all > iv_thresh]
    bot_pop <- bv_all[bv_all <= iv_thresh]
    bot_sel <- bv_sel[bv_sel <= iv_thresh]
    top_val <- sum(top_pop)
    bot_pop_val <- sum(bot_pop)
    bot_sel_val <- sum(bot_sel)
    interval_info <- list(
      N_items_total = nrow(safe_df),
      N_items_top   = length(top_pop),
      N_items_bot   = nrow(safe_df) - length(top_pop),
      N_units_total = res$N.units,
      N_units_top   = top_val,
      N_units_bot   = bot_pop_val,
      n_units_total = res$n.units,
      n_units_top   = res$n.units - length(bot_sel),
      n_units_bot   = length(bot_sel),
      n_items_total = length(top_pop) + length(bot_sel),
      n_items_top   = length(top_pop),
      n_items_bot   = length(bot_sel),
      val_total     = bot_sel_val + top_val,
      val_top       = top_val,
      val_bot       = bot_sel_val,
      pct_total     = if (res$N.units > 0) (bot_sel_val + top_val) / res$N.units else NA_real_,
      pct_top       = if (length(top_pop) == 0L) 0.0 else 1.0,
      pct_bot       = if (bot_pop_val > 0) bot_sel_val / bot_pop_val else 0.0
    )
  }

  list(
    sample        = samp,
    n.units       = as.integer(res$n.units),
    n.items       = as.integer(res$n.items),
    N.units       = as.numeric(res$N.units),
    N.items       = as.integer(res$N.items),
    interval      = as.numeric(res$interval %||% NA_real_),
    start         = as.integer(res$start %||% eff_start),
    units         = eff_units,
    method        = sampling_method,
    indicator_vec = indicator_vec,
    base_row_ids  = as.integer(df[["__row_id"]]),
    interval_info = interval_info
  )
}

# Cached evaluation compute step (supports stats, data, pdata, binary, continuous,
# stringer.lta, hurdle.beta, stratified, partial pooling, and separateMisstatement)
.step_audit_evaluation <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  view, data_type, bayesian, method, lta, hurdle, pooling, separate_misstatement,
  area, materiality_test, materiality_val, min_precision_test, min_precision_rel_val,
  conf_level, ir_val, cr_val, car_val, prior_method, expected_val,
  n_prior, x_prior, alpha_p, beta_p, n_stat, x_stat, N_items_in, N_units_in,
  id_col, values_col, values_audit_col, times_col, stratum_col,
  critical_negative, critical_action, annotation_mode,
  iter = 2000L, warmup = 1000L, chains = 4L, mcmc_seed = 1L
) {
  mat <- if (isTRUE(materiality_test)) as.numeric(materiality_val) else NULL
  eff_conf <- if (isTRUE(bayesian)) conf_level else 1.0 - ((1.0 - conf_level) / (ir_val * cr_val * car_val))

  # Helper to build prior
  build_prior <- function(N_u, lik) {
    if (!isTRUE(bayesian)) return(FALSE)
    exp_rate <- if (prior_method %in% c("impartial", "arm")) as.numeric(expected_val) else 0.0
    .audit_make_jfa_prior(
      prior_method, eff_conf, mat, exp_rate, lik, N_u,
      ir_val, cr_val, car_val, n_prior, x_prior, alpha_p, beta_p
    )
  }

  # Summary statistics mode (no dataset required!)
  if (identical(data_type, "stats")) {
    nu <- if (!is.null(N_units_in) && is.finite(N_units_in) && N_units_in > 0) as.numeric(N_units_in) else NULL
    return(.audit_with_jfa_options(
      iter = iter, warmup = warmup, chains = chains, seed = mcmc_seed, set_seed = isTRUE(bayesian),
      expr = {
        pr <- build_prior(nu, method)
        res <- jfa::evaluation(
          conf.level  = eff_conf,
          materiality = mat,
          n           = as.integer(n_stat),
          x           = as.numeric(x_stat),
          method      = method,
          prior       = pr,
          N.units     = nu,
          alternative = area
        )
        list(
          eval       = res,
          N_items    = as.numeric(N_items_in %||% 0),
          N_units    = as.numeric(N_units_in %||% 0),
          is_binary  = FALSE,
          sample_df  = NULL
        )
      }
    ))
  }

  # Data-backed mode ("data" or "pdata")
  df_full <- view$to_data_frame(include_row_id = TRUE)
  cols_used <- unique(c(
    id_col,
    if (!.audit_null_or_empty(values_col)) values_col,
    values_audit_col,
    if (!.audit_null_or_empty(times_col)) times_col,
    if (!.audit_null_or_empty(stratum_col)) stratum_col
  ))

  # Compute population totals BEFORE filtering sample if data_type == "pdata"
  N_items <- as.numeric(N_items_in %||% 0)
  N_units <- as.numeric(N_units_in %||% 0)
  if (identical(data_type, "pdata")) {
    if (!.audit_null_or_empty(values_col)) {
      bv_pop <- jaspNg::jasp_coerce_numeric(df_full[[values_col]], label = values_col, allow_na = TRUE, allow_inf = TRUE)
      if (!.audit_null_or_empty(stratum_col)) {
        st_pop <- jaspNg::jasp_to_factor(df_full[[stratum_col]])
        ok_p <- is.finite(bv_pop) & !is.na(st_pop)
        lvls <- jaspNg::jasp_factor_levels(st_pop)
        st_f <- factor(as.character(st_pop[ok_p]), levels = lvls)
        N_items <- as.numeric(table(st_f))
        N_units <- as.numeric(tapply(bv_pop[ok_p], st_f, sum, default = 0))
      } else {
        ok_p <- is.finite(bv_pop)
        N_items <- sum(ok_p)
        N_units <- sum(bv_pop[ok_p])
      }
    } else {
      ok_p <- !is.na(df_full[[id_col]])
      N_items <- sum(ok_p)
      N_units <- as.numeric(N_items)
    }
  }

  # Filter valid sample rows
  keep <- rep(TRUE, nrow(df_full))
  for (cn in cols_used) {
    keep <- keep & !is.na(df_full[[cn]])
  }
  df <- df_full[keep, , drop = FALSE]
  if (!.audit_null_or_empty(times_col)) {
    tv <- jaspNg::jasp_coerce_numeric(df[[times_col]], label = times_col, allow_na = TRUE, allow_inf = TRUE)
    df <- df[is.finite(tv) & tv > 0, , drop = FALSE]
  }
  if (isTRUE(critical_negative) && identical(critical_action, "remove") && !.audit_null_or_empty(values_col)) {
    bv_tmp <- jaspNg::jasp_coerce_numeric(df[[values_col]], label = values_col, allow_na = TRUE, allow_inf = TRUE)
    df <- df[is.finite(bv_tmp) & bv_tmp >= 0, , drop = FALSE]
  }
  if (nrow(df) < 1L) stop("No valid audited observations found in the sample.", call. = FALSE)
  if (length(unique(as.character(df[[id_col]]))) != nrow(df)) {
    stop("You must specify unique item ID's. The row numbers of the data set are sufficient.", call. = FALSE)
  }

  # Safe CRAN alias mapping
  amap <- jaspNg::jasp_alias_map(cols_used, prefix = "e")
  safe_df <- jaspNg::jasp_rename_to_safe(df[, cols_used, drop = FALSE], amap)
  id_s   <- unname(amap$to_safe[id_col])
  val_s  <- if (!.audit_null_or_empty(values_col)) unname(amap$to_safe[values_col]) else NULL
  aud_s  <- unname(amap$to_safe[values_audit_col])
  tms_s  <- if (!.audit_null_or_empty(times_col)) unname(amap$to_safe[times_col]) else NULL
  str_s  <- if (!.audit_null_or_empty(stratum_col)) unname(amap$to_safe[stratum_col]) else NULL

  safe_df[[id_s]]  <- as.character(safe_df[[id_s]])
  safe_df[[aud_s]] <- jaspNg::jasp_coerce_numeric(safe_df[[aud_s]], label = values_audit_col, allow_na = TRUE, allow_inf = TRUE)
  if (!is.null(val_s)) safe_df[[val_s]] <- jaspNg::jasp_coerce_numeric(safe_df[[val_s]], label = values_col, allow_na = TRUE, allow_inf = TRUE)
  if (!is.null(tms_s)) safe_df[[tms_s]] <- jaspNg::jasp_coerce_numeric(safe_df[[tms_s]], label = times_col, allow_na = TRUE, allow_inf = TRUE)
  if (!is.null(str_s)) safe_df[[str_s]] <- jaspNg::jasp_to_factor(safe_df[[str_s]])

  is_binary <- identical(annotation_mode, "binary") ||
    (is.null(annotation_mode) && all(unique(safe_df[[aud_s]]) %in% c(0, 1)))
  if (identical(annotation_mode, "binary") && !all(safe_df[[aud_s]] %in% c(0, 1))) {
    stop("The audit result variable should contain only 0's (correct) and 1's (incorrect).", call. = FALSE)
  }
  if (!is_binary && is.null(val_s)) {
    stop("Book values must be provided for continuous audit values.", call. = FALSE)
  }

  # Recompute materiality_val if absolute materiality with pdata
  nu_arg <- if (sum(N_units) <= 0 || (identical(data_type, "data") && !is.null(str_s))) NULL else N_units
  ni_arg <- if (sum(N_items) <= 0 || (identical(data_type, "data") && !is.null(str_s))) NULL else N_items

  # Build clean sample dataframe for tables & scatter plot (using canonical column names)
  sample_clean <- data.frame(
    `_row_id`    = as.integer(df[["__row_id"]]),
    id           = safe_df[[id_s]],
    values_audit = safe_df[[aud_s]],
    times        = if (!is.null(tms_s)) safe_df[[tms_s]] else rep(1.0, nrow(safe_df)),
    check.names  = FALSE,
    stringsAsFactors = FALSE
  )
  if (!is.null(val_s)) sample_clean$values <- safe_df[[val_s]]
  if (!is.null(str_s)) sample_clean$stratum <- as.character(safe_df[[str_s]])

  res <- .audit_with_jfa_options(
    iter = iter, warmup = warmup, chains = chains, seed = mcmc_seed, set_seed = isTRUE(bayesian),
    expr = {
      pr <- build_prior(nu_arg, method)

      # Separated known/unknown misstatement Bayesian evaluation
      if (isTRUE(bayesian) && isTRUE(separate_misstatement) && !is.null(val_s)) {
        bv <- safe_df[[val_s]]
        av <- safe_df[[aud_s]]
        tv <- if (!is.null(tms_s)) safe_df[[tms_s]] else rep(1.0, length(bv))
        n_eff <- sum(tv)
        k_cnt <- sum(bv != av)
        over <- bv - av
        unseen_val <- max(1e-12, sum(N_units) - sum(bv))
        taints <- over / bv
        t_sum <- sum(taints * tv)
        a_po <- pr$description$alpha + t_sum
        b_po <- pr$description$beta + n_eff - t_sum
        post_mode <- (a_po - 1) / (a_po + b_po - 2)
        Vs <- sum(over)
        Vt <- post_mode * unseen_val
        Vt_ub <- stats::qbeta(eff_conf, shape1 = a_po, shape2 = b_po) * unseen_val
        V <- Vs + Vt
        V_ub <- Vs + Vt_ub
        V_frac <- V / sum(N_units)
        V_ub_frac <- V_ub / sum(N_units)
        prec_frac <- (V_ub - V) / sum(N_units)
        adj_mat <- if (!is.null(mat)) mat / max(1e-12, 1.0 - sum(bv) / sum(N_units)) else NA_real_
        hyp <- if (!is.null(mat) && is.finite(adj_mat)) {
          p1 <- stats::pbeta(adj_mat, a_po, b_po)
          p0 <- stats::pbeta(adj_mat, a_po, b_po, lower.tail = FALSE)
          o1 <- p1 / max(1e-300, p0)
          list(p.h1 = p1, p.h0 = p0, odds.h1 = o1, bf.h1 = o1 / pr$hypotheses$odds.h1)
        } else {
          list(p.h1 = NA_real_, p.h0 = NA_real_, odds.h1 = NA_real_, bf.h1 = NA_real_)
        }
        ub_u <- stats::qbeta(eff_conf, a_po, b_po)
        post <- list(
          description = list(density = "beta", alpha = a_po, beta = b_po),
          likelihood  = "binomial",
          statistics  = list(
            median    = stats::qbeta(0.5, a_po, b_po),
            mean      = a_po / (a_po + b_po),
            mode      = post_mode,
            lb        = 0.0,
            ub        = ub_u,
            precision = ub_u - post_mode
          ),
          hypotheses = hyp
        )
        list(
          ub = V_ub_frac, lb = 0.0, precision = prec_frac,
          x = k_cnt, t = t_sum, n = n_eff,
          prior = pr, posterior = post,
          conf.level = eff_conf, method = "binomial", likelihood = "binomial",
          mle = V_frac, materiality = mat, N.units = sum(N_units),
          adjustedMateriality = adj_mat, unseenValue = unseen_val
        )
      } else if (is_binary) {
        if (is.null(str_s)) {
          tv <- if (!is.null(tms_s)) safe_df[[tms_s]] else rep(1.0, nrow(safe_df))
          jfa::evaluation(
            conf.level  = eff_conf,
            materiality = mat,
            n           = sum(tv),
            x           = sum(tv[safe_df[[aud_s]] == 1]),
            method      = method,
            N.units     = nu_arg,
            prior       = pr,
            alternative = area
          )
        } else {
          st_f <- safe_df[[str_s]]
          tab_n <- as.numeric(table(st_f))
          tab_x <- as.numeric(tapply(safe_df[[aud_s]] == 1, st_f, sum, default = 0))
          names(tab_n) <- levels(st_f)
          names(tab_x) <- levels(st_f)
          jfa::evaluation(
            conf.level  = eff_conf,
            materiality = mat,
            n           = tab_n,
            x           = tab_x,
            method      = method,
            N.units     = nu_arg,
            prior       = pr,
            alternative = area,
            pooling     = if (isTRUE(bayesian) && isTRUE(pooling)) "partial" else "none"
          )
        }
      } else {
        eff_method <- method
        if (identical(eff_method, "stringer.binomial") && isTRUE(lta)) {
          eff_method <- "stringer.lta"
        }
        if (isTRUE(bayesian) && isTRUE(hurdle) && identical(eff_method, "binomial")) {
          eff_method <- "hurdle.beta"
        }
        eff_pooling <- if (isTRUE(bayesian) && isTRUE(pooling)) "partial" else "none"
        use_times <- if (!is.null(tms_s) && (!isTRUE(bayesian) || !identical(eff_pooling, "partial"))) tms_s else NULL
        jfa::evaluation(
          data         = safe_df,
          times        = use_times,
          conf.level   = eff_conf,
          materiality  = mat,
          values       = val_s,
          values.audit = aud_s,
          alternative  = area,
          method       = eff_method,
          N.items      = ni_arg,
          N.units      = nu_arg,
          prior        = pr,
          strata       = str_s,
          pooling      = eff_pooling
        )
      }
    }
  )

  list(
    eval      = res,
    N_items   = sum(N_items),
    N_units   = sum(N_units),
    is_binary = is_binary,
    sample_df = sample_clean
  )
}

# Cached sequential BF trajectory for Bayesian evaluation
.step_audit_eval_sequential <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  taints_rep, materiality, method, alternative, prior_obj, N_units
) {
  n_tot <- length(taints_rep)
  if (n_tot < 1L) return(list(n = integer(0), bf = numeric(0)))
  # Subsample gracefully for very large n while preserving exact endpoints
  if (n_tot <= 200L) {
    idx <- seq_len(n_tot)
  } else {
    idx <- unique(as.integer(round(seq(1, n_tot, length.out = 200L))))
  }
  nu <- if (!is.null(N_units) && is.finite(N_units) && N_units > 0) as.numeric(N_units) else NULL
  bf <- numeric(length(idx))
  .audit_with_jfa_options({
    for (k in seq_along(idx)) {
      jaspNg::jasp_check_cancelled()
      i <- idx[k]
      sub_t <- if (identical(method, "hypergeometric")) {
        sum(ceiling(taints_rep[seq_len(i)]))
      } else {
        sum(taints_rep[seq_len(i)])
      }
      bf[k] <- tryCatch(
        jfa::evaluation(
          materiality = materiality,
          method      = method,
          alternative = alternative,
          prior       = prior_obj,
          N.units     = nu,
          n           = i,
          x           = sub_t
        )$posterior$hypotheses$bf.h1,
        error = function(e) NA_real_
      )
    }
  })
  list(n = c(0L, idx), bf = c(1.0, bf))
}

# Cached book-vs-taint correlation assumption check (uses stats::cor.test + bstats::bcor.test)
.step_audit_assumptions <- jaspNg::jasp_step(cache = "auto") %jasp% function(book_vals, audit_vals, conf_level) {
  bv <- as.numeric(book_vals)
  av <- as.numeric(audit_vals)
  ok <- is.finite(bv) & is.finite(av) & bv != 0
  bv <- bv[ok]
  av <- av[ok]
  taint <- (bv - av) / bv
  nz <- taint != 0
  bv_nz <- bv[nz]
  t_nz  <- taint[nz]
  if (length(t_nz) < 3L) {
    return(list(n = length(t_nz), ok = FALSE, reason = if (length(t_nz) == 0L) "no_misstatements" else "too_few"))
  }
  jaspNg::jasp_with_sandbox_guards({
    ct <- stats::cor.test(x = bv_nz, y = t_nz, alternative = "less", method = "pearson", conf.level = conf_level)
    bt <- bstats::bcor.test(x = bv_nz, y = t_nz, alternative = "less", method = "pearson")
    list(
      ok        = TRUE,
      n         = length(t_nz),
      r         = unname(as.numeric(ct$estimate)),
      upper_ci  = as.numeric(ct$conf.int[2L]),
      p_value   = as.numeric(ct$p.value),
      bf_minus0 = as.numeric(bt$less$bf)
    )
  })
}

# ── Shared Report Emitters ───────────────────────────────────────────────────

.emit_audit_arm_section <- function(report, opts, risks) {
  if (!identical(opts$prior_method, "arm") || !isTRUE(opts$materiality_test)) return(invisible(NULL))
  .audit_section(report, "audit_risk_model", "Audit Risk Model", function(sec) {
    if (isTRUE(opts$explanatory_text)) {
      sec$text(
        "arm_intro",
        sprintf(
          "The Audit Risk Model reduces the required information from the sample using prior assessments of inherent risk (%s = %.2f%%), control risk (%s = %.2f%%), and analytical risk (%s = %.2f%%). To maintain an audit risk of %.2f%%, the required sampling risk is %.2f%%.",
          opts$ir, risks$ir * 100, opts$cr, risks$cr * 100,
          opts$car, risks$car * 100, risks$ar * 100, risks$dr * 100
        )
      )
    }
    sec$text(
      "arm_formula",
      sprintf(
        "**Audit risk (%.2f%%) = Inherent risk (%s = %.2f%%) \u00d7 Control risk (%s = %.2f%%) \u00d7 Analytical risk (%s = %.2f%%) \u00d7 Sampling risk (%.2f%%)**",
        risks$ar * 100, opts$ir, risks$ir * 100, opts$cr, risks$cr * 100,
        opts$car, risks$car * 100, risks$dr * 100
      )
    )
    if (!(identical(opts$ir, "custom") && identical(opts$cr, "custom") && identical(opts$car, "custom"))) {
      sec$table(
        "arm_defaults_table",
        "Default Settings Audit Risk Model",
        columns = list(
          jaspNg::jasp_col("category", "", "string"),
          jaspNg::jasp_col("ir",  "Inherent risk",   "percent"),
          jaspNg::jasp_col("cr",  "Control risk",    "percent"),
          jaspNg::jasp_col("car", "Analytical risk", "percent")
        ),
        rows = data.frame(
          category = c("High", "Medium", "Low"),
          ir       = c(1.00, 0.63, 0.40),
          cr       = c(1.00, 0.52, 0.34),
          car      = c(1.00, 0.50, 0.25),
          stringsAsFactors = FALSE
        ),
        footnotes = c(sprintf("Selected: IR = %s, CR = %s, CAR = %s.", opts$ir, opts$cr, opts$car))
      )
    }
  })
}

.emit_prior_posterior_table <- function(sec, stage, opts, state, likelihood) {
  prior <- state$prior
  post  <- state$posterior
  if (is.null(prior) || is.null(post)) return(invisible(NULL))

  N <- state$N.units %||% 0
  n <- state$n %||% 0
  if (!identical(post$description$density, "MCMC")) {
    form_pr <- switch(likelihood,
      "poisson"        = sprintf("gamma(\u03b1 = %.3f, \u03b2 = %.3f)", prior$description$alpha, prior$description$beta),
      "binomial"       = sprintf("beta(\u03b1 = %.3f, \u03b2 = %.3f)", prior$description$alpha, prior$description$beta),
      "hypergeometric" = sprintf("beta-binomial(N = %s, \u03b1 = %.3f, \u03b2 = %.3f)", format(N, scientific = FALSE), prior$description$alpha, prior$description$beta),
      as.character(prior$description$density %||% "")
    )
    form_po <- switch(likelihood,
      "poisson"        = sprintf("gamma(\u03b1 = %.3f, \u03b2 = %.3f)", post$description$alpha, post$description$beta),
      "binomial"       = sprintf("beta(\u03b1 = %.3f, \u03b2 = %.3f)", post$description$alpha, post$description$beta),
      "hypergeometric" = sprintf("beta-binomial(N = %s, \u03b1 = %.3f, \u03b2 = %.3f)", format(max(0, N - n), scientific = FALSE), post$description$alpha, post$description$beta),
      as.character(post$description$density %||% "")
    )
  } else {
    form_pr <- "Nonparametric"
    form_po <- "Nonparametric"
  }

  include_hyp <- isTRUE(opts$materiality_test) && !identical(opts$area, "two.sided") &&
    !is.null(prior$hypotheses) && !is.null(post$hypotheses)

  cols <- list(
    jaspNg::jasp_col("v",    "",                "string"),
    jaspNg::jasp_col("form", "Functional form", "string")
  )
  if (include_hyp) {
    cols <- c(cols, list(
      jaspNg::jasp_col("hMin",  "Support H\u208b",             "number"),
      jaspNg::jasp_col("hPlus", "Support H\u208a",             "number"),
      jaspNg::jasp_col("odds",  "Ratio H\u208b / H\u208a",     "number")
    ))
  }
  cols <- c(cols, list(
    jaspNg::jasp_col("mean",      "Mean",   "number"),
    jaspNg::jasp_col("median",    "Median", "number"),
    jaspNg::jasp_col("mode",      "Mode",   "number"),
    jaspNg::jasp_col("bound",     sprintf("%g%% Upper bound", round(opts$conf_level * 100, 2)), "number"),
    jaspNg::jasp_col("precision", "Precision", "number")
  ))

  pr_st <- prior$statistics; po_st <- post$statistics
  pr_h  <- prior$hypotheses; po_h  <- post$hypotheses
  rows_df <- data.frame(
    v         = c("Prior", "Posterior", "Shift"),
    form      = c(form_pr, form_po, ""),
    mean      = jaspNg::jasp_cell_num(c(pr_st$mean, po_st$mean, po_st$mean - pr_st$mean)),
    median    = jaspNg::jasp_cell_num(c(pr_st$median, po_st$median, po_st$median - pr_st$median)),
    mode      = jaspNg::jasp_cell_num(c(pr_st$mode, po_st$mode, po_st$mode - pr_st$mode)),
    bound     = jaspNg::jasp_cell_num(c(pr_st$ub, po_st$ub, po_st$ub - pr_st$ub)),
    precision = jaspNg::jasp_cell_num(c(pr_st$precision, po_st$precision, NA_real_)),
    stringsAsFactors = FALSE
  )
  if (include_hyp) {
    rows_df$hMin  <- jaspNg::jasp_cell_num(c(pr_h$p.h1, po_h$p.h1, po_h$p.h1 / pr_h$p.h1))
    rows_df$hPlus <- jaspNg::jasp_cell_num(c(pr_h$p.h0, po_h$p.h0, po_h$p.h0 / pr_h$p.h0))
    rows_df$odds  <- jaspNg::jasp_cell_num(c(pr_h$odds.h1, po_h$odds.h1, po_h$bf.h1))
  }

  fn <- character(0)
  if (include_hyp && !is.null(state$materiality) && is.finite(state$materiality)) {
    if (!identical(likelihood, "hypergeometric")) {
      fn <- c(fn, sprintf("H\u208b: \u03b8 < %.3f vs. H\u208a: \u03b8 > %.3f.", state$materiality, state$materiality))
    } else {
      km <- ceiling(state$materiality * N)
      fn <- c(fn, sprintf("H\u208b: \u03b8 < %g vs. H\u208a: \u03b8 \u2265 %g.", km, km))
    }
  }

  title <- if (identical(stage, "planning")) {
    "Descriptive Statistics for Prior and Expected Posterior Distribution"
  } else {
    "Descriptive Statistics for Prior and Posterior Distribution"
  }
  sec$table(
    "prior_posterior_table",
    title,
    columns   = cols,
    rows      = rows_df,
    footnotes = if (length(fn) > 0L) fn else NULL
  )
}

# Shared Planning Stage runner (used by Classical/Bayesian Planning and Workflows)
.run_planning_stage <- function(report, opts, bayesian, workflow = FALSE,
                                N_units_override = NULL, book_view = NULL, values_col = NULL) {
  N_units <- if (!is.null(N_units_override)) as.numeric(N_units_override) else as.numeric(opts$n_units %||% 0)
  risks <- .audit_arm_calc(
    conf_level = opts$conf_level,
    ir = opts$ir, ir_custom = opts$ir_custom,
    cr = opts$cr, cr_custom = opts$cr_custom,
    car = opts$car, car_custom = opts$car_custom
  )

  mat_val <- if (identical(opts$materiality_type, "materiality_rel")) {
    as.numeric(opts$materiality_rel_val)
  } else if (N_units > 0) {
    as.numeric(opts$materiality_abs_val) / N_units
  } else {
    0.0
  }
  exp_val <- if (identical(opts$expected_type, "expected_rel")) {
    as.numeric(opts$expected_rel_val)
  } else if (identical(opts$expected_type, "expected_abs")) {
    as.numeric(opts$expected_abs_val)
  } else {
    0.0
  }

  # Procedure text for standalone planning
  if (!isTRUE(workflow) && isTRUE(opts$explanatory_text)) {
    .audit_section(report, "procedure", "Procedure", function(sec) {
      conf_lbl <- if (!isTRUE(bayesian)) sprintf("%.2f%%", (1 - risks$dr) * 100) else sprintf("%.2f%%", opts$conf_level * 100)
      mat_lbl  <- if (identical(opts$materiality_type, "materiality_rel")) sprintf("%.2f%%", mat_val * 100) else format(opts$materiality_abs_val, scientific = FALSE)
      txt <- if (!isTRUE(opts$materiality_test) && !isTRUE(opts$min_precision_test)) {
        "Select one or both sampling objectives to begin planning an audit sample."
      } else if (isTRUE(opts$materiality_test) && !isTRUE(opts$min_precision_test)) {
        sprintf("The objective of this sampling procedure is to show with %s confidence that the misstatement in the population is lower than the performance materiality of %s.", conf_lbl, mat_lbl)
      } else if (!isTRUE(opts$materiality_test) && isTRUE(opts$min_precision_test)) {
        sprintf("The objective of this sampling procedure is to estimate the misstatement in the population with %s confidence and a minimum precision of %.2f%%.", conf_lbl, opts$min_precision_rel_val * 100)
      } else {
        sprintf("The objective of this sampling procedure is to show with %s confidence and a minimum precision of %.2f%% that the misstatement in the population is lower than the performance materiality of %s.", conf_lbl, opts$min_precision_rel_val * 100, mat_lbl)
      }
      sec$text("procedure_text", txt)
    })
  }

  if (!isTRUE(opts$materiality_test) && !isTRUE(opts$min_precision_test)) {
    return(NULL)
  }

  if (!isTRUE(workflow)) {
    .emit_audit_arm_section(report, opts, risks)
  }

  # Readiness & validation checks
  ready <- TRUE
  if (isTRUE(opts$materiality_test)) {
    if (identical(opts$materiality_type, "materiality_abs")) {
      ready <- opts$materiality_abs_val > 0 && N_units > 0
    } else {
      ready <- opts$materiality_rel_val > 0
    }
  }

  err_msg <- NULL
  if (ready) {
    if (isTRUE(opts$materiality_test) && identical(opts$materiality_type, "materiality_abs") && opts$materiality_abs_val >= N_units) {
      err_msg <- "Analysis not possible: The materiality is higher than, or equal to the total value of the observations."
    } else if (identical(opts$expected_type, "expected_abs") && N_units > 0 && exp_val >= N_units) {
      err_msg <- "Analysis not possible: The expected errors are equal to, or higher than, the number of units in the population."
    } else if (identical(opts$expected_type, "expected_abs") && N_units > 0 && exp_val != 0 &&
               isTRUE(opts$materiality_test) && exp_val >= ceiling(mat_val * N_units)) {
      err_msg <- "Analysis not possible: The expected errors are higher than the performance materiality."
    } else if (identical(opts$expected_type, "expected_rel") && exp_val != 0 &&
               isTRUE(opts$materiality_test) && exp_val >= mat_val) {
      err_msg <- "Analysis not possible: The expected errors are higher than the performance materiality."
    } else if (risks$dr >= 1.0 && identical(opts$prior_method, "arm")) {
      err_msg <- "The sampling risk is equal to or higher than 100%. Please re-specify the values for Inherent, Control, or Analytical risk, or the confidence."
    } else if (isTRUE(bayesian) && !isTRUE(opts$materiality_test) && opts$prior_method %in% c("impartial", "arm")) {
      err_msg <- "You cannot incorporate this prior information into your analysis because you are not testing against a performance materiality."
    } else if (isTRUE(bayesian) && isTRUE(opts$materiality_test) &&
               opts$prior_method %in% c("impartial", "arm") && opts$expected_pop_rate >= mat_val) {
      err_msg <- "The prior expected misstatement rate in the population is larger than the performance materiality."
    } else if (identical(opts$likelihood, "hypergeometric") && N_units <= 0) {
      err_msg <- "The hypergeometric / beta-binomial likelihood requires a positive population size (N)."
    }
  }

  plan_state <- NULL
  if (ready && is.null(err_msg)) {
    plan_try <- tryCatch({
      if (isTRUE(bayesian) && isTRUE(opts$separate_misstatement) && !is.null(book_view) && !.audit_null_or_empty(values_col)) {
        .step_audit_separated_planning(
          view                  = book_view,
          values_col            = values_col,
          materiality_test      = isTRUE(opts$materiality_test),
          materiality_val       = mat_val,
          min_precision_test    = isTRUE(opts$min_precision_test),
          min_precision_rel_val = opts$min_precision_rel_val,
          expected_type         = opts$expected_type,
          expected_val          = exp_val,
          conf_level            = opts$conf_level,
          by_step               = opts$by,
          max_n                 = opts$max,
          prior_method          = opts$prior_method,
          expected_pop_rate     = opts$expected_pop_rate %||% 0.0,
          ir_val                = risks$ir,
          cr_val                = risks$cr,
          car_val               = risks$car,
          n_prior               = opts$n_prior %||% 1L,
          x_prior               = opts$x_prior %||% 0.0,
          alpha_p               = opts$alpha %||% 1.0,
          beta_p                = opts$beta %||% 1.0
        )
      } else {
        .step_audit_planning(
          bayesian              = isTRUE(bayesian),
          materiality_test      = isTRUE(opts$materiality_test),
          materiality_val       = mat_val,
          min_precision_test    = isTRUE(opts$min_precision_test),
          min_precision_rel_val = opts$min_precision_rel_val,
          expected_type         = opts$expected_type,
          expected_val          = exp_val,
          likelihood            = opts$likelihood,
          N_units               = N_units,
          conf_level            = opts$conf_level,
          by_step               = opts$by,
          max_n                 = opts$max,
          prior_method          = opts$prior_method %||% "default",
          expected_pop_rate     = opts$expected_pop_rate %||% 0.0,
          ir_val                = risks$ir,
          cr_val                = risks$cr,
          car_val               = risks$car,
          n_prior               = opts$n_prior %||% 1L,
          x_prior               = opts$x_prior %||% 0.0,
          alpha_p               = opts$alpha %||% 1.0,
          beta_p                = opts$beta %||% 1.0
        )
      }
    }, error = function(e) e)

    if (inherits(plan_try, "error")) {
      raw_msg <- conditionMessage(plan_try)
      err_msg <- if (grepl("larger than 'max'", raw_msg, fixed = TRUE)) {
        sprintf("You cannot achieve your current sampling objectives with this population. The resulting sample size exceeds the maximum of %d. Adjust the maximum option accordingly.", opts$max)
      } else {
        sprintf("An error occurred: %s", raw_msg)
      }
    } else {
      plan_state <- plan_try
    }
  }

  .audit_section(report, "planning", "Planning", function(sec) {
    if (!is.null(err_msg)) {
      sec$callout("planning_error", err_msg, level = "error", title = "Planning Error")
      return(invisible(NULL))
    }

    if (isTRUE(opts$explanatory_text) && !is.null(plan_state)) {
      dist_lbl <- if (isTRUE(bayesian)) {
        switch(opts$likelihood, "poisson" = "gamma", "binomial" = "beta", "beta-binomial")
      } else {
        opts$likelihood
      }
      sec$text(
        "planning_text",
        sprintf(
          "The minimum sample size required to achieve the specified sampling objectives under the %s distribution, assuming %.3g expected misstatements, is **n = %d**.",
          dist_lbl, as.numeric(plan_state$x), as.integer(plan_state$n)
        )
      )
    }

    # Planning Summary Table
    col_t <- .audit_col_type_for_display(opts$display)
    cols <- list(jaspNg::jasp_col("label", "", "string"))
    if (isTRUE(opts$materiality_test)) {
      cols <- c(cols, list(jaspNg::jasp_col("materiality", "Performance materiality", col_t)))
    }
    if (isTRUE(opts$min_precision_test)) {
      cols <- c(cols, list(jaspNg::jasp_col("precision", "Min. precision", col_t)))
    }
    if (isTRUE(opts$materiality_test) && identical(opts$prior_method, "arm")) {
      cols <- c(cols, list(
        jaspNg::jasp_col("ir",  "Inherent risk",   col_t),
        jaspNg::jasp_col("cr",  "Control risk",    col_t),
        jaspNg::jasp_col("car", "Analytical risk", col_t),
        jaspNg::jasp_col("dr",  "Sampling risk",   col_t)
      ))
    } else {
      cols <- c(cols, list(jaspNg::jasp_col("ar", "Audit risk", col_t)))
    }
    x_type <- if (identical(opts$expected_type, "expected_all")) "string" else "number"
    cols <- c(cols, list(
      jaspNg::jasp_col("x", "Tolerable misstatements", x_type),
      jaspNg::jasp_col("n", "Minimum sample size",     "int")
    ))

    row <- list(label = "Value")
    if (isTRUE(opts$materiality_test)) row$materiality <- jaspNg::jasp_cell_num(mat_val)
    if (isTRUE(opts$min_precision_test)) row$precision <- jaspNg::jasp_cell_num(opts$min_precision_rel_val)
    if (isTRUE(opts$materiality_test) && identical(opts$prior_method, "arm")) {
      row$ir  <- jaspNg::jasp_cell_num(risks$ir)
      row$cr  <- jaspNg::jasp_cell_num(risks$cr)
      row$car <- jaspNg::jasp_cell_num(risks$car)
      row$dr  <- jaspNg::jasp_cell_num(risks$dr)
    } else {
      row$ar <- jaspNg::jasp_cell_num(risks$ar)
    }

    fns <- character(0)
    if (is.null(plan_state)) {
      row$x <- NULL
      row$n <- NULL
      fns <- c(fns, "Insufficient information: specify a positive materiality (and population size if absolute).")
    } else {
      row$x <- if (identical(opts$expected_type, "expected_all")) {
        sprintf("0 - %d", as.integer(plan_state$n))
      } else {
        jaspNg::jasp_cell_num(plan_state$x)
      }
      row$n <- jaspNg::jasp_cell_int(plan_state$n)
      if (!isTRUE(bayesian)) {
        fns <- c(fns, switch(opts$likelihood,
          "poisson"        = sprintf("The minimum sample size is based on the Poisson distribution (\u03bb = %.4f).", (plan_state$materiality %||% 0) * plan_state$n),
          "binomial"       = sprintf("The minimum sample size is based on the binomial distribution (p = %.4f).", plan_state$materiality %||% 0),
          "hypergeometric" = sprintf("The minimum sample size is based on the hypergeometric distribution (N = %s, K = %s).", format(N_units, scientific = FALSE), format(ceiling(N_units * (plan_state$materiality %||% 0)), scientific = FALSE))
        ))
      } else {
        pr_d <- plan_state$prior$description
        fns <- c(fns, switch(opts$likelihood,
          "poisson"        = sprintf("The minimum sample size is based on the gamma distribution (\u03b1 = %.3f, \u03b2 = %.3f).", pr_d$alpha, pr_d$beta),
          "binomial"       = sprintf("The minimum sample size is based on the beta distribution (\u03b1 = %.3f, \u03b2 = %.3f).", pr_d$alpha, pr_d$beta),
          "hypergeometric" = sprintf("The minimum sample size is based on the beta-binomial distribution (N = %s, \u03b1 = %.3f, \u03b2 = %.3f).", format(N_units, scientific = FALSE), pr_d$alpha, pr_d$beta)
        ))
      }
      if (N_units > 0 && plan_state$n > N_units) {
        fns <- c(fns, sprintf("Warning: The minimum sample size (%d) is larger than the number of units in the population (%s).", as.integer(plan_state$n), format(ceiling(N_units), scientific = FALSE)))
      } else if (N_units > 0 && plan_state$n > 0) {
        fns <- c(fns, sprintf("Based on this sample size, the selection interval spans %.2f units.", N_units / plan_state$n))
      }
    }

    sec$table(
      "planning_summary",
      "Planning Summary",
      columns   = cols,
      rows      = list(row),
      footnotes = if (length(fns) > 0L) fns else NULL
    )

    if (is.null(plan_state)) return(invisible(NULL))

    # Bayesian Prior & Expected Posterior Table
    if (isTRUE(bayesian) && isTRUE(opts$table_prior)) {
      .emit_prior_posterior_table(sec, "planning", opts, plan_state, opts$likelihood)
    }

    # Sample Size Comparison Plots
    if (isTRUE(opts$plot_sample_sizes) && isTRUE(opts$materiality_test) && !isTRUE(opts$separate_misstatement)) {
      comp <- .step_audit_planning_comparisons(
        bayesian              = isTRUE(bayesian),
        materiality_test      = isTRUE(opts$materiality_test),
        materiality_val       = mat_val,
        min_precision_test    = isTRUE(opts$min_precision_test),
        min_precision_rel_val = opts$min_precision_rel_val,
        expected_val          = exp_val,
        likelihood            = opts$likelihood,
        N_units               = N_units,
        conf_level            = opts$conf_level,
        by_step               = opts$by,
        max_n                 = opts$max,
        prior_method          = opts$prior_method %||% "default",
        expected_pop_rate     = opts$expected_pop_rate %||% 0.0,
        ir_val                = risks$ir,
        cr_val                = risks$cr,
        car_val               = risks$car,
        n_prior               = opts$n_prior %||% 1L,
        x_prior               = opts$x_prior %||% 0.0,
        alpha_p               = opts$alpha %||% 1.0,
        beta_p                = opts$beta %||% 1.0
      )
      if (isTRUE(comp$distributions$ok)) {
        p_dist <- .plot_sample_size_distributions(comp$distributions$names, comp$distributions$n, comp$distributions$k)
        if (!is.null(p_dist)) {
          sec$plot("plot_sample_sizes_dist", "Minimum Sample Sizes Across Probability Distributions", p_dist, width = 480L, height = 220L)
        }
      } else {
        sec$callout("plot_sample_sizes_dist_err", comp$distributions$error, level = "warning")
      }
      if (isTRUE(comp$errors$ok)) {
        p_err <- .plot_sample_size_errors(comp$errors$errors, comp$errors$n)
        if (!is.null(p_err)) {
          sec$plot("plot_sample_sizes_errors", "Minimum Sample Sizes Across Expected Errors", p_err, width = 420L, height = 220L)
        }
      } else {
        sec$callout("plot_sample_sizes_errors_err", comp$errors$error, level = "warning")
      }
    }

    # Classical Presumed Error Distribution Plot
    if (!isTRUE(bayesian) && isTRUE(opts$plot_error_dist)) {
      p_ed <- .plot_classical_error_dist(
        likelihood  = opts$likelihood,
        n           = plan_state$n,
        x_expected  = plan_state$x,
        materiality = plan_state$materiality,
        N_units     = N_units
      )
      if (!is.null(p_ed)) {
        lik_lbl <- switch(opts$likelihood, "poisson" = "Poisson", "binomial" = "Binomial", "Hypergeometric")
        sec$plot("plot_error_dist", sprintf("Presumed %s Distribution", lik_lbl), p_ed, width = 460L, height = 300L)
      }
    }

    # Bayesian Prior & Expected Posterior Plot
    if (isTRUE(bayesian) && isTRUE(opts$plot_prior)) {
      p_pp <- .plot_audit_prior_posterior(
        prior_obj      = plan_state$prior,
        posterior_obj  = plan_state$posterior,
        materiality    = plan_state$materiality,
        conf_level     = opts$conf_level,
        alternative    = opts$area %||% "less",
        show_posterior = isTRUE(opts$plot_prior_with_posterior),
        show_info      = FALSE,
        N_units        = N_units
      )
      if (!is.null(p_pp)) {
        ttl <- if (isTRUE(opts$plot_prior_with_posterior)) "Prior and Expected Posterior Distribution" else "Prior Distribution"
        sec$plot("plot_prior_posterior", ttl, p_pp, width = 480L, height = 320L)
      }
    }

    # Bayesian Prior Predictive Plot
    if (isTRUE(bayesian) && isTRUE(opts$plot_prior_predictive) && !identical(opts$likelihood, "hypergeometric")) {
      p_pred <- .plot_predictive_dist(plan_state$prior, size = plan_state$n, title_prefix = "Prior")
      if (!is.null(p_pred)) {
        sec$plot("plot_prior_predictive", "Prior Predictive Distribution", p_pred, width = 480L, height = 300L)
      }
    }
  })

  plan_state
}

# Shared Selection Stage emitter (used by auditSelection and Workflows)
.run_selection_stage <- function(report, data, opts, size_n, workflow = FALSE, override_start = NULL) {
  id_col     <- opts$id
  values_col <- opts$values
  rank_col   <- opts$rank
  add_cols   <- opts$variables %||% character(0)

  if (is.null(data) || .audit_null_or_empty(id_col) || as.integer(size_n) <= 0L) {
    .audit_section(report, "selection", "Selection", function(sec) {
      sec$table(
        "selection_summary",
        "Selection Summary",
        columns = list(
          jaspNg::jasp_col("size",       "No. units",             "int"),
          jaspNg::jasp_col("items",      "No. items",             "int"),
          jaspNg::jasp_col("percentage", "% of population size",  "percent")
        ),
        rows = list(),
        footnotes = c("Specify an Item ID variable and a positive sample size to select an audit sample.")
      )
    })
    return(NULL)
  }

  cols_needed <- unique(c(
    id_col,
    if (!.audit_null_or_empty(values_col)) values_col,
    if (!.audit_null_or_empty(rank_col)) rank_col,
    add_cols
  ))
  view <- data$select(cols_needed)

  sel_try <- tryCatch(
    .step_audit_selection(
      view            = view,
      id_col          = id_col,
      values_col      = values_col,
      rank_col        = rank_col,
      add_cols        = add_cols,
      size_n          = as.integer(size_n),
      units           = opts$units,
      sampling_method = opts$sampling_method,
      start_method    = opts$start_method,
      start_val       = opts$start,
      seed            = opts$seed,
      randomize       = isTRUE(opts$randomize),
      override_start  = override_start
    ),
    error = function(e) e
  )

  if (inherits(sel_try, "error")) {
    .audit_section(report, "selection", "Selection", function(sec) {
      sec$callout("selection_error", .audit_clean_error(sel_try, data = data), level = "error", title = "Selection Error")
    })
    return(NULL)
  }

  sel_state <- sel_try
  eff_units <- sel_state$units
  id_lbl  <- .audit_disp(data, id_col)
  val_lbl <- if (!.audit_null_or_empty(values_col)) .audit_disp(data, values_col) else ""

  .audit_section(report, "selection", "Selection", function(sec) {
    if (isTRUE(opts$explanatory_text)) {
      m_lbl <- switch(sel_state$method,
        "random"   = "random",
        "interval" = "fixed interval",
        "cell"     = "cell",
        "sieve"    = "sieve",
        sel_state$method
      )
      u_lbl <- if (identical(eff_units, "items")) "items" else "monetary units"
      sec$text(
        "selection_text",
        sprintf(
          "From the population of %d items, %d sampling units (%s) were selected (%d unique items) using the %s method.",
          sel_state$N.items, sel_state$n.units, u_lbl, sel_state$n.items, m_lbl
        )
      )
    }

    # 1. Selection Summary Table
    sum_cols <- list(
      jaspNg::jasp_col("size",  "No. units", "int"),
      jaspNg::jasp_col("items", "No. items", "int")
    )
    sum_row <- list(
      size  = jaspNg::jasp_cell_int(sel_state$n.units),
      items = jaspNg::jasp_cell_int(sel_state$n.items)
    )
    if (identical(eff_units, "values") && !.audit_null_or_empty(values_col)) {
      sel_val <- sum(abs(as.numeric(sel_state$sample[[values_col]])), na.rm = TRUE)
      sum_cols <- c(sum_cols, list(
        jaspNg::jasp_col("value",      "Selection value",       "number"),
        jaspNg::jasp_col("percentage", "% of population value", "percent")
      ))
      sum_row$value      <- jaspNg::jasp_cell_num(sel_val)
      sum_row$percentage <- jaspNg::jasp_cell_num(if (sel_state$N.units > 0) sel_val / sel_state$N.units else NA_real_)
    } else {
      sum_cols <- c(sum_cols, list(
        jaspNg::jasp_col("percentage", "% of population size", "percent")
      ))
      sum_row$percentage <- jaspNg::jasp_cell_num(if (sel_state$N.units > 0) sel_state$n.units / sel_state$N.units else NA_real_)
    }

    fn_sel <- switch(sel_state$method,
      "interval" = sprintf("From each interval of size %.2f, unit %d is selected%s.",
                           sel_state$interval, sel_state$start,
                           if (identical(opts$start_method, "randomStart")) sprintf(" using seed %d", opts$seed) else ""),
      "cell"     = sprintf("The sample is drawn with seed %d and intervals of size %.2f.", opts$seed, sel_state$interval),
      "random"   = sprintf("The sample is drawn with seed %d.", opts$seed),
      "sieve"    = sprintf("The random numbers are generated with seed %d.", opts$seed),
      ""
    )
    sec$table(
      "selection_summary",
      "Selection Summary",
      columns   = sum_cols,
      rows      = list(sum_row),
      footnotes = if (nzchar(fn_sel)) c(fn_sel) else NULL
    )

    # 2. Monetary Interval Stratum Table (MUS + interval/cell)
    if (!is.null(sel_state$interval_info)) {
      iv <- sel_state$interval_info
      iv_fac <- if (identical(sel_state$method, "cell")) "twice the" else "a single"
      sec$table(
        "selection_interval",
        "Information about Monetary Interval Selection",
        columns = list(
          jaspNg::jasp_col("stratum",    "",                 "string"),
          jaspNg::jasp_col("N_items",    "Items",            "int"),
          jaspNg::jasp_col("N_units",    "Value",            "number"),
          jaspNg::jasp_col("n_items",    "Selected items",   "int"),
          jaspNg::jasp_col("n_units",    "Selected units",   "int"),
          jaspNg::jasp_col("value",      "Selection value",  "number"),
          jaspNg::jasp_col("percentage", "% of total value", "percent")
        ),
        rows = data.frame(
          stratum    = c("Total", "Top stratum", "Bottom stratum"),
          N_items    = jaspNg::jasp_cell_int(c(iv$N_items_total, iv$N_items_top, iv$N_items_bot)),
          N_units    = jaspNg::jasp_cell_num(c(iv$N_units_total, iv$N_units_top, iv$N_units_bot)),
          n_items    = jaspNg::jasp_cell_int(c(iv$n_items_total, iv$n_items_top, iv$n_items_bot)),
          n_units    = jaspNg::jasp_cell_int(c(iv$n_units_total, iv$n_units_top, iv$n_units_bot)),
          value      = jaspNg::jasp_cell_num(c(iv$val_total,     iv$val_top,     iv$val_bot)),
          percentage = jaspNg::jasp_cell_num(c(iv$pct_total,     iv$pct_top,     iv$pct_bot)),
          stringsAsFactors = FALSE
        ),
        footnotes = c(sprintf("The top stratum consists of all items with a book value larger than %s interval.", iv_fac))
      )
    }

    # 3. Descriptive Statistics for Sample
    if (isTRUE(opts$table_descriptives)) {
      desc_vars <- unique(c(
        if (!.audit_null_or_empty(rank_col)) rank_col,
        if (!.audit_null_or_empty(values_col)) values_col,
        add_cols
      ))
      d_rows <- list(list(name = "Items", cases = sel_state$n.items, mean = NULL, median = NULL,
                          sd = NULL, var = NULL, range = NULL, minimum = NULL, maximum = NULL))
      for (vc in desc_vars) {
        vec <- sel_state$sample[[vc]]
        vlbl <- .audit_disp(data, vc)
        if (is.numeric(vec)) {
          vv <- vec[is.finite(vec)]
          ms <- jaspStatsNg::js_safe_mean_and_std(vv)
          d_rows[[length(d_rows) + 1L]] <- list(
            name    = vlbl,
            cases   = length(vv),
            mean    = jaspNg::jasp_cell_num(ms$mean),
            median  = if (length(vv) > 0L) jaspNg::jasp_cell_num(stats::median(vv)) else NULL,
            sd      = jaspNg::jasp_cell_num(ms$sd),
            var     = jaspNg::jasp_cell_num(jaspStatsNg::js_safe_var(vv)),
            range   = if (length(vv) > 0L) jaspNg::jasp_cell_num(max(vv) - min(vv)) else NULL,
            minimum = if (length(vv) > 0L) jaspNg::jasp_cell_num(min(vv)) else NULL,
            maximum = if (length(vv) > 0L) jaspNg::jasp_cell_num(max(vv)) else NULL
          )
        } else {
          d_rows[[length(d_rows) + 1L]] <- list(
            name = vlbl, cases = length(vec), mean = NULL, median = NULL,
            sd = NULL, var = NULL, range = NULL, minimum = NULL, maximum = NULL
          )
        }
      }
      sec$table(
        "selection_descriptives",
        "Descriptive Statistics for Sample",
        columns = list(
          jaspNg::jasp_col("name",    "",               "string"),
          jaspNg::jasp_col("cases",   "Valid cases",    "int"),
          jaspNg::jasp_col("mean",    "Mean",           "number"),
          jaspNg::jasp_col("median",  "Median",         "number"),
          jaspNg::jasp_col("sd",      "Std. deviation", "number"),
          jaspNg::jasp_col("var",     "Variance",       "number"),
          jaspNg::jasp_col("range",   "Range",          "number"),
          jaspNg::jasp_col("minimum", "Minimum",        "number"),
          jaspNg::jasp_col("maximum", "Maximum",        "number")
        ),
        rows = d_rows
      )
    }

    # 4. Selected Items Table
    if (isTRUE(opts$table_sample)) {
      samp_df <- sel_state$sample
      if (isTRUE(opts$table_sample_sort) && !.audit_null_or_empty(values_col)) {
        bv_s <- as.numeric(samp_df[[values_col]])
        ord <- if (identical(opts$table_sample_sort_order, "descending")) order(-bv_s) else order(bv_s)
        samp_df <- samp_df[ord, , drop = FALSE]
      }
      disp_cols <- unique(c(
        id_col,
        if (!.audit_null_or_empty(values_col)) values_col,
        if (!.audit_null_or_empty(rank_col)) rank_col,
        add_cols
      ))
      t_cols <- list(
        jaspNg::jasp_col("row",      "Row",      "int"),
        jaspNg::jasp_col("selected", "Selected", "int")
      )
      t_df <- data.frame(
        row      = jaspNg::jasp_cell_int(samp_df$row),
        selected = jaspNg::jasp_cell_int(samp_df$times),
        stringsAsFactors = FALSE
      )
      for (i in seq_along(disp_cols)) {
        cn <- disp_cols[i]
        ck <- paste0("col_", i)
        vec <- samp_df[[cn]]
        is_num <- identical(cn, values_col) || identical(cn, rank_col) || is.numeric(vec)
        t_cols[[length(t_cols) + 1L]] <- jaspNg::jasp_col(ck, .audit_disp(data, cn), if (is_num) "number" else "string")
        t_df[[ck]] <- if (is_num) jaspNg::jasp_cell_num(vec) else as.character(vec)
      }
      sec$table("selection_sample_table", "Selected Items", columns = t_cols, rows = t_df)
    }
  })

  # Emit NEO output_column / output_dataset for standalone auditSelection
  if (!isTRUE(workflow)) {
    ind_name <- jaspNg::jasp_cell_str(opts$name_indicator, default = "")
    if (nzchar(ind_name)) {
      jaspNg::jasp_emit_output_column(
        report      = report,
        target      = data,
        key         = "selection_indicator",
        name        = ind_name,
        values      = as.integer(sel_state$indicator_vec),
        row_ids     = sel_state$base_row_ids,
        column_type = "ordinal",
        description = sprintf("Audit selection count (%s %s, n = %d)", sel_state$method, eff_units, sel_state$n.units)
      )
    }
    if (isTRUE(opts$export_sample)) {
      samp_df <- sel_state$sample
      out_df <- data.frame(
        Row      = as.integer(samp_df$row),
        Selected = as.integer(samp_df$times),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      out_types <- c(Row = "ordinal", Selected = "ordinal")
      if (nzchar(ind_name)) {
        names(out_df)[2L] <- ind_name
        names(out_types)[2L] <- ind_name
      }
      export_cols <- unique(c(
        id_col,
        if (!.audit_null_or_empty(values_col)) values_col,
        if (!.audit_null_or_empty(rank_col)) rank_col,
        add_cols
      ))
      for (cn in export_cols) {
        lbl <- jaspNg::jasp_cell_str(.audit_disp(data, cn), default = cn)
        if (lbl %in% names(out_df)) lbl <- paste0(lbl, "_col")
        vec <- samp_df[[cn]]
        out_df[[lbl]] <- vec
        out_types[[lbl]] <- if (is.numeric(vec)) "scale" else "nominal"
      }
      out_df$auditResult <- rep(NA_real_, nrow(out_df))
      out_types[["auditResult"]] <- "scale"

      ds_title <- jaspNg::jasp_cell_str(opts$export_sample_title, default = "Audit Sample")

      report$output_dataset(
        key          = "exported_audit_sample",
        title        = ds_title,
        data         = out_df,
        description  = sprintf("Selected audit sample (%d items, %d units) via %s %s sampling.", sel_state$n.items, sel_state$n.units, sel_state$method, eff_units),
        column_types = out_types,
        commit       = "auto"
      )
    }
  }

  sel_state
}

# Shared Evaluation + Conclusion emitter (used by Classical/Bayesian Evaluation and Workflows)
.run_evaluation_stage <- function(report, data, opts, bayesian, workflow = FALSE,
                                  N_items_override = NULL, N_units_override = NULL,
                                  times_col_override = NULL, annotation_mode = NULL) {
  data_type <- as.character(opts$data_type %||% "stats")[1L]
  risks <- .audit_arm_calc(
    conf_level = opts$conf_level,
    ir = opts$ir, ir_custom = opts$ir_custom,
    cr = opts$cr, cr_custom = opts$cr_custom,
    car = opts$car, car_custom = opts$car_custom
  )

  N_items_in <- if (!is.null(N_items_override)) as.numeric(N_items_override) else as.numeric(opts$n_items %||% 0)
  N_units_in <- if (!is.null(N_units_override)) as.numeric(N_units_override) else as.numeric(opts$n_units %||% 0)

  times_col <- if (!is.null(times_col_override)) times_col_override else opts$times
  id_col    <- opts$id
  val_col   <- opts$values
  aud_col   <- opts$values_audit
  str_col   <- opts$stratum

  # If data_type is pdata and data is available, pre-compute total N_units for absolute materiality
  pop_units_est <- N_units_in
  if (identical(data_type, "pdata") && !is.null(data) && !.audit_null_or_empty(id_col)) {
    if (!.audit_null_or_empty(val_col) && (val_col %in% data$columns)) {
      vtmp <- jaspNg::jasp_coerce_numeric(data$select(val_col)$to_data_frame()[[val_col]], label = val_col, allow_na = TRUE, allow_inf = TRUE)
      pop_units_est <- sum(vtmp[is.finite(vtmp)])
    } else if (id_col %in% data$columns) {
      pop_units_est <- as.numeric(data$num_rows)
    }
  }

  mat_val <- if (identical(opts$materiality_type, "materiality_rel")) {
    as.numeric(opts$materiality_rel_val)
  } else if (pop_units_est > 0) {
    as.numeric(opts$materiality_abs_val) / pop_units_est
  } else {
    0.0
  }

  # Validation checks
  err_msg <- NULL
  if (!isTRUE(bayesian) && identical(opts$method, "hypergeometric") && N_units_in <= 0 && !identical(data_type, "pdata")) {
    err_msg <- "The hypergeometric upper bound requires that you specify the number of units in the population."
  } else if (opts$method %in% c("direct", "difference", "quotient", "regression") &&
             (N_items_in <= 0 || N_units_in <= 0) && !identical(data_type, "pdata")) {
    err_msg <- "The direct, difference, ratio, and regression bounds require that you specify the number of items and the number of units in the population."
  } else if (risks$dr >= 1.0 && identical(opts$prior_method, "arm") && !isTRUE(bayesian)) {
    err_msg <- "The sampling risk is equal to or higher than 100%. Please re-specify your values for Inherent, Control, or Analytical risk, or the confidence."
  } else if (!identical(data_type, "pdata") && isTRUE(opts$materiality_test) &&
             identical(opts$materiality_type, "materiality_abs") && N_units_in > 0 &&
             opts$materiality_abs_val >= N_units_in) {
    err_msg <- sprintf("Analysis not possible: The materiality (%s) is higher than, or equal to the total value of the population (%s).", opts$materiality_abs_val, N_units_in)
  } else if (isTRUE(bayesian) && !isTRUE(workflow) && identical(opts$method, "binomial") && isTRUE(opts$hurdle) &&
             ((identical(opts$prior_method, "arm") && identical(opts$ir, "high") && identical(opts$cr, "high") && identical(opts$car, "high")) ||
              (identical(opts$prior_method, "param") && (opts$alpha == 0 || opts$beta == 0)))) {
    err_msg <- "Analysis not possible: The hurdle model cannot be applied with an improper prior distribution."
  }

  ready <- (isTRUE(opts$materiality_test) || isTRUE(opts$min_precision_test)) &&
    (!isTRUE(opts$materiality_test) || mat_val > 0) &&
    if (identical(data_type, "stats")) {
      as.integer(opts$n %||% 0L) > 0L
    } else {
      !is.null(data) && !.audit_null_or_empty(id_col) && !.audit_null_or_empty(aud_col) &&
        (id_col %in% data$columns) && (aud_col %in% data$columns)
    }

  eval_bundle <- NULL
  if (is.null(err_msg) && ready) {
    view_arg <- if (identical(data_type, "stats")) {
      NULL
    } else {
      cols_e <- unique(c(
        id_col,
        if (!.audit_null_or_empty(val_col) && (val_col %in% data$columns)) val_col,
        aud_col,
        if (!.audit_null_or_empty(times_col) && (times_col %in% data$columns)) times_col,
        if (!.audit_null_or_empty(str_col) && (str_col %in% data$columns)) str_col
      ))
      data$select(cols_e)
    }
    exp_eval <- if (identical(opts$expected_type, "expected_rel")) as.numeric(opts$expected_rel_val %||% 0) else as.numeric(opts$expected_abs_val %||% 0)
    ev_try <- tryCatch(
      .step_audit_evaluation(
        view                  = view_arg,
        data_type             = data_type,
        bayesian              = isTRUE(bayesian),
        method                = opts$method,
        lta                   = isTRUE(opts$lta),
        hurdle                = isTRUE(opts$hurdle),
        pooling               = isTRUE(opts$pooling),
        separate_misstatement = isTRUE(opts$separate_misstatement),
        area                  = opts$area,
        materiality_test      = isTRUE(opts$materiality_test),
        materiality_val       = mat_val,
        min_precision_test    = isTRUE(opts$min_precision_test),
        min_precision_rel_val = opts$min_precision_rel_val,
        conf_level            = opts$conf_level,
        ir_val                = risks$ir,
        cr_val                = risks$cr,
        car_val               = risks$car,
        prior_method          = opts$prior_method %||% "default",
        expected_val          = exp_eval,
        n_prior               = opts$n_prior %||% 1L,
        x_prior               = opts$x_prior %||% 0.0,
        alpha_p               = opts$alpha %||% 1.0,
        beta_p                = opts$beta %||% 1.0,
        n_stat                = as.integer(opts$n %||% 0L),
        x_stat                = as.numeric(opts$x %||% 0.0),
        N_items_in            = N_items_in,
        N_units_in            = N_units_in,
        id_col                = id_col,
        values_col            = val_col,
        values_audit_col      = aud_col,
        times_col             = times_col,
        stratum_col           = str_col,
        critical_negative     = isTRUE(opts$critical_negative),
        critical_action       = opts$critical_action %||% "inspect",
        annotation_mode       = annotation_mode,
        iter                  = as.integer(opts$iter %||% 2000L),
        warmup                = as.integer(opts$warmup %||% 1000L),
        chains                = as.integer(opts$chains %||% 4L),
        mcmc_seed             = as.integer(opts$mcmc_seed %||% 1L)
      ),
      error = function(e) e
    )
    if (inherits(ev_try, "error")) {
      err_msg <- .audit_clean_error(ev_try, data = data)
    } else {
      eval_bundle <- ev_try
    }
  }

  .audit_section(report, "evaluation", "Evaluation", function(sec) {
    if (!is.null(err_msg)) {
      sec$callout("evaluation_error", err_msg, level = "error", title = "Evaluation Error")
      return(invisible(NULL))
    }

    col_t <- .audit_col_type_for_display(opts$display)
    alpha_eff <- if (!isTRUE(bayesian)) risks$dr else 1.0 - opts$conf_level

    cols <- list(jaspNg::jasp_col("label", "", "string"))
    if (isTRUE(opts$materiality_test)) {
      if (isTRUE(workflow) && isTRUE(opts$overall_materiality)) {
        cols <- c(cols, list(jaspNg::jasp_col("overall", "Overall materiality", col_t)))
      }
      cols <- c(cols, list(jaspNg::jasp_col("materiality", "Performance materiality", col_t)))
    }
    if (isTRUE(opts$min_precision_test)) {
      cols <- c(cols, list(jaspNg::jasp_col("min_precision", "Min. precision", col_t)))
    }
    cols <- c(cols, list(
      jaspNg::jasp_col("n",   "Sample size",              "int"),
      jaspNg::jasp_col("x",   "Misstatements",            "int"),
      jaspNg::jasp_col("t",   "Taint",                    "number"),
      jaspNg::jasp_col("mle", "Most likely misstatement", col_t)
    ))
    if (identical(opts$area, "less")) {
      cols <- c(cols, list(jaspNg::jasp_col("ub", sprintf("%g%% Upper bound", round((1 - alpha_eff) * 100, 2)), col_t)))
    } else if (identical(opts$area, "greater")) {
      cols <- c(cols, list(jaspNg::jasp_col("lb", sprintf("%g%% Lower bound", round((1 - alpha_eff) * 100, 2)), col_t)))
    } else {
      up_pct <- round((1 - alpha_eff / 2) * 100, 2)
      cols <- c(cols, list(
        jaspNg::jasp_col("lb", sprintf("%g%% Lower bound", round(100 - up_pct, 2)), col_t),
        jaspNg::jasp_col("ub", sprintf("%g%% Upper bound", up_pct),                 col_t)
      ))
    }
    cols <- c(cols, list(jaspNg::jasp_col("precision", "Precision", col_t)))
    if (!isTRUE(bayesian) && isTRUE(opts$materiality_test) && opts$method %in% c("poisson", "binomial", "hypergeometric")) {
      cols <- c(cols, list(jaspNg::jasp_col("p", "p", "pvalue")))
    } else if (isTRUE(bayesian) && isTRUE(opts$materiality_test)) {
      bft <- switch(opts$area, "less" = "BF\u208b\u208a", "greater" = "BF\u208a\u208b", "BF\u2081\u2080")
      cols <- c(cols, list(jaspNg::jasp_col("bf", bft, "number")))
    }

    method_fn <- if (!isTRUE(bayesian)) {
      switch(opts$method,
        "poisson"           = "The results are computed using the Poisson distribution.",
        "binomial"          = "The results are computed using the binomial distribution.",
        "hypergeometric"    = "The results are computed using the hypergeometric distribution.",
        "stringer.binomial" = if (isTRUE(opts$lta)) "The results are computed using the Stringer method with LTA adjustment." else "The results are computed using the Stringer method.",
        "regression"        = "The results are computed using the regression estimator.",
        "direct"            = "The results are computed using the direct estimator.",
        "difference"        = "The results are computed using the difference estimator.",
        "quotient"          = "The results are computed using the ratio estimator.",
        "mpu"               = "The results are computed using the mean-per-unit estimator.",
        ""
      )
    } else if (isTRUE(opts$hurdle) && identical(opts$method, "binomial") && !isTRUE(workflow)) {
      "The results are computed using the hurdle beta model."
    } else if (isTRUE(opts$separate_misstatement) && !.audit_null_or_empty(val_col)) {
      "The results are computed using the beta distribution and require the assumption that population taints are homogeneous."
    } else {
      switch(opts$method,
        "binomial"       = "The results are computed using the beta distribution.",
        "poisson"        = "The results are computed using the gamma distribution.",
        "hypergeometric" = "The results are computed using the beta-binomial distribution.",
        ""
      )
    }

    if (is.null(eval_bundle)) {
      sec$table(
        "evaluation_summary",
        "Evaluation Summary",
        columns   = cols,
        rows      = list(),
        footnotes = c(method_fn, "Insufficient information: specify required sample variables or summary statistics and objectives.")
      )
      return(invisible(NULL))
    }

    ev <- eval_bundle$eval
    N_u <- if (!is.null(ev$N.units) && is.finite(ev$N.units) && ev$N.units > 0) ev$N.units else eval_bundle$N_units
    is_monetary_method <- ev$method %in% c("direct", "difference", "quotient", "regression")
    is_amount <- identical(opts$display, "amount") && is.finite(N_u) && N_u > 0

    conv_val <- function(v) {
      if (is.null(v) || is.na(v)) return(NULL)
      if (is_monetary_method) {
        if (is_amount) v else if (N_u > 0) v / N_u else v
      } else {
        if (is_amount) v * N_u else v
      }
    }

    # Proportion scale (for objectives plot / conclusion)
    mle_prop  <- if (is_monetary_method && N_u > 0) ev$mle / N_u else ev$mle
    ub_prop   <- if (is_monetary_method && N_u > 0) ev$ub / N_u else ev$ub
    prec_prop <- if (is_monetary_method && N_u > 0) ev$precision / N_u else ev$precision

    if (isTRUE(opts$explanatory_text)) {
      sec$text(
        "evaluation_text",
        sprintf(
          "Based on a sample of %d units containing %g misstatements (total taint = %.3f), the most likely population misstatement is %.4f and the %g%% upper bound is %.4f.",
          as.integer(ev$n), as.numeric(ev$x), as.numeric(ev$t),
          as.numeric(mle_prop), round((1 - alpha_eff) * 100, 2), as.numeric(ub_prop %||% NA_real_)
        )
      )
    }

    row <- list(
      label     = "Value",
      n         = jaspNg::jasp_cell_int(ev$n),
      x         = jaspNg::jasp_cell_int(ev$x),
      t         = jaspNg::jasp_cell_num(if (identical(opts$display, "percent") && ev$n > 0) ev$t / ev$n else ev$t),
      mle       = jaspNg::jasp_cell_num(conv_val(ev$mle)),
      precision = jaspNg::jasp_cell_num(conv_val(ev$precision))
    )
    if (isTRUE(opts$materiality_test)) {
      row$materiality <- jaspNg::jasp_cell_num(if (is_amount) mat_val * N_u else mat_val)
      if (isTRUE(workflow) && isTRUE(opts$overall_materiality)) {
        ov_v <- if (identical(opts$overall_materiality_type, "overallMaterialityAbsolute")) {
          if (is_amount) opts$overall_materiality_amount else if (N_u > 0) opts$overall_materiality_amount / N_u else NA_real_
        } else {
          if (is_amount) opts$overall_materiality_percentage * N_u else opts$overall_materiality_percentage
        }
        row$overall <- jaspNg::jasp_cell_num(ov_v)
      }
    }
    if (isTRUE(opts$min_precision_test)) {
      row$min_precision <- jaspNg::jasp_cell_num(if (is_amount) opts$min_precision_rel_val * N_u else opts$min_precision_rel_val)
    }
    if (identical(opts$area, "less") || identical(opts$area, "two.sided")) {
      row$ub <- jaspNg::jasp_cell_num(conv_val(ev$ub))
    }
    if (identical(opts$area, "greater") || identical(opts$area, "two.sided")) {
      row$lb <- jaspNg::jasp_cell_num(conv_val(ev$lb))
    }
    if (!isTRUE(bayesian) && isTRUE(opts$materiality_test) && opts$method %in% c("poisson", "binomial", "hypergeometric")) {
      row$p <- jaspNg::jasp_cell_num(ev$p.value)
    } else if (isTRUE(bayesian) && isTRUE(opts$materiality_test)) {
      row$bf <- jaspNg::jasp_cell_num(ev$posterior$hypotheses$bf.h1)
    }

    sec$table(
      "evaluation_summary",
      "Evaluation Summary",
      columns   = cols,
      rows      = list(row),
      footnotes = if (nzchar(method_fn)) c(method_fn) else NULL
    )

    # Stratum Evaluation Summary Table
    if (!isTRUE(workflow) && !is.null(ev$strata) && is.data.frame(ev$strata) && nrow(ev$strata) > 0L) {
      st_df <- ev$strata
      st_cols <- list(
        jaspNg::jasp_col("stratum", "Stratum",                  "string"),
        jaspNg::jasp_col("n",       "Sample size",              "int"),
        jaspNg::jasp_col("k",       "Misstatements",            "int"),
        jaspNg::jasp_col("t",       "Taint",                    "number"),
        jaspNg::jasp_col("mle",     "Most likely misstatement", "number")
      )
      if (identical(opts$area, "less")) {
        st_cols <- c(st_cols, list(jaspNg::jasp_col("ub", sprintf("%g%% Upper bound", round((1 - alpha_eff) * 100, 2)), "number")))
      } else if (identical(opts$area, "greater")) {
        st_cols <- c(st_cols, list(jaspNg::jasp_col("lb", sprintf("%g%% Lower bound", round((1 - alpha_eff) * 100, 2)), "number")))
      } else {
        ov <- sprintf("%g%% Interval", round((1 - alpha_eff) * 100, 2))
        st_cols <- c(st_cols, list(
          jaspNg::jasp_col("lb", "Lower", "number", overtitle = ov),
          jaspNg::jasp_col("ub", "Upper", "number", overtitle = ov)
        ))
      }
      st_cols <- c(st_cols, list(jaspNg::jasp_col("precision", "Precision", "number")))
      st_out <- data.frame(
        stratum = rownames(st_df),
        n       = jaspNg::jasp_cell_int(st_df$n),
        k       = jaspNg::jasp_cell_int(st_df$x),
        t       = jaspNg::jasp_cell_num(st_df$t),
        mle     = jaspNg::jasp_cell_num(st_df$mle),
        stringsAsFactors = FALSE
      )
      if (identical(opts$area, "two.sided") || identical(opts$area, "greater")) st_out$lb <- jaspNg::jasp_cell_num(st_df$lb)
      if (identical(opts$area, "two.sided") || identical(opts$area, "less"))    st_out$ub <- jaspNg::jasp_cell_num(st_df$ub)
      st_out$precision <- jaspNg::jasp_cell_num(st_df$precision)
      pool_fn <- if (isTRUE(bayesian) && isTRUE(opts$pooling)) {
        "Information is shared between the strata in the population."
      } else {
        "The strata in the population are assumed to be independent."
      }
      sec$table("stratum_summary", "Stratum Evaluation Summary", columns = st_cols, rows = st_out, footnotes = c(pool_fn))
    }

    # Misstated Items Table
    if (isTRUE(opts$table_taints) && !is.null(eval_bundle$sample_df)) {
      sdf <- eval_bundle$sample_df
      is_bin <- isTRUE(eval_bundle$is_binary)
      errs <- if (is_bin) {
        sdf[sdf$values_audit == 1, , drop = FALSE]
      } else {
        sdf[sdf$values != sdf$values_audit, , drop = FALSE]
      }
      t_cols <- list(jaspNg::jasp_col("id", "ID", "string"))
      if ("values" %in% names(sdf)) t_cols <- c(t_cols, list(jaspNg::jasp_col("values", "Book value", "number")))
      if (!is_bin) {
        t_cols <- c(t_cols, list(
          jaspNg::jasp_col("values_audit", "Audit value", "number"),
          jaspNg::jasp_col("diff",         "Difference",  "number")
        ))
      }
      t_cols <- c(t_cols, list(
        jaspNg::jasp_col("taint", "Taint",   "number"),
        jaspNg::jasp_col("times", "Counted", "string")
      ))
      if (nrow(errs) == 0L) {
        sec$table("taints_table", "Misstated Items", columns = t_cols, rows = list(),
                  footnotes = c("No misstatements were identified in the sample."))
      } else {
        t_df <- data.frame(id = c(as.character(errs$id), "Total"), stringsAsFactors = FALSE)
        if ("values" %in% names(errs)) t_df$values <- jaspNg::jasp_cell_num(c(errs$values, NA_real_))
        if (!is_bin) {
          diffs  <- errs$values - errs$values_audit
          taints <- ifelse(errs$values != 0, diffs / errs$values, NA_real_)
          t_df$values_audit <- jaspNg::jasp_cell_num(c(errs$values_audit, NA_real_))
          t_df$diff         <- jaspNg::jasp_cell_num(c(diffs, sum(diffs)))
          t_df$taint        <- jaspNg::jasp_cell_num(c(taints, sum((diffs / errs$values) * errs$times)))
        } else {
          t_df$taint <- jaspNg::jasp_cell_num(c(errs$values_audit, sum(errs$values_audit * errs$times)))
        }
        t_df$times <- c(paste0("x", errs$times), "")
        sec$table("taints_table", "Misstated Items", columns = t_cols, rows = t_df)
      }
    }

    # Assumption Checks Table (Bayesian separateMisstatement)
    if (isTRUE(bayesian) && isTRUE(opts$table_assumptions) && isTRUE(opts$separate_misstatement) &&
        !is.null(eval_bundle$sample_df) && ("values" %in% names(eval_bundle$sample_df))) {
      ac <- .step_audit_assumptions(
        eval_bundle$sample_df$values,
        eval_bundle$sample_df$values_audit,
        opts$table_assumptions_confidence %||% 0.95
      )
      ac_cols <- list(
        jaspNg::jasp_col("type",        "",               "string"),
        jaspNg::jasp_col("n",           "n",              "int"),
        jaspNg::jasp_col("correlation", "Pearson's r",    "number"),
        jaspNg::jasp_col("upperCI",     sprintf("%g%% Upper bound", round((opts$table_assumptions_confidence %||% 0.95) * 100, 2)), "number"),
        jaspNg::jasp_col("pvalue",      "p",              "pvalue"),
        jaspNg::jasp_col("bayesfactor", jaspBayesNg::jb_bf_header("BF10", hypothesis = "less"), "number")
      )
      ac_row <- if (isTRUE(ac$ok)) {
        list(type = "Book values - Taints", n = ac$n, correlation = ac$r,
             upperCI = ac$upper_ci, pvalue = ac$p_value, bayesfactor = ac$bf_minus0)
      } else {
        list(type = "Book values - Taints", n = ac$n, correlation = NULL, upperCI = NULL, pvalue = NULL, bayesfactor = NULL)
      }
      ac_fn <- c("The null hypothesis H\u2080: \u03c1 \u2265 0 is tested against H\u208b: \u03c1 < 0.")
      if (!isTRUE(ac$ok)) ac_fn <- c(ac_fn, "At least 3 non-zero taints are required to compute the correlation.")
      sec$table("assumptions_table", "Assumption Checks", columns = ac_cols, rows = list(ac_row), footnotes = ac_fn)
    }

    # Prior and Posterior Summary Table (Bayesian)
    if (isTRUE(bayesian) && isTRUE(opts$table_prior_posterior)) {
      .emit_prior_posterior_table(sec, "evaluation", opts, ev, opts$method)
    }

    # Bayesian Prior & Posterior Plot
    if (isTRUE(bayesian) && isTRUE(opts$plot_posterior) && !is.null(ev$prior) && !is.null(ev$posterior)) {
      p_pp <- .plot_audit_prior_posterior(
        prior_obj      = ev$prior,
        posterior_obj  = ev$posterior,
        materiality    = ev$materiality,
        conf_level     = opts$conf_level,
        alternative    = opts$area,
        show_posterior = TRUE,
        show_info      = isTRUE(opts$plot_posterior_info),
        N_units        = N_u
      )
      if (!is.null(p_pp)) {
        sec$plot("plot_posterior", "Prior and Posterior Distribution", p_pp, width = 480L, height = 320L)
      }
    }

    # Bayesian Posterior Predictive Plot
    if (isTRUE(bayesian) && isTRUE(opts$plot_posterior_predictive) && !identical(opts$method, "hypergeometric")) {
      rem_size <- as.integer(round(N_u - ev$n))
      if (rem_size > 0L && !is.null(ev$posterior)) {
        p_pred <- .plot_predictive_dist(ev$posterior, size = rem_size, title_prefix = "Posterior")
        if (!is.null(p_pred)) {
          sec$plot("plot_posterior_predictive", "Posterior Predictive Distribution", p_pred, width = 480L, height = 300L)
        }
      } else {
        sec$callout("plot_posterior_predictive_err", "The number of units in the population must exceed the sample size for posterior predictive distribution.", level = "warning")
      }
    }

    # Evaluation of Sampling Objectives Plot
    if (isTRUE(opts$plot_objectives) && (isTRUE(opts$materiality_test) || isTRUE(opts$min_precision_test))) {
      ov_prop <- NULL
      if (isTRUE(workflow) && isTRUE(opts$overall_materiality) && isTRUE(opts$materiality_test)) {
        ov_prop <- if (identical(opts$overall_materiality_type, "overallMaterialityRelative")) {
          opts$overall_materiality_percentage
        } else if (N_u > 0) {
          opts$overall_materiality_amount / N_u
        } else {
          NULL
        }
      }
      if (is.finite(ub_prop) && is.finite(mle_prop) && is.finite(prec_prop)) {
        p_obj <- .plot_evaluation_objectives(
          mle                 = mle_prop,
          ub                  = ub_prop,
          precision           = prec_prop,
          materiality         = if (isTRUE(opts$materiality_test)) mat_val else NULL,
          min_precision       = if (isTRUE(opts$min_precision_test)) opts$min_precision_rel_val else NULL,
          overall_materiality = ov_prop,
          display             = opts$display,
          N_units             = N_u
        )
        if (!is.null(p_obj)) {
          sec$plot("plot_objectives", "Evaluation of Sampling Objectives", p_obj, width = 480L, height = 260L)
        }
      }
    }

    # Estimates Plot (Population + optional Strata)
    if (isTRUE(opts$plot_estimates)) {
      e_labels <- "Population"
      e_mles   <- as.numeric(mle_prop)
      e_los    <- as.numeric(if (is_monetary_method && N_u > 0) (ev$lb %||% 0) / N_u else (ev$lb %||% 0))
      e_his    <- as.numeric(if (is.finite(ub_prop)) ub_prop else 1.0)
      if (!is.null(ev$strata) && is.data.frame(ev$strata) && nrow(ev$strata) > 0L) {
        e_labels <- c(e_labels, rownames(ev$strata))
        e_mles   <- c(e_mles, as.numeric(ev$strata$mle))
        e_los    <- c(e_los,  as.numeric(ifelse(is.na(ev$strata$lb), 0, ev$strata$lb)))
        e_his    <- c(e_his,  as.numeric(ifelse(is.na(ev$strata$ub), 1, ev$strata$ub)))
      }
      p_est <- .plot_estimates(e_labels, e_mles, e_los, e_his, materiality = if (isTRUE(opts$materiality_test)) mat_val else NULL)
      if (!is.null(p_est)) {
        sec$plot("plot_estimates", "Estimates", p_est,
                 width = max(360L, min(640L, as.integer(120L * length(e_labels)))),
                 height = 320L)
      }
    }

    # Scatter Plot of Book vs Audit Values
    if (isTRUE(opts$plot_scatter) && !is.null(eval_bundle$sample_df) &&
        ("values" %in% names(eval_bundle$sample_df)) && !isTRUE(eval_bundle$is_binary)) {
      sdf <- eval_bundle$sample_df
      p_sc <- .plot_book_audit_scatter(
        book_values      = sdf$values,
        audit_values     = sdf$values_audit,
        row_ids          = sdf[["_row_id"]],
        item_ids         = sdf$id,
        show_correlation = isTRUE(opts$plot_scatter_correlation),
        show_ids         = isTRUE(opts$plot_scatter_id),
        book_label       = if (!.audit_null_or_empty(val_col)) .audit_disp(data, val_col) else "Book value",
        audit_label      = if (!.audit_null_or_empty(aud_col)) .audit_disp(data, aud_col) else "Audit value"
      )
      if (!is.null(p_sc)) {
        sec$plot("plot_scatter", "Scatter Plot of Book and Audit Values", p_sc, width = 460L, height = 340L)
      }
    }

    # Sequential Bayes Factor Plot (Bayesian evaluation, non-workflow, non-stats)
    if (isTRUE(bayesian) && !isTRUE(workflow) && isTRUE(opts$plot_sequential_analysis) &&
        !identical(data_type, "stats") && isTRUE(opts$materiality_test) &&
        .audit_null_or_empty(str_col) && !isTRUE(opts$separate_misstatement) && !isTRUE(opts$hurdle) &&
        !is.null(eval_bundle$sample_df)) {
      bf_final <- ev$posterior$hypotheses$bf.h1 %||% NA_real_
      if (is.infinite(bf_final)) {
        sec$callout("plot_seq_err", "Plot not possible: The Bayes factor is infinite.", level = "warning")
      } else {
        sdf <- eval_bundle$sample_df
        taints_unit <- if (isTRUE(eval_bundle$is_binary)) {
          as.numeric(sdf$values_audit == 1)
        } else {
          (sdf$values - sdf$values_audit) / sdf$values
        }
        taints_rep <- rep(taints_unit, times = pmax(1L, as.integer(round(sdf$times))))
        seq_res <- .step_audit_eval_sequential(
          taints_rep  = taints_rep,
          materiality = mat_val,
          method      = opts$method,
          alternative = opts$area,
          prior_obj   = ev$prior,
          N_units     = N_u
        )
        if (length(seq_res$n) >= 2L) {
          hyp_lbl <- switch(opts$area, "less" = "less", "greater" = "greater", "two-sided")
          p_seq <- .plot_sequential_bf(seq_res$n, seq_res$bf, bf_type = "BF10", hypothesis = hyp_lbl)
          if (!is.null(p_seq)) {
            sec$plot("plot_sequential_analysis", "Sequential Analysis", p_seq, width = 480L, height = 320L)
          }
        }
      }
    }
  })

  # Conclusion Stage (when evaluation succeeded)
  if (!is.null(eval_bundle) && is.null(err_msg)) {
    ev <- eval_bundle$eval
    N_u <- if (!is.null(ev$N.units) && is.finite(ev$N.units) && ev$N.units > 0) ev$N.units else eval_bundle$N_units
    is_monetary_method <- ev$method %in% c("direct", "difference", "quotient", "regression")
    ub_prop   <- if (is_monetary_method && N_u > 0) ev$ub / N_u else ev$ub
    prec_prop <- if (is_monetary_method && N_u > 0) ev$precision / N_u else ev$precision

    if (isTRUE(opts$explanatory_text) || isTRUE(opts$table_corrections)) {
      .audit_section(report, "conclusion", "Conclusion", function(sec) {
        if (isTRUE(opts$explanatory_text) && is.finite(ub_prop) && is.finite(prec_prop)) {
          tol_mat <- mat_val
          mat_name <- "performance materiality"
          if (isTRUE(workflow) && isTRUE(opts$overall_materiality) && isTRUE(opts$materiality_test)) {
            mat_name <- "overall materiality"
            tol_mat <- if (identical(opts$overall_materiality_type, "overallMaterialityRelative")) {
              opts$overall_materiality_percentage
            } else if (N_u > 0) {
              opts$overall_materiality_amount / N_u
            } else {
              mat_val
            }
          }
          app_mat  <- !isTRUE(opts$materiality_test) || (ub_prop < tol_mat)
          app_prec <- !isTRUE(opts$min_precision_test) || (prec_prop <= opts$min_precision_rel_val)
          obj_txt  <- if (app_mat && app_prec) {
            "**Objectives:** You have achieved your initial sampling objectives."
          } else {
            "**Objectives:** You have not achieved your initial sampling objectives."
          }
          cmp_txt <- if (isTRUE(opts$materiality_test)) {
            sprintf("The upper bound (%.3f%%) is %s the %s (%.3f%%). ", ub_prop * 100, if (app_mat) "below" else "above", mat_name, tol_mat * 100)
          } else {
            ""
          }
          sec$text("conclusion_text", paste0(cmp_txt, obj_txt))
        }

        if (isTRUE(opts$table_corrections) && is.finite(ub_prop)) {
          col_t <- .audit_col_type_for_display(opts$display)
          is_amount <- identical(opts$display, "amount") && is.finite(N_u) && N_u > 0
          if (!isTRUE(opts$materiality_test) && isTRUE(opts$min_precision_test)) {
            c_name <- sprintf("No misstatements with %g%% precision", round(opts$min_precision_rel_val * 100, 2))
            c_val  <- ub_prop - opts$min_precision_rel_val
            c_fn   <- "The correction to achieve no misstatements is the upper bound minus the minimum precision."
          } else if (isTRUE(opts$materiality_test) && !isTRUE(opts$min_precision_test)) {
            c_name <- sprintf("No misstatements with %g%% confidence", round(opts$conf_level * 100, 2))
            c_val  <- ub_prop
            c_fn   <- "The correction to achieve no misstatements is the upper bound."
          } else {
            c_name <- sprintf("No misstatements with %g%% confidence and %g%% precision", round(opts$conf_level * 100, 2), round(opts$min_precision_rel_val * 100, 2))
            c_val  <- ub_prop
            c_fn   <- "The correction to achieve no misstatements is the upper bound."
          }
          c_out <- if (is_amount) c_val * ceiling(N_u) else c_val
          sec$table(
            "corrections_table",
            "Corrections to Population",
            columns = list(
              jaspNg::jasp_col("name",       "",           "string"),
              jaspNg::jasp_col("correction", "Correction", col_t)
            ),
            rows = list(list(name = c_name, correction = jaspNg::jasp_cell_num(c_out))),
            footnotes = c(c_fn)
          )
        }
      })
    }
  }

  eval_bundle
}
