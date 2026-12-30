# Benford's Law & Uniform Digit Distribution Analysis (`auditClassicalBenfordsLaw`).
# Powered by `jfa::digit_test` with automatic BLAKE3 CAS caching and theme-free
# Vega-Lite v6 visualizations.

AuditClassicalBenfordsLawOptions <- jaspNg::jasp_options(
  values              = jaspNg::opt_var(default = NULL),
  confidence          = jaspNg::opt_ci(default = 0.95),
  distribution        = jaspNg::opt_enum(c("benford", "uniform"), default = "benford"),
  digits              = jaspNg::opt_enum(c("first", "firsttwo", "last"), default = "first"),
  bayes_factor_type   = jaspNg::opt_enum(c("BF10", "BF01", "logBF10"), default = "BF10", alias = "bayesFactorType"),
  explanatory_text    = jaspNg::opt_bool(default = TRUE,  alias = "explanatoryText"),
  summary_table       = jaspNg::opt_bool(default = TRUE,  alias = "summaryTable"),
  confidence_interval = jaspNg::opt_bool(default = FALSE, alias = "confidenceInterval"),
  expected_counts     = jaspNg::opt_bool(default = FALSE, alias = "expectedCounts"),
  match_table         = jaspNg::opt_bool(default = FALSE, alias = "matchTable"),
  match               = jaspNg::opt_int(default = 1L, min = 1L, max = 99L),
  benfords_law_plot   = jaspNg::opt_bool(default = FALSE, alias = "benfordsLawPlot"),
  robustness_plot     = jaspNg::opt_bool(default = FALSE, alias = "robustnessPlot"),
  sequential_plot     = jaspNg::opt_bool(default = FALSE, alias = "sequentialPlot"),
  concentration       = jaspNg::opt_number(default = 1.0, min = 1.0)
)

# ── Cached Compute Steps ─────────────────────────────────────────────────────

.step_benford_fit <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  view, col, digits, distribution, confidence, concentration
) {
  df <- view$to_data_frame()
  x <- jaspNg::jasp_to_numeric(df[[col]])
  x <- x[is.finite(x)]
  if (length(x) < 2L) stop("At least 2 valid finite observations are required.", call. = FALSE)

  .audit_with_null_pdf({
    test <- suppressWarnings(jfa::digit_test(
      x          = x,
      check      = digits,
      reference  = distribution,
      conf.level = confidence,
      prior      = FALSE
    ))
    btest <- suppressWarnings(jfa::digit_test(
      x          = x,
      check      = digits,
      reference  = distribution,
      conf.level = confidence,
      prior      = as.numeric(concentration)
    ))
    est <- test$estimates
    est$bf10 <- as.numeric(btest$estimates$bf10)
    list(
      digits         = as.integer(test$digits),
      observed       = as.integer(test$observed),
      expected       = as.numeric(test$expected),
      relFrequencies = as.numeric(test$observed) / as.numeric(test$n),
      inRef          = as.numeric(test$expected) / as.numeric(test$n),
      N              = as.integer(test$n),
      chiSquare      = as.numeric(test$statistic),
      df             = as.integer(test$parameter),
      pvalue         = as.numeric(test$p.value),
      bf10           = as.numeric(btest$bf),
      logBF10        = as.numeric(log(btest$bf)),
      mad            = as.numeric(test$mad),
      estimates      = est,
      deviation      = as.logical(test$deviation),
      match          = test$match,
      clean_x        = x
    )
  })
}

.step_benford_robustness <- jaspNg::jasp_step(cache = "auto") %jasp% function(observed, p_exp) {
  grid <- seq(1.0, 101.0, by = 0.5)
  bfs <- vapply(grid, function(a) {
    .audit_multinomial_bf(observed, p_exp, a)
  }, numeric(1L))
  list(concentrations = grid, bf10 = bfs)
}

.step_benford_sequential <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  clean_x, digits, distribution, p_exp, user_conc
) {
  # Extract valid digit sequence using jfa's exact digit_test extraction
  n_tot <- length(clean_x)
  if (n_tot < 2L) return(list(n = integer(0), user = numeric(0), extra = list()))

  # Build step indices (exact for n <= 200, smoothly subsampled for large n)
  steps <- if (n_tot <= 200L) {
    seq.int(2L, n_tot)
  } else {
    unique(as.integer(round(seq(2, n_tot, length.out = 200L))))
  }
  priors <- list(
    `User prior`              = as.numeric(user_conc),
    `Uniform prior`           = 1.0,
    `Concentrated prior`      = 10.0,
    `Ultraconcentrated prior` = 50.0
  )

  # Map each observation to its digit index using jfa::digit_test's match table once!
  dt_all <- .audit_with_null_pdf(
    suppressWarnings(jfa::digit_test(clean_x, check = digits, reference = distribution, prior = FALSE))
  )
  digs <- as.integer(dt_all$digits)
  obs_digit <- rep(NA_integer_, n_tot)
  for (d_idx in seq_along(digs)) {
    m_df <- dt_all$match[[as.character(digs[d_idx])]]
    if (!is.null(m_df) && nrow(m_df) > 0L) {
      r_pos <- as.integer(m_df$row)
      r_pos <- r_pos[r_pos >= 1L & r_pos <= n_tot]
      obs_digit[r_pos] <- d_idx
    }
  }
  valid_digs <- obs_digit[!is.na(obs_digit)]
  n_valid <- length(valid_digs)
  if (n_valid < 2L) return(list(n = integer(0), user = numeric(0), extra = list()))
  steps <- if (n_valid <= 200L) {
    seq.int(1L, n_valid)
  } else {
    unique(as.integer(round(seq(1, n_valid, length.out = 200L))))
  }

  k_bins <- length(digs)
  res_mat <- matrix(NA_real_, nrow = length(steps), ncol = length(priors))
  colnames(res_mat) <- names(priors)

  for (si in seq_along(steps)) {
    jaspNg::jasp_check_cancelled()
    m <- steps[si]
    y_sub <- tabulate(valid_digs[seq_len(m)], nbins = k_bins)
    for (pi in seq_along(priors)) {
      res_mat[si, pi] <- .audit_multinomial_bf(y_sub, p_exp, priors[[pi]])
    }
  }

  list(
    n    = c(0L, steps),
    user = c(1.0, res_mat[, "User prior"]),
    extra = list(
      `Uniform prior`           = c(1.0, res_mat[, "Uniform prior"]),
      `Concentrated prior`      = c(1.0, res_mat[, "Concentrated prior"]),
      `Ultraconcentrated prior` = c(1.0, res_mat[, "Ultraconcentrated prior"])
    )
  )
}

# ── Entry Point ──────────────────────────────────────────────────────────────

#' Benford's Law & Uniform Digit Analysis
#' @export
auditClassicalBenfordsLaw <- jaspNg::jasp_analysis(
  "auditClassicalBenfordsLaw",
  options    = AuditClassicalBenfordsLawOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  dist_title <- if (identical(opts$distribution, "benford")) "Benford's Law" else "Uniform Distribution"
  dist_prose <- if (identical(opts$distribution, "benford")) "Benford's law" else "the uniform distribution"
  digit_lbl  <- switch(opts$digits, "first" = "Leading digit", "firsttwo" = "Leading digits", "Last digit")
  digit_rng  <- if (identical(opts$digits, "firsttwo")) "10 - 99" else "1 - 9"
  alpha_pct  <- round((1.0 - opts$confidence) * 100, 2)

  # Procedure text
  if (isTRUE(opts$explanatory_text)) {
    .audit_section(report, "procedure", "Procedure", function(sec) {
      txt <- if (identical(opts$distribution, "benford")) {
        sprintf("Benford's law states that in many naturally occurring collections of numerical observations, the leading significant digit is likely to be small. The goal of this procedure is to test whether the %s (%s) follow Benford's law with a type-I error of %g%%.", tolower(digit_lbl), digit_rng, alpha_pct)
      } else {
        sprintf("The uniform distribution assigns equal probability to all possible digits. The goal of this procedure is to test whether the %s (%s) follow the uniform distribution with a type-I error of %g%%.", tolower(digit_lbl), digit_rng, alpha_pct)
      }
      sec$text("procedure_text", txt)
    })
  }

  has_var <- !is.null(data) && !.audit_null_or_empty(opts$values) && (opts$values %in% data$columns)
  bf_title <- .audit_bf_title(opts$bayes_factor_type)
  sec_title <- if (identical(opts$distribution, "benford")) "Assessing Benford's Law" else "Assessing the Uniform Distribution"

  state <- NULL
  err_msg <- NULL
  if (has_var) {
    view <- data$select(opts$values)
    st_try <- tryCatch(
      .step_benford_fit(
        view          = view,
        col           = opts$values,
        digits        = opts$digits,
        distribution  = opts$distribution,
        confidence    = opts$confidence,
        concentration = opts$concentration
      ),
      error = function(e) e
    )
    if (inherits(st_try, "error")) {
      err_msg <- .audit_clean_error(st_try, data = data)
    } else {
      state <- st_try
    }
  }

  .audit_section(report, "benfords_law", sec_title, function(sec) {
    if (!is.null(err_msg)) {
      sec$callout("benford_error", err_msg, level = "error", title = "Benford's Law Error")
      return(invisible(NULL))
    }

    # 1. Omnibus Test Table
    omni_cols <- list(
      jaspNg::jasp_col("test",   "",           "string"),
      jaspNg::jasp_col("N",      "n",          "int"),
      jaspNg::jasp_col("mad",    "MAD",        "number"),
      jaspNg::jasp_col("value",  "X\u00b2",    "number"),
      jaspNg::jasp_col("df",     "df",         "int"),
      jaspNg::jasp_col("pvalue", "p",          "pvalue"),
      jaspNg::jasp_col("bf",     bf_title,     "number")
    )
    omni_fn <- c(sprintf("The null hypothesis specifies that the %s (%s) in the data set are distributed according to %s.", tolower(digit_lbl), digit_rng, dist_prose))

    if (is.null(state)) {
      sec$table("omnibus_test", sprintf("Omnibus Test - %s", dist_title), columns = omni_cols, rows = list(), footnotes = omni_fn)
    } else {
      k_sub <- if (identical(opts$digits, "firsttwo")) "\u2089\u2089" else "\u2089"
      omni_fn <- c(omni_fn, sprintf("The Bayes factor is computed using a Dirichlet(\u03b1\u2081,...,\u03b1%s) prior with \u03b1 = %g.", k_sub, opts$concentration))
      if (any(state$expected < 5)) {
        omni_fn <- c(omni_fn, "Warning: The p-value may be unreliable due to some expected counts being lower than 5.")
      }
      sec$table(
        "omnibus_test",
        sprintf("Omnibus Test - %s", dist_title),
        columns = omni_cols,
        rows = list(list(
          test   = .audit_disp(data, opts$values),
          N      = .audit_safe_int(state$N),
          mad    = .audit_safe_num(state$mad),
          value  = .audit_safe_num(state$chiSquare),
          df     = .audit_safe_int(state$df),
          pvalue = .audit_safe_num(state$pvalue),
          bf     = .audit_safe_num(.audit_bf_value(state$bf10, opts$bayes_factor_type))
        )),
        footnotes = omni_fn
      )
    }

    # 2. Frequency Table
    if (isTRUE(opts$summary_table)) {
      freq_cols <- list(
        jaspNg::jasp_col("digit", digit_lbl,            "int"),
        jaspNg::jasp_col("count", "Count",              "int"),
        jaspNg::jasp_col("obs",   "Relative frequency", "number")
      )
      if (isTRUE(opts$confidence_interval)) {
        ov <- sprintf("%g%% Confidence Interval", round(opts$confidence * 100, 3))
        freq_cols <- c(freq_cols, list(
          jaspNg::jasp_col("lb", "Lower", "number", overtitle = ov),
          jaspNg::jasp_col("ub", "Upper", "number", overtitle = ov)
        ))
      }
      if (isTRUE(opts$expected_counts)) {
        freq_cols <- c(freq_cols, list(jaspNg::jasp_col("exp_count", "Expected count", "number")))
      }
      freq_cols <- c(freq_cols, list(
        jaspNg::jasp_col("exp",  dist_title, "number"),
        jaspNg::jasp_col("pval", "p",        "pvalue"),
        jaspNg::jasp_col("bf",   bf_title,   "number")
      ))

      freq_fn <- c(sprintf("The null hypothesis specifies that the relative frequency of a digit is equal to its expected relative frequency under %s.", dist_prose))
      if (is.null(state)) {
        digs <- if (identical(opts$digits, "firsttwo")) 10L:99L else 1L:9L
        exps <- if (identical(opts$distribution, "benford")) log10(1.0 + 1.0 / digs) else rep(1.0 / length(digs), length(digs))
        f_rows <- lapply(seq_along(digs), function(i) {
          r <- list(digit = digs[i], count = NULL, obs = NULL, exp = exps[i], pval = NULL, bf = NULL)
          if (isTRUE(opts$confidence_interval)) { r$lb <- NULL; r$ub <- NULL }
          if (isTRUE(opts$expected_counts)) r$exp_count <- NULL
          r
        })
        sec$table("frequency_table", "Frequency Table", columns = freq_cols, rows = f_rows, footnotes = freq_fn)
      } else {
        freq_fn <- c(
          freq_fn,
          "Bayes factors are computed using a beta(1, 1) prior.",
          if (isTRUE(opts$confidence_interval)) {
            "Confidence intervals and p-values are based on independent binomial distributions."
          } else {
            "The p-values are based on independent binomial distributions."
          }
        )
        est <- state$estimates
        f_rows <- lapply(seq_along(state$digits), function(i) {
          r <- list(
            digit = .audit_safe_int(state$digits[i]),
            count = .audit_safe_int(state$observed[i]),
            obs   = .audit_safe_num(state$relFrequencies[i]),
            exp   = .audit_safe_num(state$inRef[i]),
            pval  = .audit_safe_num(est$p.value[i]),
            bf    = .audit_safe_num(.audit_bf_value(est$bf10[i], opts$bayes_factor_type))
          )
          if (isTRUE(opts$confidence_interval)) {
            r$lb <- .audit_safe_num(est$lb[i])
            r$ub <- .audit_safe_num(est$ub[i])
          }
          if (isTRUE(opts$expected_counts)) {
            r$exp_count <- .audit_safe_num(state$expected[i])
          }
          r
        })
        sec$table("frequency_table", "Frequency Table", columns = freq_cols, rows = f_rows, footnotes = freq_fn)
      }
    }

    # 3. Matched Rows Table
    if (isTRUE(opts$match_table)) {
      m_cols <- list(
        jaspNg::jasp_col("row",   "Row",   "int"),
        jaspNg::jasp_col("value", "Value", "number")
      )
      m_title <- sprintf("Rows Matched to %s %d", digit_lbl, as.integer(opts$match))
      if (is.null(state)) {
        sec$table("match_table", m_title, columns = m_cols, rows = list())
      } else if (!identical(opts$digits, "firsttwo") && opts$match > 9L) {
        sec$table("match_table", m_title, columns = m_cols, rows = list(),
                  footnotes = c("Warning: The requested digit must be between 1 - 9."))
      } else if (identical(opts$digits, "firsttwo") && opts$match < 10L) {
        sec$table("match_table", m_title, columns = m_cols, rows = list(),
                  footnotes = c("Warning: The requested digit must be between 10 - 99."))
      } else {
        mdf <- state$match[[as.character(as.integer(opts$match))]]
        m_rows <- if (!is.null(mdf) && nrow(mdf) > 0L) {
          lapply(seq_len(nrow(mdf)), function(i) {
            list(row = .audit_safe_int(mdf$row[i]), value = .audit_safe_num(mdf$value[i]))
          })
        } else {
          list()
        }
        sec$table("match_table", m_title, columns = m_cols, rows = m_rows)
      }
    }

    if (is.null(state)) return(invisible(NULL))

    # 4. Observed vs Expected Plot
    if (isTRUE(opts$benfords_law_plot)) {
      p_oe <- .plot_benford_observed_expected(
        digits          = state$digits,
        obs_props       = state$relFrequencies,
        exp_props       = state$inRef,
        lb              = state$estimates$lb,
        ub              = state$estimates$ub,
        deviation       = state$deviation,
        reference_label = dist_title,
        digit_label     = digit_lbl
      )
      if (!is.null(p_oe)) {
        sec$plot("benfords_law_plot", "Observed vs. Expected Relative Frequencies", p_oe, width = 540L, height = 320L)
      }
    }

    # 5. BF Robustness Plot
    if (isTRUE(opts$robustness_plot)) {
      rob <- .step_benford_robustness(state$observed, state$estimates$p.exp)
      p_rob <- .plot_bf_robustness_concentration(
        concentrations     = rob$concentrations,
        bf10_vals          = rob$bf10,
        user_concentration = opts$concentration,
        bf_type            = opts$bayes_factor_type
      )
      if (!is.null(p_rob)) {
        sec$plot("robustness_plot", "Bayes Factor Robustness Plot", p_rob, width = 480L, height = 320L)
      }
    }

    # 6. Sequential Analysis Plot
    if (isTRUE(opts$sequential_plot)) {
      seq_d <- .step_benford_sequential(
        clean_x      = state$clean_x,
        digits       = opts$digits,
        distribution = opts$distribution,
        p_exp        = state$estimates$p.exp,
        user_conc    = opts$concentration
      )
      if (length(seq_d$n) >= 2L) {
        p_seq <- .plot_sequential_bf(
          n_vals       = seq_d$n,
          bf_vals      = seq_d$user,
          bf_type      = opts$bayes_factor_type,
          extra_series = seq_d$extra
        )
        if (!is.null(p_seq)) {
          sec$plot("sequential_plot", "Sequential Analysis Plot", p_seq, width = 480L, height = 320L)
        }
      }
    }
  })

  # Conclusion text
  if (isTRUE(opts$explanatory_text) && !is.null(state) && is.null(err_msg)) {
    .audit_section(report, "conclusion", "Conclusion", function(sec) {
      rej <- is.finite(state$pvalue) && (state$pvalue < (1.0 - opts$confidence))
      p_txt <- sprintf("%s %s \u03b1", .audit_format_pval(state$pvalue), if (rej) "<" else "\u2265")
      bf01_txt <- format(1.0 / exp(state$logBF10), digits = 3)
      sec$text(
        "conclusion_text",
        sprintf(
          "The p-value is %s and the null hypothesis that the %s are distributed according to %s %s. The Bayes factor indicates that the data are %s times more likely to occur under the null hypothesis than under the alternative hypothesis.",
          p_txt, tolower(digit_lbl), dist_prose, if (rej) "is rejected" else "is not rejected", bf01_txt
        )
      )
    })
  }

  report
}
