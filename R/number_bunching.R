# Repeated Values / Number Bunching Analysis (`auditClassicalNumberBunching`).
# Powered by `jfa::repeated_test` with automatic BLAKE3 CAS caching and
# theme-free Vega-Lite v6 visualizations.

AuditClassicalNumberBunchingOptions <- jaspNg::jasp_options(
  values                           = jaspNg::opt_var(default = NULL),
  avg_frequency                    = jaspNg::opt_bool(default = TRUE,  alias = "avgFrequency"),
  entropy                          = jaspNg::opt_bool(default = FALSE),
  shuffle                          = jaspNg::opt_enum(c("last", "lasttwo", "all"), default = "lasttwo"),
  explanatory_text                 = jaspNg::opt_bool(default = TRUE,  alias = "explanatoryText"),
  confidence                       = jaspNg::opt_ci(default = 0.95),
  correlation_table                = jaspNg::opt_bool(default = TRUE,  alias = "correlationTable"),
  summary_table                    = jaspNg::opt_bool(default = FALSE, alias = "summaryTable"),
  number_bunching_simulation_plots = jaspNg::opt_bool(default = FALSE, alias = "numberBunchingSimulationPlots"),
  number_bunching_histogram        = jaspNg::opt_bool(default = FALSE, alias = "numberBunchingHistogram"),
  no_heads                         = jaspNg::opt_int(default = 0L, min = 0L, max = 20L, alias = "noHeads"),
  no_samples                       = jaspNg::opt_int(default = 500L, min = 100L, max = 500000L, alias = "noSamples"),
  seed                             = jaspNg::opt_int(default = 1L)
)

# ── Cached Compute Step ──────────────────────────────────────────────────────

.step_number_bunching <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  view, col, shuffle, no_samples, seed
) {
  df <- view$to_data_frame()
  x <- jaspNg::jasp_coerce_numeric(df[[col]], label = col, allow_na = TRUE, allow_inf = TRUE)
  x <- x[is.finite(x)]
  if (length(x) < 2L) stop("At least 2 valid finite observations are required.", call. = FALSE)
  if (sum(abs(x - round(x)) > 1e-12) < 3L) {
    stop("The data must contain at least two values with decimals.", call. = FALSE)
  }

  seed_int <- as.integer(seed)
  if (length(seed_int) != 1L || is.na(seed_int)) seed_int <- 1L
  .audit_with_jfa_options(expr = {
    # Run both statistics under the exact same seed so `jfa::repeated_test()`
    # evaluates average frequency and entropy over identical decimal permutations,
    # preserving the true negative correlation (`simCor`) between them.
    test_af <- jaspNg::jasp_with_seed(
      seed_int,
      jfa::repeated_test(x = x, check = shuffle, method = "af",      samples = as.integer(no_samples))
    )
    test_e <- jaspNg::jasp_with_seed(
      seed_int,
      jfa::repeated_test(x = x, check = shuffle, method = "entropy", samples = as.integer(no_samples))
    )

    bs_af <- as.numeric(test_af$samples)
    bs_e  <- as.numeric(test_e$samples)
    sim_cor <- if (isTRUE(jaspStatsNg::js_safe_std(bs_af) > 0) && isTRUE(jaspStatsNg::js_safe_std(bs_e) > 0)) {
      stats::cor.test(bs_af, bs_e)
    } else {
      list(estimate = NA_real_, statistic = NA_real_, parameter = length(bs_af) - 2L, p.value = NA_real_)
    }
    vc <- test_af$cor.test

    tab <- table(x)
    list(
      N                  = as.integer(test_af$n),
      avgFrequency       = as.numeric(test_af$statistic),
      entropy            = as.numeric(test_e$statistic),
      pvalueAvgFrequency = as.numeric(test_af$p.value),
      pvalueEntropy      = as.numeric(test_e$p.value),
      valueCor           = list(
        estimate  = if (!is.null(vc)) unname(as.numeric(vc$estimate))  else NA_real_,
        statistic = if (!is.null(vc)) unname(as.numeric(vc$statistic)) else NA_real_,
        parameter = if (!is.null(vc)) unname(as.integer(vc$parameter)) else as.integer(test_af$n) - 2L,
        p.value   = if (!is.null(vc)) unname(as.numeric(vc$p.value))   else NA_real_
      ),
      simCor = list(
        estimate  = unname(as.numeric(sim_cor$estimate)),
        statistic = unname(as.numeric(sim_cor$statistic)),
        parameter = unname(as.integer(sim_cor$parameter)),
        p.value   = unname(as.numeric(sim_cor$p.value))
      ),
      bsAvgFreq    = bs_af,
      bsEntropy    = bs_e,
      uniqueValues = as.numeric(names(tab)),
      uniqueCounts = as.integer(tab)
    )
  })
}

# ── Entry Point ──────────────────────────────────────────────────────────────

#' Repeated Values (Number Bunching) Analysis
#' @export
auditClassicalNumberBunching <- jaspNg::jasp_analysis(
  "auditClassicalNumberBunching",
  options    = AuditClassicalNumberBunchingOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  if (isTRUE(opts$explanatory_text)) {
    .audit_section(report, "procedure", "Procedure", function(sec) {
      sec$text(
        "procedure_text",
        sprintf(
          "This procedure analyzes the frequency with which values repeat within a data set to identify potential tampering, testing the null hypothesis of no unexpected repetition at type-I error %g%% under the assumption that integer and decimal portions are independent.",
          round((1.0 - opts$confidence) * 100, 2)
        )
      )
    })
  }

  has_var <- !is.null(data) && !.audit_null_or_empty(opts$values) && (opts$values %in% data$columns)
  state <- NULL
  err_msg <- NULL
  if (has_var) {
    st_try <- tryCatch(
      .step_number_bunching(
        view = data$select(opts$values), col = opts$values,
        shuffle = opts$shuffle, no_samples = opts$no_samples, seed = opts$seed
      ),
      error = function(e) e
    )
    if (inherits(st_try, "error")) {
      err_msg <- .audit_clean_error(st_try, data = data)
    } else {
      state <- st_try
    }
  }

  var_lbl <- if (has_var) .audit_disp(data, opts$values) else ""

  .audit_section(report, "repeated_values", "Assessing Repeated Values", function(sec) {
    if (!is.null(err_msg)) {
      sec$callout("number_bunching_error", err_msg, level = "error", title = "Repeated Values Error")
      return(invisible(NULL))
    }

    # 1. Repeated Values Test Table
    t_cols <- list(
      jaspNg::jasp_col("name", "",  "string"),
      jaspNg::jasp_col("N",    "n", "int")
    )
    if (isTRUE(opts$avg_frequency)) {
      t_cols <- c(t_cols, list(
        jaspNg::jasp_col("avgFreq", "Average", "number", overtitle = "Frequency"),
        jaspNg::jasp_col("pvalue1", "p",       "pvalue", overtitle = "Frequency")
      ))
    }
    if (isTRUE(opts$entropy)) {
      t_cols <- c(t_cols, list(
        jaspNg::jasp_col("entropy", "S", "number", overtitle = "Entropy"),
        jaspNg::jasp_col("pvalue2", "p", "pvalue", overtitle = "Entropy")
      ))
    }
    t_fn <- c(sprintf("The displayed p-value is one-sided and is computed on the basis of %d samples.", as.integer(opts$no_samples)))

    if (is.null(state)) {
      sec$table("repeated_values_test", "Repeated Values Test", columns = t_cols, rows = list(), footnotes = t_fn)
    } else {
      row <- list(name = var_lbl, N = jaspNg::jasp_cell_int(state$N))
      if (isTRUE(opts$avg_frequency)) {
        row$avgFreq <- jaspNg::jasp_cell_num(state$avgFrequency)
        row$pvalue1 <- jaspNg::jasp_cell_num(state$pvalueAvgFrequency)
      }
      if (isTRUE(opts$entropy)) {
        row$entropy <- jaspNg::jasp_cell_num(state$entropy)
        row$pvalue2 <- jaspNg::jasp_cell_num(state$pvalueEntropy)
      }
      sec$table("repeated_values_test", "Repeated Values Test", columns = t_cols, rows = list(row), footnotes = t_fn)
    }

    # 2. Assumption Checks Correlation Table
    if (isTRUE(opts$correlation_table)) {
      c_cols <- list(
        jaspNg::jasp_col("var1",   "",   "string"),
        jaspNg::jasp_col("var2",   "",   "string"),
        jaspNg::jasp_col("n",      "n",  "int"),
        jaspNg::jasp_col("cor",    "r",  "number"),
        jaspNg::jasp_col("t",      "t",  "number"),
        jaspNg::jasp_col("df",     "df", "int"),
        jaspNg::jasp_col("pvalue", "p",  "pvalue")
      )
      both_m <- isTRUE(opts$avg_frequency) && isTRUE(opts$entropy)
      c_rows <- if (is.null(state)) {
        data.frame(
          var1 = c("Integer values", if (both_m) "Samples frequency"),
          var2 = c("Decimal values", if (both_m) "Samples entropy"),
          n = NA_integer_, cor = NA_real_, t = NA_real_, df = NA_integer_, pvalue = NA_real_,
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(
          var1   = c("Integer values", if (both_m) "Samples frequency"),
          var2   = c("Decimal values", if (both_m) "Samples entropy"),
          n      = jaspNg::jasp_cell_int(c(state$N, if (both_m) opts$no_samples)),
          cor    = jaspNg::jasp_cell_num(c(state$valueCor$estimate,  if (both_m) state$simCor$estimate)),
          t      = jaspNg::jasp_cell_num(c(state$valueCor$statistic, if (both_m) state$simCor$statistic)),
          df     = jaspNg::jasp_cell_int(c(state$valueCor$parameter, if (both_m) state$simCor$parameter)),
          pvalue = jaspNg::jasp_cell_num(c(state$valueCor$p.value,   if (both_m) state$simCor$p.value)),
          stringsAsFactors = FALSE
        )
      }
      sec$table("assumption_checks", "Assumption Checks", columns = c_cols, rows = c_rows,
                footnotes = c("The displayed p-value is for a two-sided test against H\u2080: r = 0."))
    }

    # 3. Frequency Table of Unique Values
    if (isTRUE(opts$summary_table)) {
      f_cols <- list(
        jaspNg::jasp_col("values",     "Value",      "number"),
        jaspNg::jasp_col("counts",     "Count",      "int"),
        jaspNg::jasp_col("percentage", "Percentage", "percent")
      )
      f_rows <- if (is.null(state)) {
        list()
      } else {
        ord <- order(-state$uniqueCounts, state$uniqueValues)
        cs <- state$uniqueCounts[ord]
        data.frame(
          values     = jaspNg::jasp_cell_num(state$uniqueValues[ord]),
          counts     = jaspNg::jasp_cell_int(cs),
          percentage = jaspNg::jasp_cell_num(cs / max(1L, state$N))
        )
      }
      sec$table("frequency_table", "Frequency Table", columns = f_cols, rows = f_rows)
    }

    if (is.null(state)) return(invisible(NULL))

    # 4. Simulation Plots (Average Frequency & Entropy)
    if (isTRUE(opts$number_bunching_simulation_plots)) {
      emit_sim <- function(sim_vals, obs_val, warn_id, plot_id, title, x_lbl) {
        if (length(unique(sim_vals)) <= 1L) {
          sec$callout(warn_id, "Plotting not possible: There are no repeated values in the simulated samples.", level = "warning")
        } else {
          p <- .plot_number_bunching_sim(sim_vals, obs_val, x_label = x_lbl)
          if (!is.null(p)) sec$plot(plot_id, title, p, width = 480L, height = 320L)
        }
      }
      if (isTRUE(opts$avg_frequency)) {
        emit_sim(state$bsAvgFreq, state$avgFrequency, "sim_freq_warn", "plot_sim_frequency",
                 "Observed vs. Expected Average Frequency", "Average frequency")
      }
      if (isTRUE(opts$entropy)) {
        emit_sim(state$bsEntropy, state$entropy, "sim_ent_warn", "plot_sim_entropy",
                 "Observed vs. Expected Entropy", "Entropy")
      }
    }

    # 5. Individual Values Histogram
    if (isTRUE(opts$number_bunching_histogram)) {
      p_h <- .plot_number_bunching_values(
        unique_values = state$uniqueValues, unique_counts = state$uniqueCounts,
        value_label = var_lbl, no_heads = opts$no_heads
      )
      if (!is.null(p_h)) {
        sec$plot("plot_values_histogram", "Histogram of Individual Values", p_h, width = 500L, height = 320L)
      }
    }
  })

  if (isTRUE(opts$explanatory_text) && !is.null(state) && is.null(err_msg)) {
    .audit_section(report, "conclusion", "Conclusion", function(sec) {
      rej <- is.finite(state$pvalueAvgFrequency) && (state$pvalueAvgFrequency < (1.0 - opts$confidence))
      p_txt <- sprintf("%s %s \u03b1", .audit_format_pval(state$pvalueAvgFrequency), if (rej) "<" else "\u2265")
      sec$text(
        "conclusion_text",
        sprintf(
          "The p-value is %s and the null hypothesis that the data do not contain an unexpected amount of repeated values %s.",
          p_txt, if (rej) "is rejected" else "is not rejected"
        )
      )
    })
  }

  report
}
