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
  x <- jaspNg::jasp_to_numeric(df[[col]])
  x <- x[is.finite(x)]
  if (length(x) < 2L) stop("At least 2 valid finite observations are required.", call. = FALSE)

  # Fast vectorized check for at least 3 values containing decimals (matching Classic)
  has_dec <- sum(abs(x - round(x)) > 1e-12)
  if (has_dec < 3L) {
    stop("The data must contain at least two values with decimals.", call. = FALSE)
  }

  .audit_with_jfa_options(set_seed = TRUE, seed = as.integer(seed), expr = {
    test_af <- jfa::repeated_test(x = x, check = shuffle, method = "af",      samples = as.integer(no_samples))
    test_e  <- jfa::repeated_test(x = x, check = shuffle, method = "entropy", samples = as.integer(no_samples))

    bs_af <- as.numeric(test_af$samples)
    bs_e  <- as.numeric(test_e$samples)
    sim_cor <- if (stats::sd(bs_af) > 0 && stats::sd(bs_e) > 0) {
      stats::cor.test(bs_af, bs_e)
    } else {
      list(estimate = NA_real_, statistic = NA_real_, parameter = length(bs_af) - 2L, p.value = NA_real_)
    }

    tab <- table(x)
    uniq_vals <- as.numeric(names(tab))
    uniq_cnts <- as.integer(tab)

    list(
      N                  = as.integer(test_af$n),
      avgFrequency       = as.numeric(test_af$statistic),
      entropy            = as.numeric(test_e$statistic),
      pvalueAvgFrequency = as.numeric(test_af$p.value),
      pvalueEntropy      = as.numeric(test_e$p.value),
      valueCor           = list(
        estimate  = unname(as.numeric(test_af$cor.test$estimate)),
        statistic = unname(as.numeric(test_af$cor.test$statistic)),
        parameter = unname(as.integer(test_af$cor.test$parameter)),
        p.value   = unname(as.numeric(test_af$cor.test$p.value))
      ),
      simCor = list(
        estimate  = unname(as.numeric(sim_cor$estimate)),
        statistic = unname(as.numeric(sim_cor$statistic)),
        parameter = unname(as.integer(sim_cor$parameter)),
        p.value   = unname(as.numeric(sim_cor$p.value))
      ),
      bsAvgFreq          = bs_af,
      bsEntropy          = bs_e,
      uniqueValues       = uniq_vals,
      uniqueCounts       = uniq_cnts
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
    view <- data$select(opts$values)
    st_try <- tryCatch(
      .step_number_bunching(
        view       = view,
        col        = opts$values,
        shuffle    = opts$shuffle,
        no_samples = opts$no_samples,
        seed       = opts$seed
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
      row <- list(name = var_lbl, N = .audit_safe_int(state$N))
      if (isTRUE(opts$avg_frequency)) {
        row$avgFreq <- .audit_safe_num(state$avgFrequency)
        row$pvalue1 <- .audit_safe_num(state$pvalueAvgFrequency)
      }
      if (isTRUE(opts$entropy)) {
        row$entropy <- .audit_safe_num(state$entropy)
        row$pvalue2 <- .audit_safe_num(state$pvalueEntropy)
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
      c_fn <- c("The displayed p-value is for a two-sided test against H\u2080: r = 0.")
      if (is.null(state)) {
        c_rows <- list(list(var1 = "Integer values", var2 = "Decimal values", n = NULL, cor = NULL, t = NULL, df = NULL, pvalue = NULL))
        if (isTRUE(opts$avg_frequency) && isTRUE(opts$entropy)) {
          c_rows[[2L]] <- list(var1 = "Samples frequency", var2 = "Samples entropy", n = NULL, cor = NULL, t = NULL, df = NULL, pvalue = NULL)
        }
      } else {
        c_rows <- list(list(
          var1   = "Integer values",
          var2   = "Decimal values",
          n      = .audit_safe_int(state$N),
          cor    = .audit_safe_num(state$valueCor$estimate),
          t      = .audit_safe_num(state$valueCor$statistic),
          df     = .audit_safe_int(state$valueCor$parameter),
          pvalue = .audit_safe_num(state$valueCor$p.value)
        ))
        if (isTRUE(opts$avg_frequency) && isTRUE(opts$entropy)) {
          c_rows[[2L]] <- list(
            var1   = "Samples frequency",
            var2   = "Samples entropy",
            n      = .audit_safe_int(opts$no_samples),
            cor    = .audit_safe_num(state$simCor$estimate),
            t      = .audit_safe_num(state$simCor$statistic),
            df     = .audit_safe_int(state$simCor$parameter),
            pvalue = .audit_safe_num(state$simCor$p.value)
          )
        }
      }
      sec$table("assumption_checks", "Assumption Checks", columns = c_cols, rows = c_rows, footnotes = c_fn)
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
        vs <- state$uniqueValues[ord]
        cs <- state$uniqueCounts[ord]
        ps <- cs / max(1L, state$N)
        lapply(seq_along(vs), function(i) {
          list(values = .audit_safe_num(vs[i]), counts = .audit_safe_int(cs[i]), percentage = .audit_safe_num(ps[i]))
        })
      }
      sec$table("frequency_table", "Frequency Table", columns = f_cols, rows = f_rows)
    }

    if (is.null(state)) return(invisible(NULL))

    # 4. Simulation Plots (Average Frequency & Entropy)
    if (isTRUE(opts$number_bunching_simulation_plots)) {
      if (isTRUE(opts$avg_frequency)) {
        if (length(unique(state$bsAvgFreq)) <= 1L) {
          sec$callout("sim_freq_warn", "Plotting not possible: There are no repeated values in the simulated samples.", level = "warning")
        } else {
          p_af <- .plot_number_bunching_sim(state$bsAvgFreq, state$avgFrequency, x_label = "Average frequency")
          if (!is.null(p_af)) {
            sec$plot("plot_sim_frequency", "Observed vs. Expected Average Frequency", p_af, width = 480L, height = 320L)
          }
        }
      }
      if (isTRUE(opts$entropy)) {
        if (length(unique(state$bsEntropy)) <= 1L) {
          sec$callout("sim_ent_warn", "Plotting not possible: There are no repeated values in the simulated samples.", level = "warning")
        } else {
          p_ent <- .plot_number_bunching_sim(state$bsEntropy, state$entropy, x_label = "Entropy")
          if (!is.null(p_ent)) {
            sec$plot("plot_sim_entropy", "Observed vs. Expected Entropy", p_ent, width = 480L, height = 320L)
          }
        }
      }
    }

    # 5. Individual Values Histogram
    if (isTRUE(opts$number_bunching_histogram)) {
      p_h <- .plot_number_bunching_values(
        unique_values = state$uniqueValues,
        unique_counts = state$uniqueCounts,
        value_label   = var_lbl,
        no_heads      = opts$no_heads
      )
      if (!is.null(p_h)) {
        sec$plot("plot_values_histogram", "Histogram of Individual Values", p_h, width = 500L, height = 320L)
      }
    }
  })

  # Conclusion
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
