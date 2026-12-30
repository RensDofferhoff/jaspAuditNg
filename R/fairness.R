# Algorithmic Fairness Evaluation & Workflow
# (`auditClassicalFairness`, `auditClassicalFairnessWorkflow`).
# Powered by `jfa::model_fairness` and `jfa::fairness_selection` with D11-safe
# CRAN aliasing, preserved factor level ordering, CAS caching, and VL6 plots.

# ── Option Schemas ───────────────────────────────────────────────────────────

.audit_fairness_eval_fields <- function() {
  list(
    target                      = jaspNg::opt_var(default = NULL),
    predictions                 = jaspNg::opt_var(default = NULL),
    protected                   = jaspNg::opt_var(default = NULL),
    conf_level                  = jaspNg::opt_ci(default = 0.95),
    privileged                  = jaspNg::opt_string(default = ""),
    positive                    = jaspNg::opt_string(default = ""),
    alternative                 = jaspNg::opt_enum(c("two.sided", "less", "greater"), default = "two.sided"),
    bayes_factor_type           = jaspNg::opt_enum(c("BF10", "BF01", "logBF10"), default = "BF10", alias = "bayesFactorType"),
    explanatory_text            = jaspNg::opt_bool(default = FALSE, alias = "explanatoryText"),
    comparisons_table           = jaspNg::opt_bool(default = FALSE, alias = "comparisonsTable"),
    performance_table           = jaspNg::opt_bool(default = FALSE, alias = "performanceTable"),
    confusion_table             = jaspNg::opt_bool(default = TRUE,  alias = "confusionTable"),
    confusion_table_proportions = jaspNg::opt_bool(default = FALSE, alias = "confusionTableProportions"),
    confusion_table_transposed  = jaspNg::opt_bool(default = FALSE, alias = "confusionTableTransposed"),
    parity_plot                 = jaspNg::opt_bool(default = FALSE, alias = "parityPlot"),
    posterior_plot              = jaspNg::opt_bool(default = FALSE, alias = "posteriorPlot"),
    robustness_plot             = jaspNg::opt_bool(default = FALSE, alias = "robustnessPlot"),
    sequential_plot             = jaspNg::opt_bool(default = FALSE, alias = "sequentialPlot"),
    concentration               = jaspNg::opt_number(default = 1.0, min = 1.0),
    seed                        = jaspNg::opt_int(default = 1L)
  )
}

AuditClassicalFairnessOptions <- do.call(jaspNg::jasp_options, c(
  list(
    workflow = jaspNg::opt_bool(default = FALSE),
    metric   = jaspNg::opt_enum(c("prp", "npvp", "fprp", "fnrp", "tprp", "sp", "pp", "eo", "ap"), default = "prp")
  ),
  .audit_fairness_eval_fields()
))

AuditClassicalFairnessWorkflowOptions <- do.call(jaspNg::jasp_options, c(
  list(
    workflow             = jaspNg::opt_bool(default = TRUE),
    firstquestion        = jaspNg::opt_enum(c("firstquestion_yes", "firstquestion_no"), default = "firstquestion_no"),
    secondquestion       = jaspNg::opt_enum(c("secondquestion_correct", "secondquestion_incorrect", "secondquestion_both"), default = "secondquestion_both"),
    thirdquestion        = jaspNg::opt_enum(c("thirdquestion_positive", "thirdquestion_negative", "thirdquestion_both"), default = "thirdquestion_both"),
    fourthquestion_case_a = jaspNg::opt_enum(c("fourthquestion_caseA_FP", "fourthquestion_caseA_FN"), default = "fourthquestion_caseA_FP", alias = "fourthquestion_caseA"),
    fourthquestion_case_b = jaspNg::opt_enum(c("fourthquestion_caseB_FP", "fourthquestion_caseB_FN"), default = "fourthquestion_caseB_FP", alias = "fourthquestion_caseB"),
    fourthquestion_case_c = jaspNg::opt_enum(c("fourthquestion_caseC_FP", "fourthquestion_caseC_FN"), default = "fourthquestion_caseC_FP", alias = "fourthquestion_caseC"),
    workflow_plot        = jaspNg::opt_bool(default = FALSE, alias = "workflowPlot"),
    evaluation_checked   = jaspNg::opt_bool(default = FALSE, alias = "evaluationChecked")
  ),
  .audit_fairness_eval_fields()
))

# ── Metric Metadata & Workflow Decision Logic ────────────────────────────────

.fairness_metric_info <- function(metric_code) {
  list(
    metric = metric_code,
    title = switch(metric_code,
      "sp"   = "Specificity",
      "ap"   = "Accuracy",
      "fprp" = "False positive rate",
      "fnrp" = "False negative rate",
      "npvp" = "Negative predictive value",
      "pp"   = "Positive rate",
      "prp"  = "Precision",
      "tprp" = "True positive rate",
      "eo"   = c("True positive rate", "False positive rate"),
      "Precision"
    ),
    mainTitle = switch(metric_code,
      "sp"   = "Specificity parity",
      "ap"   = "Accuracy parity",
      "fprp" = "False positive rate parity",
      "fnrp" = "False negative rate parity",
      "npvp" = "Negative predictive value parity",
      "pp"   = "Disparate impact",
      "prp"  = "Predictive rate parity",
      "tprp" = "Equal opportunity",
      "eo"   = "Equalized odds",
      "Predictive rate parity"
    ),
    formula = switch(metric_code,
      "sp"   = "TN / (TN + FP)",
      "ap"   = "(TP + TN) / (TP + FP + TN + FN)",
      "fprp" = "FP / (TN + FP)",
      "fnrp" = "FN / (TP + FN)",
      "npvp" = "TN / (TN + FN)",
      "pp"   = "(TP + FP) / (TP + FP + TN + FN)",
      "prp"  = "TP / (TP + FP)",
      "tprp" = "TP / (TP + FN)",
      "eo"   = c("TP / (TP + FN)", "FP / (TN + FP)"),
      "TP / (TP + FP)"
    )
  )
}

.fairness_workflow_explanation <- function(name_str) {
  switch(name_str,
    "Disparate Impact" = "The algorithm is fair if the positive classification rate (TP + FP) / N is equal across privileged and unprivileged groups. Under the EEOC 80% rule, a ratio below 0.80 flags potential disparate impact.",
    "Equalized Odds" = "The algorithm is fair if both the true positive rate TP / (TP + FN) and false positive rate FP / (TN + FP) are equal across privileged and unprivileged groups.",
    "Predictive Rate Parity" = "The algorithm is fair if precision TP / (TP + FP) is equal across privileged and unprivileged groups.",
    "Equal Opportunity" = "The algorithm is fair if the true positive rate TP / (TP + FN) is equal across privileged and unprivileged groups.",
    "Specificity Parity" = "The algorithm is fair if specificity TN / (TN + FP) is equal across privileged and unprivileged groups.",
    "Negative Predictive Value Parity" = "The algorithm is fair if the negative predictive value TN / (TN + FN) is equal across privileged and unprivileged groups.",
    "Accuracy Parity" = "The algorithm is fair if overall accuracy (TP + TN) / N is equal across privileged and unprivileged groups.",
    "False Positive Rate Parity" = "The algorithm is fair if the false positive rate FP / (TN + FP) is equal across privileged and unprivileged groups.",
    "False Negative Rate Parity" = "The algorithm is fair if the false negative rate FN / (TP + FN) is equal across privileged and unprivileged groups.",
    ""
  )
}

# ── Cached Compute Steps ─────────────────────────────────────────────────────

.step_fairness_selection <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  q1, q2, q3, q4
) {
  .audit_with_null_pdf(jfa::fairness_selection(q1 = q1, q2 = q2, q3 = q3, q4 = q4))
}

.step_fairness_fit <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  view, protected_col, target_col, predictions_col,
  privileged, positive, metric_code, alternative, conf_level,
  seed, concentration, need_bayes = FALSE
) {
  df <- view$to_data_frame()
  cols <- unique(c(protected_col, target_col, predictions_col))
  keep <- rep(TRUE, nrow(df))
  for (cn in cols) keep <- keep & !is.na(df[[cn]])
  df <- df[keep, , drop = FALSE]
  if (nrow(df) < 2L) stop("At least 2 complete observations are required for fairness evaluation.", call. = FALSE)

  # Preserve Arrow Dictionary / factor level order (never sort alphabetically!)
  prot_lvls <- jaspNg::jasp_factor_levels(df[[protected_col]])
  targ_lvls <- jaspNg::jasp_factor_levels(df[[target_col]])
  pred_lvls <- jaspNg::jasp_factor_levels(df[[predictions_col]])

  amap <- jaspNg::jasp_alias_map(cols, prefix = "f")
  safe_df <- jaspNg::jasp_rename_to_safe(df[, cols, drop = FALSE], amap)
  p_s <- unname(amap$to_safe[protected_col])
  t_s <- unname(amap$to_safe[target_col])
  r_s <- unname(amap$to_safe[predictions_col])

  safe_df[[p_s]] <- jaspNg::jasp_to_factor(safe_df[[p_s]], levels = prot_lvls)
  safe_df[[t_s]] <- jaspNg::jasp_to_factor(safe_df[[t_s]], levels = targ_lvls)
  safe_df[[r_s]] <- jaspNg::jasp_to_factor(safe_df[[r_s]], levels = pred_lvls)

  .audit_with_jfa_options(set_seed = TRUE, seed = as.integer(seed), expr = {
    if (!identical(metric_code, "eo")) {
      freq <- jfa::model_fairness(
        data        = safe_df,
        protected   = p_s,
        target      = t_s,
        predictions = r_s,
        privileged  = privileged,
        positive    = positive,
        metric      = metric_code,
        alternative = alternative,
        conf.level  = conf_level,
        prior       = FALSE
      )
      bayes <- if (isTRUE(need_bayes)) {
        jfa::model_fairness(
          data        = safe_df,
          protected   = p_s,
          target      = t_s,
          predictions = r_s,
          privileged  = privileged,
          positive    = positive,
          metric      = metric_code,
          alternative = alternative,
          conf.level  = conf_level,
          prior       = as.numeric(concentration)
        )
      } else {
        NULL
      }
      list(
        frequentist = freq,
        bayesian    = bayes,
        prot_levels = prot_lvls,
        targ_levels = targ_lvls,
        pred_levels = pred_lvls,
        safe_df     = safe_df,
        cols_safe   = list(p = p_s, t = t_s, r = r_s)
      )
    } else {
      tp <- jfa::model_fairness(
        data        = safe_df,
        protected   = p_s,
        target      = t_s,
        predictions = r_s,
        privileged  = privileged,
        positive    = positive,
        metric      = "tprp",
        alternative = alternative,
        conf.level  = conf_level,
        prior       = FALSE
      )
      fp <- jfa::model_fairness(
        data        = safe_df,
        protected   = p_s,
        target      = t_s,
        predictions = r_s,
        privileged  = privileged,
        positive    = positive,
        metric      = "fprp",
        alternative = alternative,
        conf.level  = conf_level,
        prior       = FALSE
      )
      list(
        frequentist = list(tp = tp, fp = fp),
        bayesian    = NULL,
        prot_levels = prot_lvls,
        targ_levels = targ_lvls,
        pred_levels = pred_lvls,
        safe_df     = safe_df,
        cols_safe   = list(p = p_s, t = t_s, r = r_s)
      )
    }
  })
}

.step_fairness_robustness <- jaspNg::jasp_step(cache = "auto") %jasp% function(cross_tab) {
  grid <- seq(1.0, 101.0, by = 0.5)
  bfs <- vapply(grid, function(a) {
    .audit_contingency_bf(cross_tab, a, fixed = "none")
  }, numeric(1L))
  list(concentrations = grid, bf10 = bfs)
}

.step_fairness_sequential <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  safe_df, cols_safe, positive, negative, metric_code, prot_levels, user_conc
) {
  n_tot <- nrow(safe_df)
  if (n_tot < 2L) return(list(n = integer(0), user = numeric(0), extra = list()))
  steps <- if (n_tot <= 150L) {
    seq.int(2L, n_tot)
  } else {
    unique(as.integer(round(seq(2, n_tot, length.out = 150L))))
  }
  priors <- list(
    `User prior`              = as.numeric(user_conc),
    `Uniform prior`           = 1.0,
    `Concentrated prior`      = 10.0,
    `Ultraconcentrated prior` = 50.0
  )
  res_mat <- matrix(NA_real_, nrow = length(steps), ncol = length(priors))
  colnames(res_mat) <- names(priors)
  p_vec <- as.character(safe_df[[cols_safe$p]])
  t_vec <- as.character(safe_df[[cols_safe$t]])
  r_vec <- as.character(safe_df[[cols_safe$r]])

  for (si in seq_along(steps)) {
    jaspNg::jasp_check_cancelled()
    m <- steps[si]
    ct <- matrix(0, nrow = 2L, ncol = length(prot_levels))
    idx_m <- seq_len(m)
    for (gi in seq_along(prot_levels)) {
      g <- prot_levels[gi]
      sel <- p_vec[idx_m] == g
      if (!any(sel)) next
      ts <- t_vec[idx_m][sel]
      rs <- r_vec[idx_m][sel]
      tp <- sum(ts == positive & rs == positive)
      fp <- sum(ts != positive & rs == positive)
      tn <- sum(ts != positive & rs != positive)
      fn <- sum(ts == positive & rs != positive)
      num <- switch(metric_code,
        "pp"   = tp + fp,
        "prp"  = tp,
        "ap"   = tp + tn,
        "fnrp" = fn,
        "fprp" = fp,
        "tprp" = tp,
        "npvp" = tn,
        "sp"   = tn,
        tp
      )
      den <- switch(metric_code,
        "pp"   = tp + fp + tn + fn,
        "prp"  = tp + fp,
        "ap"   = tp + fp + tn + fn,
        "fnrp" = tp + fn,
        "fprp" = tn + fp,
        "tprp" = tp + fn,
        "npvp" = tn + fn,
        "sp"   = tn + fp,
        tp + fp
      )
      ct[1L, gi] <- num
      ct[2L, gi] <- max(0, den - num)
    }
    for (pi in seq_along(priors)) {
      res_mat[si, pi] <- tryCatch(.audit_contingency_bf(ct, priors[[pi]], fixed = "none"), error = function(e) NA_real_)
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

# ── Shared Fairness Evaluation Report Emitter ────────────────────────────────

.emit_fairness_comparisons_table <- function(sec, id, title, metric_title, metric_code, mf_obj,
                                             privileged, conf_level, alternative) {
  ov <- sprintf("%g%% Confidence Interval", round(conf_level * 100, 3))
  cols <- list(
    jaspNg::jasp_col("group",     "",           "string"),
    jaspNg::jasp_col("metric",    metric_title, "number"),
    jaspNg::jasp_col("metric_lb", "Lower",      "number", overtitle = ov),
    jaspNg::jasp_col("metric_ub", "Upper",      "number", overtitle = ov),
    jaspNg::jasp_col("parity",    "Parity",     "number"),
    jaspNg::jasp_col("parity_lb", "Lower",      "number", overtitle = ov),
    jaspNg::jasp_col("parity_ub", "Upper",      "number", overtitle = ov),
    jaspNg::jasp_col("p",         "p",          "pvalue")
  )
  hyp_fn <- switch(alternative,
    "less"    = sprintf("The null hypothesis specifies that the %s of an unprivileged group is greater than or equal to that of the privileged (P) group.", tolower(metric_title)),
    "greater" = sprintf("The null hypothesis specifies that the %s of an unprivileged group is lower than or equal to that of the privileged (P) group.", tolower(metric_title)),
    sprintf("The null hypothesis specifies that the %s of an unprivileged group is equal to that of the privileged (P) group.", tolower(metric_title))
  )
  fns <- c(hyp_fn, "p-values are uncorrected for multiple comparisons and are based on Fisher's exact test.")
  if (identical(metric_code, "pp")) {
    fns <- c(fns, "According to the 80 percent rule, a protected-to-privileged positive rate ratio below 0.80 indicates potential unfairness.")
  }

  if (is.null(mf_obj)) {
    sec$table(id, title, columns = cols, rows = list(), footnotes = fns)
    return(invisible(NULL))
  }

  metrics <- mf_obj$metric$all
  parity  <- mf_obj$parity$all
  or_all  <- mf_obj$odds.ratio$all
  p_idx <- which(rownames(metrics) == privileged)
  if (length(p_idx) == 1L) {
    ord <- c(p_idx, setdiff(seq_len(nrow(metrics)), p_idx))
    metrics <- metrics[ord, , drop = FALSE]
    parity  <- parity[ord, , drop = FALSE]
  }
  rnames <- rownames(metrics)
  rnames[1L] <- paste0(rnames[1L], " (P)")
  pvals <- c(NA_real_, as.numeric(or_all$p.value))

  rows <- lapply(seq_along(rnames), function(i) {
    list(
      group     = rnames[i],
      metric    = .audit_safe_num(metrics$estimate[i]),
      metric_lb = .audit_safe_num(metrics$lb[i]),
      metric_ub = .audit_safe_num(metrics$ub[i]),
      parity    = .audit_safe_num(parity$estimate[i]),
      parity_lb = if (i == 1L) NULL else .audit_safe_num(parity$lb[i]),
      parity_ub = if (i == 1L) NULL else .audit_safe_num(parity$ub[i]),
      p         = if (i == 1L) NULL else .audit_safe_num(pvals[i])
    )
  })
  sec$table(id, title, columns = cols, rows = rows, footnotes = fns)
}

.emit_fairness_evaluation <- function(report, data, opts, metric_code, workflow = FALSE) {
  minfo <- .fairness_metric_info(metric_code)
  is_eo <- identical(metric_code, "eo")

  ready <- !is.null(data) &&
    !.audit_null_or_empty(opts$protected) && (opts$protected %in% data$columns) &&
    !.audit_null_or_empty(opts$target) && (opts$target %in% data$columns) &&
    !.audit_null_or_empty(opts$predictions) && (opts$predictions %in% data$columns) &&
    nzchar(trimws(opts$privileged)) && nzchar(trimws(opts$positive))

  need_bayes <- !is_eo && (isTRUE(opts$posterior_plot) || isTRUE(opts$robustness_plot) || isTRUE(opts$sequential_plot))

  fit_bundle <- NULL
  err_msg <- NULL
  if (ready) {
    view <- data$select(unique(c(opts$protected, opts$target, opts$predictions)))
    ft <- tryCatch(
      .step_fairness_fit(
        view            = view,
        protected_col   = opts$protected,
        target_col      = opts$target,
        predictions_col = opts$predictions,
        privileged      = opts$privileged,
        positive        = opts$positive,
        metric_code     = metric_code,
        alternative     = opts$alternative,
        conf_level      = opts$conf_level,
        seed            = opts$seed,
        concentration   = opts$concentration,
        need_bayes      = need_bayes
      ),
      error = function(e) e
    )
    if (inherits(ft, "error")) {
      err_msg <- .audit_clean_error(ft, data = data)
    } else {
      fit_bundle <- ft
    }
  }

  prot_lbl <- if (!.audit_null_or_empty(opts$protected)) .audit_disp(data, opts$protected) else ""
  sec_title <- if (isTRUE(workflow)) "Evaluation" else "Assessing Model Fairness"

  .audit_section(report, "fairness_evaluation", sec_title, function(sec) {
    if (!is.null(err_msg)) {
      sec$callout("fairness_error", err_msg, level = "error", title = "Fairness Evaluation Error")
      return(invisible(NULL))
    }

    # 1. Omnibus Test Table
    o_cols <- list(jaspNg::jasp_col("group", "", "string"))
    if (is_eo) o_cols <- c(o_cols, list(jaspNg::jasp_col("metric", "Metric", "string")))
    o_cols <- c(o_cols, list(
      jaspNg::jasp_col("n",     "n",        "int"),
      jaspNg::jasp_col("value", "X\u00b2",  "number"),
      jaspNg::jasp_col("df",    "df",       "int"),
      jaspNg::jasp_col("p",     "p",        "pvalue")
    ))
    o_fns <- c(sprintf("The null hypothesis specifies that the %s is equal across protected groups.",
                       tolower(paste(minfo$title, collapse = " and "))))

    if (is.null(fit_bundle)) {
      if (!.audit_null_or_empty(opts$protected) && !.audit_null_or_empty(opts$target) &&
          !.audit_null_or_empty(opts$predictions) && (!nzchar(trimws(opts$privileged)) || !nzchar(trimws(opts$positive)))) {
        o_fns <- c(o_fns, "Please specify a privileged group and positive class to start the analysis.")
      }
      sec$table("omnibus_test", sprintf("Omnibus Test - %s", minfo$mainTitle), columns = o_cols, rows = list(), footnotes = o_fns)
    } else if (!is_eo) {
      fr <- fit_bundle$frequentist
      sec$table(
        "omnibus_test",
        sprintf("Omnibus Test - %s", minfo$mainTitle),
        columns = o_cols,
        rows = list(list(
          group = prot_lbl,
          n     = .audit_safe_int(fr$n),
          value = .audit_safe_num(fr$statistic),
          df    = .audit_safe_int(fr$parameter),
          p     = .audit_safe_num(fr$p.value)
        )),
        footnotes = o_fns
      )
    } else {
      fr_tp <- fit_bundle$frequentist$tp
      fr_fp <- fit_bundle$frequentist$fp
      sec$table(
        "omnibus_test",
        sprintf("Omnibus Test - %s", minfo$mainTitle),
        columns = o_cols,
        rows = list(
          list(group = prot_lbl, metric = "True positive rate",  n = .audit_safe_int(fr_tp$n), value = .audit_safe_num(fr_tp$statistic), df = .audit_safe_int(fr_tp$parameter), p = .audit_safe_num(fr_tp$p.value)),
          list(group = "",       metric = "False positive rate", n = .audit_safe_int(fr_fp$n), value = .audit_safe_num(fr_fp$statistic), df = .audit_safe_int(fr_fp$parameter), p = .audit_safe_num(fr_fp$p.value))
        ),
        footnotes = o_fns
      )
    }

    # 2. Comparisons to Privileged (P) Group Table(s)
    if (isTRUE(opts$comparisons_table)) {
      if (!is_eo) {
        .emit_fairness_comparisons_table(
          sec, "comparisons_table", "Comparisons to Privileged (P) Group",
          minfo$title, metric_code,
          if (!is.null(fit_bundle)) fit_bundle$frequentist else NULL,
          opts$privileged, opts$conf_level, opts$alternative
        )
      } else {
        .emit_fairness_comparisons_table(
          sec, "comparisons_table_tpr", "Comparisons to Privileged (P) Group - True Positive Rate",
          "True Positive Rate", "tprp",
          if (!is.null(fit_bundle)) fit_bundle$frequentist$tp else NULL,
          opts$privileged, opts$conf_level, opts$alternative
        )
        .emit_fairness_comparisons_table(
          sec, "comparisons_table_fpr", "Comparisons to Privileged (P) Group - False Positive Rate",
          "False Positive Rate", "fprp",
          if (!is.null(fit_bundle)) fit_bundle$frequentist$fp else NULL,
          opts$privileged, opts$conf_level, opts$alternative
        )
      }
    }

    # 3. Model Performance Table
    if (isTRUE(opts$performance_table)) {
      p_cols <- list(
        jaspNg::jasp_col("group",     "",          "string"),
        jaspNg::jasp_col("support",   "Support",   "int"),
        jaspNg::jasp_col("accuracy",  "Accuracy",  "number"),
        jaspNg::jasp_col("precision", "Precision", "number"),
        jaspNg::jasp_col("recall",    "Recall",    "number"),
        jaspNg::jasp_col("f1",        "F1 Score",  "number")
      )
      p_rows <- if (is.null(fit_bundle)) {
        list()
      } else {
        fr_use <- if (is_eo) fit_bundle$frequentist$fp else fit_bundle$frequentist
        perf <- fr_use$performance$all
        lapply(seq_len(nrow(perf)), function(i) {
          list(
            group     = rownames(perf)[i],
            support   = .audit_safe_int(perf$support[i]),
            accuracy  = .audit_safe_num(perf$accuracy[i]),
            precision = .audit_safe_num(perf$precision[i]),
            recall    = .audit_safe_num(perf$recall[i]),
            f1        = .audit_safe_num(perf$f1.score[i])
          )
        })
      }
      sec$table("performance_table", "Model Performance", columns = p_cols, rows = p_rows)
    }

    # 4. Confusion Matrix Table
    if (isTRUE(opts$confusion_table) && !is.null(fit_bundle)) {
      fr_use <- if (is_eo) fit_bundle$frequentist$tp else fit_bundle$frequentist
      grp_lvls <- fit_bundle$prot_levels
      priv_mat <- fr_use$confusion.matrix[[opts$privileged]]$matrix
      is_prop  <- isTRUE(opts$confusion_table_proportions)
      is_trans <- isTRUE(opts$confusion_table_transposed)
      val_type <- if (is_prop) "number" else "int"

      if (!is_trans) {
        row_lvls <- rownames(priv_mat)
        col_lvls <- colnames(priv_mat)
        cm_cols <- list(
          jaspNg::jasp_col("group", "",         "string"),
          jaspNg::jasp_col("obs",   "Observed", "string")
        )
        for (ci in seq_along(col_lvls)) {
          cm_cols[[length(cm_cols) + 1L]] <- jaspNg::jasp_col(paste0("c_", ci), col_lvls[ci], val_type, overtitle = "Predicted")
        }
      } else {
        row_lvls <- colnames(priv_mat)
        col_lvls <- rownames(priv_mat)
        cm_cols <- list(
          jaspNg::jasp_col("group", "",          "string"),
          jaspNg::jasp_col("pred",  "Predicted", "string")
        )
        for (ci in seq_along(col_lvls)) {
          cm_cols[[length(cm_cols) + 1L]] <- jaspNg::jasp_col(paste0("c_", ci), col_lvls[ci], val_type, overtitle = "Observed")
        }
      }

      if (is_eo) {
        cm_cols <- c(cm_cols, list(
          jaspNg::jasp_col("fmetric", minfo$title[1L], "number"),
          jaspNg::jasp_col("smetric", minfo$title[2L], "number")
        ))
        est1 <- fit_bundle$frequentist$tp$metric$all$estimate
        est2 <- fit_bundle$frequentist$fp$metric$all$estimate
      } else {
        cm_cols <- c(cm_cols, list(jaspNg::jasp_col("metric", minfo$title[1L], "number")))
        est1 <- fr_use$metric$all$estimate
      }

      cm_rows <- list()
      for (gi in seq_along(grp_lvls)) {
        g <- grp_lvls[gi]
        mat <- fr_use$confusion.matrix[[g]]$matrix
        if (is.null(mat)) next
        tot <- sum(mat)
        for (ri in seq_along(row_lvls)) {
          r <- list(group = if (ri == 1L) g else "")
          if (!is_trans) {
            r$obs <- row_lvls[ri]
            vals <- as.numeric(mat[ri, ])
          } else {
            r$pred <- row_lvls[ri]
            vals <- as.numeric(mat[, ri])
          }
          if (is_prop && tot > 0) vals <- vals / tot
          for (ci in seq_along(col_lvls)) {
            r[[paste0("c_", ci)]] <- if (is_prop) .audit_safe_num(vals[ci]) else .audit_safe_int(vals[ci])
          }
          if (is_eo) {
            r$fmetric <- if (ri == 1L) .audit_safe_num(est1[gi]) else NULL
            r$smetric <- if (ri == 1L) .audit_safe_num(est2[gi]) else NULL
          } else {
            r$metric <- if (ri == 1L) .audit_safe_num(est1[gi]) else NULL
          }
          cm_rows[[length(cm_rows) + 1L]] <- r
        }
      }

      cm_fns <- c(sprintf("Positive class: %s.", opts$positive))
      if (is_eo) {
        cm_fns <- c(cm_fns, sprintf("%s = %s; %s = %s.", minfo$title[1L], minfo$formula[1L], minfo$title[2L], minfo$formula[2L]))
      } else {
        cm_fns <- c(cm_fns, sprintf("%s = %s.", minfo$title[1L], minfo$formula[1L]))
      }
      sec$table("confusion_matrix", "Confusion Matrix", columns = cm_cols, rows = cm_rows, footnotes = cm_fns)
    }

    if (is.null(fit_bundle)) return(invisible(NULL))

    # 5. Parity Estimates Plot(s)
    if (isTRUE(opts$parity_plot)) {
      emit_parity <- function(pid, ptitle, m_title, m_code, mf_o) {
        par_df <- mf_o$parity$all
        unpriv <- setdiff(rownames(par_df), opts$privileged)
        if (length(unpriv) < 1L) unpriv <- rownames(par_df)
        sub_p <- par_df[unpriv, , drop = FALSE]
        p_par <- .plot_fairness_parity(
          groups       = rownames(sub_p),
          parity       = sub_p$estimate,
          lo           = sub_p$lb,
          hi           = sub_p$ub,
          metric_title = m_title,
          privileged   = opts$privileged,
          show_80_rule = identical(m_code, "pp")
        )
        if (!is.null(p_par)) {
          sec$plot(pid, ptitle, p_par, width = 460L, height = max(180L, as.integer(42L * nrow(sub_p))))
        }
      }
      if (!is_eo) {
        emit_parity("parity_plot", "Parity Estimates Plot", minfo$title[1L], metric_code, fit_bundle$frequentist)
      } else {
        emit_parity("parity_plot_tpr", "Parity Estimates Plot - True Positive Rate Parity",  "True positive rate",  "tprp", fit_bundle$frequentist$tp)
        emit_parity("parity_plot_fpr", "Parity Estimates Plot - False Positive Rate Parity", "False positive rate", "fprp", fit_bundle$frequentist$fp)
      }
    }

    # 6. Bayesian Fairness Plots (non-EO)
    if (!is_eo && !is.null(fit_bundle$bayesian)) {
      mf_b <- fit_bundle$bayesian
      if (isTRUE(opts$posterior_plot)) {
        p_po <- .plot_fairness_posterior(mf_b, privileged = opts$privileged)
        if (!is.null(p_po)) {
          sec$plot("fairness_posterior_plot", "Prior and Posterior Distribution Plot", p_po, width = 480L, height = 320L)
        }
      }
      if (isTRUE(opts$robustness_plot)) {
        rob <- .step_fairness_robustness(mf_b$crossTab)
        p_rob <- .plot_bf_robustness_concentration(
          concentrations     = rob$concentrations,
          bf10_vals          = rob$bf10,
          user_concentration = opts$concentration,
          bf_type            = opts$bayes_factor_type
        )
        if (!is.null(p_rob)) {
          sec$plot("fairness_robustness_plot", "Bayes Factor Robustness Plot", p_rob, width = 480L, height = 320L)
        }
      }
      if (isTRUE(opts$sequential_plot)) {
        seq_f <- .step_fairness_sequential(
          safe_df     = fit_bundle$safe_df,
          cols_safe   = fit_bundle$cols_safe,
          positive    = opts$positive,
          negative    = mf_b$negative,
          metric_code = metric_code,
          prot_levels = fit_bundle$prot_levels,
          user_conc   = opts$concentration
        )
        if (length(seq_f$n) >= 2L) {
          p_seq <- .plot_sequential_bf(
            n_vals       = seq_f$n,
            bf_vals      = seq_f$user,
            bf_type      = opts$bayes_factor_type,
            extra_series = seq_f$extra
          )
          if (!is.null(p_seq)) {
            sec$plot("fairness_sequential_plot", "Sequential Analysis Plot", p_seq, width = 480L, height = 320L)
          }
        }
      }
    }
  })

  # Conclusion
  if (isTRUE(opts$explanatory_text) && !is.null(fit_bundle) && is.null(err_msg)) {
    .audit_section(report, "conclusion", "Conclusion", function(sec) {
      alpha <- 1.0 - opts$conf_level
      if (is_eo) {
        pa <- fit_bundle$frequentist$tp$p.value
        pb <- fit_bundle$frequentist$fp$p.value
        ra <- is.finite(pa) && pa < alpha
        rb <- is.finite(pb) && pb < alpha
        any_r <- ra || rb
        txt <- sprintf(
          "The p-values are %s and %s; the null hypothesis of equal true positive rate and false positive rate across protected groups %s.",
          .audit_format_pval(pa), .audit_format_pval(pb), if (any_r) "is rejected" else "is not rejected"
        )
      } else {
        pv <- fit_bundle$frequentist$p.value
        rej <- is.finite(pv) && pv < alpha
        txt <- sprintf(
          "The p-value is %s and the null hypothesis of equal %s across protected groups %s.",
          .audit_format_pval(pv), tolower(minfo$title[1L]), if (rej) "is rejected" else "is not rejected"
        )
      }
      sec$text("conclusion_text", txt)
    })
  }

  invisible(fit_bundle)
}

# ── Entry Points ─────────────────────────────────────────────────────────────

#' Algorithmic Fairness Evaluation
#' @export
auditClassicalFairness <- jaspNg::jasp_analysis(
  "auditClassicalFairness",
  options    = AuditClassicalFairnessOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  if (isTRUE(opts$explanatory_text)) {
    minfo <- .fairness_metric_info(opts$metric)
    .audit_section(report, "procedure", "Procedure", function(sec) {
      sec$text(
        "procedure_text",
        sprintf(
          "This procedure evaluates algorithmic fairness via **%s** at type-I error %g%% for positive class *%s* relative to privileged group *%s*.",
          tolower(minfo$mainTitle),
          round((1.0 - opts$conf_level) * 100, 3),
          if (nzchar(opts$positive)) opts$positive else "...",
          if (nzchar(opts$privileged)) opts$privileged else "..."
        )
      )
    })
  }

  .emit_fairness_evaluation(report, data, opts, metric_code = opts$metric, workflow = FALSE)
  report
}

#' Algorithmic Fairness Workflow
#' @export
auditClassicalFairnessWorkflow <- jaspNg::jasp_analysis(
  "auditClassicalFairnessWorkflow",
  options    = AuditClassicalFairnessWorkflowOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  if (isTRUE(opts$explanatory_text)) {
    .audit_section(report, "procedure", "Procedure", function(sec) {
      sec$text(
        "procedure_text",
        "The algorithmic fairness decision-making workflow selects the most appropriate fairness measure for your context by answering the structured workflow questions, and then evaluates the chosen measure on the dataset."
      )
    })
  }

  # Map QML question answers to jfa::fairness_selection(q1, q2, q3, q4) + active path tags
  q1 <- q2 <- q3 <- q4 <- NULL
  path_tags <- character(0)
  if (identical(opts$firstquestion, "firstquestion_no")) {
    q1 <- 2L
    path_tags <- c("q1_no")
  } else {
    q1 <- 1L
    path_tags <- c("q1_yes")
    if (identical(opts$secondquestion, "secondquestion_both")) {
      q2 <- 3L
      path_tags <- c(path_tags, "q2_both")
    } else if (identical(opts$secondquestion, "secondquestion_incorrect")) {
      q2 <- 2L
      path_tags <- c(path_tags, "q2_incorrect")
      if (identical(opts$fourthquestion_case_c, "fourthquestion_caseC_FP")) {
        q4 <- 1L
        path_tags <- c(path_tags, "q4c_fp")
      } else {
        q4 <- 2L
        path_tags <- c(path_tags, "q4c_fn")
      }
    } else {
      q2 <- 1L
      path_tags <- c(path_tags, "q2_correct")
      if (identical(opts$thirdquestion, "thirdquestion_both")) {
        q3 <- 3L
        path_tags <- c(path_tags, "q3_both")
      } else if (identical(opts$thirdquestion, "thirdquestion_positive")) {
        q3 <- 1L
        path_tags <- c(path_tags, "q3_pos")
        if (identical(opts$fourthquestion_case_a, "fourthquestion_caseA_FP")) {
          q4 <- 1L
          path_tags <- c(path_tags, "q4a_fp")
        } else {
          q4 <- 2L
          path_tags <- c(path_tags, "q4a_fn")
        }
      } else {
        q3 <- 2L
        path_tags <- c(path_tags, "q3_neg")
        if (identical(opts$fourthquestion_case_b, "fourthquestion_caseB_FP")) {
          q4 <- 1L
          path_tags <- c(path_tags, "q4b_fp")
        } else {
          q4 <- 2L
          path_tags <- c(path_tags, "q4b_fn")
        }
      }
    }
  }

  sel_state <- .step_fairness_selection(q1, q2, q3, q4)
  chosen_measure <- as.character(sel_state$measure)[1L]
  chosen_name    <- as.character(sel_state$name)[1L]

  .audit_section(report, "fairness_selection", "Selection", function(sec) {
    msg <- sprintf("The most suitable fairness measure is **%s**.", tolower(chosen_name))
    if (isTRUE(opts$explanatory_text)) {
      expl <- .fairness_workflow_explanation(chosen_name)
      if (nzchar(expl)) msg <- paste0(msg, "\n\n", expl)
    }
    sec$text("selected_measure_text", msg)

    sec$table(
      "selected_measure_summary",
      "Selected Fairness Measure",
      columns = list(
        jaspNg::jasp_col("measure", "Code",             "string"),
        jaspNg::jasp_col("name",    "Fairness measure", "string")
      ),
      rows = list(list(measure = chosen_measure, name = chosen_name))
    )

    if (isTRUE(opts$workflow_plot)) {
      p_wf <- .plot_fairness_workflow(chosen_measure, path_tags)
      if (!is.null(p_wf)) {
        sec$plot("workflow_plot", "Decision-Making Workflow Plot", p_wf, width = 620L, height = 440L)
      }
    }
  })

  if (isTRUE(opts$evaluation_checked)) {
    .emit_fairness_evaluation(report, data, opts, metric_code = chosen_measure, workflow = TRUE)
  }

  report
}
