# Classical and Bayesian Audit Sampling Workflows
# (`auditClassicalWorkflow`, `auditBayesianWorkflow`).
# Guides the auditor through Procedure -> Planning -> Selection -> Execution -> Evaluation -> Conclusion.

.make_workflow_options <- function(bayesian = FALSE) {
  do.call(jaspNg::jasp_options, c(
    list(
      workflow              = jaspNg::opt_bool(default = TRUE),
      bayesian              = jaspNg::opt_bool(default = bayesian),
      separate_misstatement = jaspNg::opt_bool(default = FALSE, alias = "separateMisstatement"),
      data_type             = jaspNg::opt_enum(c("pdata", "data", "stats"), default = "data", alias = "dataType"),
      id                    = jaspNg::opt_var(default = NULL),
      values                = jaspNg::opt_var(default = NULL),
      rank                  = jaspNg::opt_var(default = NULL),
      variables             = jaspNg::opt_vars(default = character(0)),
      values_audit          = jaspNg::opt_var(default = NULL, alias = "values.audit"),
      times                 = jaspNg::opt_var(default = NULL),
      stratum               = jaspNg::opt_var(default = NULL)
    ),
    .audit_sampling_objective_fields(),
    .audit_arm_fields(),
    .audit_prior_fields(default_method = if (bayesian) "default" else "arm"),
    list(
      expected_type                  = jaspNg::opt_enum(c("expected_rel", "expected_abs", "expected_all"), default = "expected_rel"),
      expected_rel_val               = jaspNg::opt_proportion(default = 0.0),
      expected_abs_val               = jaspNg::opt_number(default = 0.0, min = 0.0),
      explanatory_text               = jaspNg::opt_bool(default = FALSE, alias = "explanatoryText"),
      table_prior                    = jaspNg::opt_bool(default = FALSE, alias = "tablePrior"),
      table_book_dist                = jaspNg::opt_bool(default = FALSE, alias = "tableBookDist"),
      plot_sample_sizes              = jaspNg::opt_bool(default = FALSE, alias = "plotSampleSizes"),
      plot_error_dist                = jaspNg::opt_bool(default = FALSE, alias = "plotErrorDist"),
      plot_book_dist                 = jaspNg::opt_bool(default = FALSE, alias = "plotBookDist"),
      plot_prior                     = jaspNg::opt_bool(default = FALSE, alias = "plotPrior"),
      plot_prior_with_posterior      = jaspNg::opt_bool(default = TRUE,  alias = "plotPriorWithPosterior"),
      plot_prior_predictive          = jaspNg::opt_bool(default = FALSE, alias = "plotPriorPredictive"),
      display                        = jaspNg::opt_enum(c("number", "percent", "amount"), default = "number"),
      likelihood                     = jaspNg::opt_enum(c("hypergeometric", "binomial", "poisson"), default = "binomial"),
      by                             = jaspNg::opt_int(default = 1L, min = 1L),
      max                            = jaspNg::opt_int(default = 5000L, min = 1L),
      critical_items                 = jaspNg::opt_any(default = NULL),
      critical_negative              = jaspNg::opt_bool(default = TRUE),
      critical_name                  = jaspNg::opt_string(default = "critical"),
      critical_action                = jaspNg::opt_enum(c("inspect", "remove"), default = "inspect"),
      sampling_checked               = jaspNg::opt_bool(default = FALSE, alias = "samplingChecked"),
      add_sel_vars                   = jaspNg::opt_bool(default = FALSE),
      seed                           = jaspNg::opt_int(default = 1L),
      randomize                      = jaspNg::opt_bool(default = FALSE),
      units                          = jaspNg::opt_enum(c("items", "values"), default = "items"),
      sampling_method                = jaspNg::opt_enum(c("interval", "cell", "random", "sieve"), default = "interval"),
      start_method                   = jaspNg::opt_enum(c("randomStart", "fixedStart"), default = "randomStart", alias = "startMethod"),
      start                          = jaspNg::opt_int(default = 1L, min = 1L),
      table_descriptives             = jaspNg::opt_bool(default = FALSE, alias = "tableDescriptives"),
      table_sample                   = jaspNg::opt_bool(default = FALSE, alias = "tableSample"),
      table_sample_sort              = jaspNg::opt_bool(default = FALSE, alias = "tableSampleSort"),
      table_sample_sort_order        = jaspNg::opt_enum(c("descending", "ascending"), default = "descending", alias = "tableSampleSortOrder"),
      execution_checked              = jaspNg::opt_bool(default = FALSE, alias = "executionChecked"),
      annotation                     = jaspNg::opt_enum(c("continuous", "binary"), default = "continuous"),
      indicator_col                  = jaspNg::opt_string(default = "selected"),
      variable_col                   = jaspNg::opt_string(default = "auditResult"),
      paste_variables                = jaspNg::opt_bool(default = FALSE, alias = "pasteVariables"),
      perform_audit                  = jaspNg::opt_any(default = NULL, alias = "performAudit"),
      evaluation_checked             = jaspNg::opt_bool(default = FALSE, alias = "evaluationChecked"),
      table_taints                   = jaspNg::opt_bool(default = FALSE, alias = "tableTaints"),
      table_prior_posterior          = jaspNg::opt_bool(default = FALSE, alias = "tablePriorPosterior"),
      table_corrections              = jaspNg::opt_bool(default = FALSE, alias = "tableCorrections"),
      table_assumptions              = jaspNg::opt_bool(default = FALSE, alias = "tableAssumptions"),
      table_assumptions_confidence   = jaspNg::opt_ci(default = 0.95,    alias = "tableAssumptionsConfidence"),
      plot_objectives                = jaspNg::opt_bool(default = FALSE, alias = "plotObjectives"),
      plot_estimates                 = jaspNg::opt_bool(default = FALSE, alias = "plotEstimates"),
      plot_sequential_analysis       = jaspNg::opt_bool(default = FALSE, alias = "plotSequentialAnalysis"),
      plot_posterior                 = jaspNg::opt_bool(default = FALSE, alias = "plotPosterior"),
      plot_posterior_info            = jaspNg::opt_bool(default = TRUE,  alias = "plotPosteriorInfo"),
      plot_posterior_predictive      = jaspNg::opt_bool(default = FALSE, alias = "plotPosteriorPredictive"),
      plot_scatter                   = jaspNg::opt_bool(default = FALSE, alias = "plotScatter"),
      plot_scatter_correlation       = jaspNg::opt_bool(default = FALSE, alias = "plotScatterCorrelation"),
      plot_scatter_id                = jaspNg::opt_bool(default = FALSE, alias = "plotScatterId"),
      overall_materiality            = jaspNg::opt_bool(default = FALSE, alias = "overallMateriality"),
      overall_materiality_type       = jaspNg::opt_enum(c("overallMaterialityRelative", "overallMaterialityAbsolute"), default = "overallMaterialityRelative", alias = "overallMaterialityType"),
      overall_materiality_percentage = jaspNg::opt_proportion(default = 0.1, alias = "overallMaterialityPercentage"),
      overall_materiality_amount     = jaspNg::opt_number(default = 0.0, min = 0.0, alias = "overallMaterialityAmount"),
      method                         = jaspNg::opt_enum(
        c("hypergeometric", "binomial", "poisson", "stringer.binomial", "mpu", "direct", "difference", "quotient", "regression"),
        default = "binomial"
      ),
      lta     = jaspNg::opt_bool(default = TRUE),
      area    = jaspNg::opt_enum(c("less", "two.sided", "greater"), default = "less"),
      pooling = jaspNg::opt_bool(default = FALSE),
      hurdle  = jaspNg::opt_bool(default = FALSE),
      warmup  = jaspNg::opt_int(default = 1000L, min = 10L),
      iter    = jaspNg::opt_int(default = 2000L, min = 100L),
      chains  = jaspNg::opt_int(default = 4L, min = 1L, max = 10L),
      mcmc_seed = jaspNg::opt_int(default = 1L, alias = "mcmc.seed")
    )
  ))
}

AuditClassicalWorkflowOptions <- .make_workflow_options(bayesian = FALSE)
AuditBayesianWorkflowOptions  <- .make_workflow_options(bayesian = TRUE)

.run_audit_workflow <- function(data, opts, bayesian) {
  report <- jaspNg::jasp_report()

  id_col  <- opts$id
  val_col <- opts$values
  has_id  <- !is.null(data) && !.audit_null_or_empty(id_col) && (id_col %in% data$columns)
  has_val <- has_id && !.audit_null_or_empty(val_col) && (val_col %in% data$columns)

  book_stats <- NULL
  book_view  <- NULL
  if (has_id) {
    cols_p <- unique(c(id_col, if (has_val) val_col))
    book_view <- data$select(cols_p)
    book_stats <- .step_book_descriptives(book_view, id_col, if (has_val) val_col else NULL)
  }

  N_items <- if (!is.null(book_stats)) book_stats$N.items else 0L
  N_units <- if (!is.null(book_stats)) book_stats$N.units else 0.0

  risks <- .audit_arm_calc(
    conf_level = opts$conf_level,
    ir = opts$ir, ir_custom = opts$ir_custom,
    cr = opts$cr, cr_custom = opts$cr_custom,
    car = opts$car, car_custom = opts$car_custom
  )

  # ── Stage 1: Procedure (Explanatory text + Book Descriptives + Book Dist Plot) ──
  .audit_section(report, "procedure", "Procedure", function(sec) {
    if (isTRUE(opts$explanatory_text)) {
      conf_lbl <- if (!isTRUE(bayesian)) sprintf("%.2f%%", (1 - risks$dr) * 100) else sprintf("%.2f%%", opts$conf_level * 100)
      txt <- if (!isTRUE(opts$materiality_test) && !isTRUE(opts$min_precision_test)) {
        "Select one or both sampling objectives to begin planning an audit sample."
      } else {
        sprintf("Audit sampling workflow (%s) at %s confidence.", if (isTRUE(bayesian)) "Bayesian" else "Classical", conf_lbl)
      }
      sec$text("procedure_text", txt)
    }

    if (isTRUE(opts$table_book_dist) && has_val && !is.null(book_stats)) {
      sec$table(
        "book_descriptives",
        "Descriptive Statistics for Book Values",
        columns = list(
          jaspNg::jasp_col("N",      "Population size", "int"),
          jaspNg::jasp_col("val",    "Value",           "number"),
          jaspNg::jasp_col("absval", "Absolute value",  "number"),
          jaspNg::jasp_col("mean",   "Mean",            "number"),
          jaspNg::jasp_col("sigma",  "Std. deviation",  "number"),
          jaspNg::jasp_col("q1",     "1",               "number", overtitle = "Quartile"),
          jaspNg::jasp_col("q2",     "2",               "number", overtitle = "Quartile"),
          jaspNg::jasp_col("q3",     "3",               "number", overtitle = "Quartile")
        ),
        rows = list(list(
          N      = jaspNg::jasp_cell_int(book_stats$N.items),
          val    = jaspNg::jasp_cell_num(book_stats$N.units),
          absval = jaspNg::jasp_cell_num(book_stats$N.units.abs),
          mean   = jaspNg::jasp_cell_num(book_stats$mean),
          sigma  = jaspNg::jasp_cell_num(book_stats$sd),
          q1     = jaspNg::jasp_cell_num(book_stats$quantile[1L]),
          q2     = jaspNg::jasp_cell_num(book_stats$quantile[2L]),
          q3     = jaspNg::jasp_cell_num(book_stats$quantile[3L])
        ))
      )
    }

    if (isTRUE(opts$plot_book_dist) && has_val && !is.null(book_stats) && length(book_stats$values) > 0L) {
      p_bd <- .plot_book_distribution(
        values      = book_stats$values,
        mean_val    = book_stats$mean,
        sd_val      = book_stats$sd,
        quartiles   = book_stats$quantile,
        value_label = .audit_disp(data, val_col)
      )
      if (!is.null(p_bd)) {
        sec$plot("plot_book_dist", "Distribution of Book Values", p_bd, width = 480L, height = 300L)
      }
    }
  })

  .emit_audit_arm_section(report, opts, risks)

  # Check readiness for Planning stage
  mat_ready <- isTRUE(opts$materiality_test) && (
    (identical(opts$materiality_type, "materiality_rel") && opts$materiality_rel_val > 0) ||
    (identical(opts$materiality_type, "materiality_abs") && opts$materiality_abs_val > 0 && has_val)
  )
  prec_ready <- isTRUE(opts$min_precision_test) && opts$min_precision_rel_val > 0
  if (!has_id || !(mat_ready || prec_ready)) {
    return(report)
  }

  # Optional critical items output column
  crit_name <- jaspNg::jasp_cell_str(opts$critical_name, default = "")
  if (has_val && isTRUE(opts$critical_negative) && nzchar(crit_name)) {
    df_crit <- data$select(val_col)$to_data_frame(include_row_id = TRUE)
    bv_c <- jaspNg::jasp_coerce_numeric(df_crit[[val_col]], label = val_col, allow_na = TRUE, allow_inf = TRUE)
    crit_ind <- as.integer(ifelse(is.finite(bv_c) & bv_c < 0, 1L, 0L))
    jaspNg::jasp_emit_output_column(
      report      = report,
      target      = data,
      key         = "critical_transactions",
      name        = crit_name,
      values      = crit_ind,
      row_ids     = as.integer(df_crit[["__row_id"]]),
      column_type = "ordinal",
      description = "Critical transactions indicator (1 = negative book value, 0 = otherwise)"
    )
  }

  # ── Stage 2: Planning ──
  plan_state <- .run_planning_stage(
    report           = report,
    opts             = opts,
    bayesian         = bayesian,
    workflow         = TRUE,
    N_units_override = N_units,
    book_view        = book_view,
    values_col       = if (has_val) val_col else NULL
  )
  if (is.null(plan_state) || !isTRUE(opts$sampling_checked)) {
    return(report)
  }

  # ── Stage 3: Selection ──
  sel_state <- .run_selection_stage(
    report         = report,
    data           = data,
    opts           = opts,
    size_n         = plan_state$n,
    workflow       = TRUE,
    override_start = plan_state$start
  )
  if (is.null(sel_state)) return(report)

  # ── Stage 3b: Execution (emit selection indicator output column when enabled) ──
  ind_col <- jaspNg::jasp_cell_str(opts$indicator_col, default = "")
  if (isTRUE(opts$execution_checked) && nzchar(ind_col)) {
    jaspNg::jasp_emit_output_column(
      report      = report,
      target      = data,
      key         = "workflow_selection_indicator",
      name        = ind_col,
      values      = as.integer(sel_state$indicator_vec),
      row_ids     = sel_state$base_row_ids,
      column_type = "ordinal",
      description = sprintf("Workflow selection counter (n = %d units)", sel_state$n.units)
    )
  }

  if (!isTRUE(opts$evaluation_checked)) {
    return(report)
  }

  # ── Stage 4: Evaluation + Conclusion ──
  # In Bayesian workflow, `method` mirrors `likelihood` if not explicitly overridden
  eval_opts <- opts
  if (isTRUE(bayesian)) {
    eval_opts$method <- opts$likelihood
  }
  times_col_use <- if (nzchar(ind_col) && (ind_col %in% data$columns)) ind_col else NULL

  .run_evaluation_stage(
    report             = report,
    data               = data,
    opts               = eval_opts,
    bayesian           = bayesian,
    workflow           = TRUE,
    N_items_override   = N_items,
    N_units_override   = N_units,
    times_col_override = times_col_use,
    annotation_mode    = opts$annotation
  )

  report
}

#' Classical Audit Sampling Workflow
#' @export
auditClassicalWorkflow <- jaspNg::jasp_analysis(
  "auditClassicalWorkflow",
  options    = AuditClassicalWorkflowOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  .run_audit_workflow(data, opts, bayesian = FALSE)
}

#' Bayesian Audit Sampling Workflow
#' @export
auditBayesianWorkflow <- jaspNg::jasp_analysis(
  "auditBayesianWorkflow",
  options    = AuditBayesianWorkflowOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  .run_audit_workflow(data, opts, bayesian = TRUE)
}
