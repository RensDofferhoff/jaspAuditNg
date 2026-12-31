# Classical and Bayesian Audit Evaluation (`auditClassicalEvaluation`, `auditBayesianEvaluation`).
# Uses hybrid `input_mode = "multi"` so both 0-dataset summary-statistics runs
# (`dataset_ids = []`) and D11-encoded dataset runs (`data` / `pdata`) work seamlessly.

.make_evaluation_options <- function(bayesian = FALSE) {
  do.call(jaspNg::jasp_options, c(
    list(
      workflow              = jaspNg::opt_bool(default = FALSE),
      bayesian              = jaspNg::opt_bool(default = bayesian),
      separate_misstatement = jaspNg::opt_bool(default = FALSE, alias = "separateMisstatement"),
      by                    = jaspNg::opt_int(default = 1L, min = 1L),
      max                   = jaspNg::opt_int(default = 5000L, min = 1L),
      id                    = jaspNg::opt_var(default = NULL),
      values                = jaspNg::opt_var(default = NULL),
      values_audit          = jaspNg::opt_var(default = NULL, alias = "values.audit"),
      times                 = jaspNg::opt_var(default = NULL),
      stratum               = jaspNg::opt_var(default = NULL),
      data_type             = jaspNg::opt_enum(c("pdata", "data", "stats"), default = "stats", alias = "dataType"),
      n                     = jaspNg::opt_int(default = 0L, min = 0L),
      x                     = jaspNg::opt_number(default = 0.0, min = 0.0),
      n_items               = jaspNg::opt_int(default = 0L, min = 0L),
      n_units               = jaspNg::opt_number(default = 0.0, min = 0.0)
    ),
    .audit_sampling_objective_fields(),
    .audit_arm_fields(),
    .audit_prior_fields(default_method = if (bayesian) "default" else "arm"),
    list(
      expected_type                  = jaspNg::opt_enum(c("expected_rel", "expected_abs", "expected_all"), default = "expected_rel"),
      expected_rel_val               = jaspNg::opt_proportion(default = 0.0),
      expected_abs_val               = jaspNg::opt_number(default = 0.0, min = 0.0),
      explanatory_text               = jaspNg::opt_bool(default = FALSE, alias = "explanatoryText"),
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
      display                        = jaspNg::opt_enum(c("number", "percent", "amount"), default = "number"),
      method                         = jaspNg::opt_enum(
        c("hypergeometric", "binomial", "poisson", "stringer.binomial", "mpu", "direct", "difference", "quotient", "regression"),
        default = "binomial"
      ),
      lta               = jaspNg::opt_bool(default = TRUE),
      critical_items    = jaspNg::opt_any(default = NULL),
      critical_negative = jaspNg::opt_bool(default = TRUE),
      critical_name     = jaspNg::opt_string(default = ""),
      critical_action   = jaspNg::opt_enum(c("inspect", "remove"), default = "inspect"),
      area              = jaspNg::opt_enum(c("less", "two.sided", "greater"), default = "less"),
      pooling           = jaspNg::opt_bool(default = FALSE),
      hurdle            = jaspNg::opt_bool(default = FALSE),
      warmup            = jaspNg::opt_int(default = 1000L, min = 10L),
      iter              = jaspNg::opt_int(default = 2000L, min = 100L),
      chains            = jaspNg::opt_int(default = 4L, min = 1L, max = 10L),
      mcmc_seed         = jaspNg::opt_int(default = 1L, alias = "mcmc.seed")
    )
  ))
}

AuditClassicalEvaluationOptions <- .make_evaluation_options(bayesian = FALSE)
AuditBayesianEvaluationOptions  <- .make_evaluation_options(bayesian = TRUE)

#' Classical Audit Evaluation
#' @export
auditClassicalEvaluation <- jaspNg::jasp_analysis(
  "auditClassicalEvaluation",
  options    = AuditClassicalEvaluationOptions,
  input_mode = "multi"
) %jasp% function(datasets, opts) {
  report <- jaspNg::jasp_report()
  data <- jaspNg::jasp_resolve_dataset(datasets)
  .run_evaluation_stage(report, data, opts, bayesian = FALSE, workflow = FALSE)
  report
}

#' Bayesian Audit Evaluation
#' @export
auditBayesianEvaluation <- jaspNg::jasp_analysis(
  "auditBayesianEvaluation",
  options    = AuditBayesianEvaluationOptions,
  input_mode = "multi"
) %jasp% function(datasets, opts) {
  report <- jaspNg::jasp_report()
  data <- jaspNg::jasp_resolve_dataset(datasets)
  .run_evaluation_stage(report, data, opts, bayesian = TRUE, workflow = FALSE)
  report
}
