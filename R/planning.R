# Classical and Bayesian Audit Planning (`auditClassicalPlanning`, `auditBayesianPlanning`).
# Uses hybrid `input_mode = "multi"` so both 0-dataset runs (`dataset_ids = []`)
# and runs with an open dataset work seamlessly.

.make_planning_options <- function(bayesian = FALSE) {
  do.call(jaspNg::jasp_options, c(
    list(
      workflow              = jaspNg::opt_bool(default = FALSE),
      bayesian              = jaspNg::opt_bool(default = bayesian),
      separate_misstatement = jaspNg::opt_bool(default = FALSE, alias = "separateMisstatement"),
      area                  = jaspNg::opt_enum(c("less", "two.sided", "greater"), default = "less")
    ),
    .audit_sampling_objective_fields(),
    list(
      expected_type    = jaspNg::opt_enum(c("expected_rel", "expected_abs", "expected_all"), default = "expected_rel"),
      expected_rel_val = jaspNg::opt_proportion(default = 0.0),
      expected_abs_val = jaspNg::opt_number(default = 0.0, min = 0.0),
      n_items          = jaspNg::opt_int(default = 0L, min = 0L),
      n_units          = jaspNg::opt_number(default = 0.0, min = 0.0)
    ),
    .audit_arm_fields(),
    .audit_prior_fields(default_method = if (bayesian) "default" else "arm"),
    list(
      explanatory_text          = jaspNg::opt_bool(default = FALSE, alias = "explanatoryText"),
      table_prior               = jaspNg::opt_bool(default = FALSE, alias = "tablePrior"),
      table_book_dist           = jaspNg::opt_bool(default = FALSE, alias = "tableBookDist"),
      plot_sample_sizes         = jaspNg::opt_bool(default = FALSE, alias = "plotSampleSizes"),
      plot_error_dist           = jaspNg::opt_bool(default = FALSE, alias = "plotErrorDist"),
      plot_book_dist            = jaspNg::opt_bool(default = FALSE, alias = "plotBookDist"),
      plot_prior                = jaspNg::opt_bool(default = FALSE, alias = "plotPrior"),
      plot_prior_with_posterior = jaspNg::opt_bool(default = TRUE,  alias = "plotPriorWithPosterior"),
      plot_prior_predictive     = jaspNg::opt_bool(default = FALSE, alias = "plotPriorPredictive"),
      display                   = jaspNg::opt_enum(c("number", "percent", "amount"), default = "number"),
      likelihood                = jaspNg::opt_enum(c("hypergeometric", "binomial", "poisson"), default = "binomial"),
      by                        = jaspNg::opt_int(default = 1L, min = 1L),
      max                       = jaspNg::opt_int(default = 5000L, min = 1L)
    )
  ))
}

AuditClassicalPlanningOptions <- .make_planning_options(bayesian = FALSE)
AuditBayesianPlanningOptions  <- .make_planning_options(bayesian = TRUE)

#' Classical Audit Planning
#' @export
auditClassicalPlanning <- jaspNg::jasp_analysis(
  "auditClassicalPlanning",
  options    = AuditClassicalPlanningOptions,
  input_mode = "multi"
) %jasp% function(datasets, opts) {
  report <- jaspNg::jasp_report()
  .run_planning_stage(report, opts, bayesian = FALSE, workflow = FALSE)
  report
}

#' Bayesian Audit Planning
#' @export
auditBayesianPlanning <- jaspNg::jasp_analysis(
  "auditBayesianPlanning",
  options    = AuditBayesianPlanningOptions,
  input_mode = "multi"
) %jasp% function(datasets, opts) {
  report <- jaspNg::jasp_report()
  .run_planning_stage(report, opts, bayesian = TRUE, workflow = FALSE)
  report
}
