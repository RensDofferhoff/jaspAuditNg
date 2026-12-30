# Audit Sampling Selection (`auditSelection`).
# Supports item and monetary-unit selection with NEO `output_column()` indicator
# attachment and `output_dataset()` live workspace sample export (zero host I/O!).

AuditSelectionOptions <- jaspNg::jasp_options(
  workflow                = jaspNg::opt_bool(default = FALSE),
  id                      = jaspNg::opt_var(default = NULL),
  values                  = jaspNg::opt_var(default = NULL),
  rank                    = jaspNg::opt_var(default = NULL),
  variables               = jaspNg::opt_vars(default = character(0)),
  n                       = jaspNg::opt_int(default = 0L, min = 0L),
  seed                    = jaspNg::opt_int(default = 1L),
  randomize               = jaspNg::opt_bool(default = FALSE),
  units                   = jaspNg::opt_enum(c("items", "values"), default = "items"),
  sampling_method         = jaspNg::opt_enum(c("interval", "cell", "random", "sieve"), default = "interval"),
  start_method            = jaspNg::opt_enum(c("randomStart", "fixedStart"), default = "randomStart", alias = "startMethod"),
  start                   = jaspNg::opt_int(default = 1L, min = 1L),
  explanatory_text        = jaspNg::opt_bool(default = FALSE, alias = "explanatoryText"),
  table_descriptives      = jaspNg::opt_bool(default = FALSE, alias = "tableDescriptives"),
  table_sample            = jaspNg::opt_bool(default = FALSE, alias = "tableSample"),
  table_sample_sort       = jaspNg::opt_bool(default = FALSE, alias = "tableSampleSort"),
  table_sample_sort_order = jaspNg::opt_enum(c("descending", "ascending"), default = "descending", alias = "tableSampleSortOrder"),
  name_indicator          = jaspNg::opt_string(default = ""),
  export_sample           = jaspNg::opt_bool(default = FALSE, alias = c("exportSample", "export_sample")),
  export_sample_title     = jaspNg::opt_string(default = "", alias = c("exportSampleTitle", "export_sample_title", "export_dataset_title"))
)

#' Audit Selection
#' @export
auditSelection <- jaspNg::jasp_analysis(
  "auditSelection",
  options    = AuditSelectionOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()
  .run_selection_stage(report, data, opts, size_n = opts$n, workflow = FALSE)
  report
}
