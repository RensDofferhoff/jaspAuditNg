#' Module descriptor for `jaspAuditNg` (discovered by `jaspNg`).
#' @export
MODULE <- jaspNg::jasp_module(
  name     = "jaspAuditNg",
  version  = "0.1.0",
  analyses = list(
    auditClassicalWorkflow         = auditClassicalWorkflow,
    auditBayesianWorkflow          = auditBayesianWorkflow,
    auditClassicalPlanning         = auditClassicalPlanning,
    auditBayesianPlanning          = auditBayesianPlanning,
    auditSelection                 = auditSelection,
    auditClassicalEvaluation       = auditClassicalEvaluation,
    auditBayesianEvaluation        = auditBayesianEvaluation,
    auditClassicalEstimation       = auditClassicalEstimation,
    auditBayesianEstimation        = auditBayesianEstimation,
    auditClassicalBenfordsLaw      = auditClassicalBenfordsLaw,
    auditClassicalNumberBunching   = auditClassicalNumberBunching,
    auditClassicalFairnessWorkflow = auditClassicalFairnessWorkflow,
    auditClassicalFairness         = auditClassicalFairness
  )
)

.onLoad <- function(libname, pkgname) {
  jaspNg::jasp_bind_package_metadata(asNamespace(pkgname), pkgname)
}
