# Shared utilities, sandbox-guarded jfa execution, ARM calculations,
# formatting, and D11-safe CRAN bridge helpers for `jaspAuditNg`.

`%||%` <- function(a, b) if (!is.null(a)) a else b

# Run a `jfa` call under `jaspNg::jasp_with_sandbox_guards()` with optional
# deterministic seeding and bounded single-core MCMC options, restoring all
# global R options cleanly on exit.
.audit_with_jfa_options <- function(expr, iter = NULL, warmup = NULL, chains = NULL,
                                    seed = NULL, set_seed = FALSE,
                                    quiet = FALSE, suppress_warnings = FALSE) {
  if (!is.null(iter) && !is.null(warmup) && !is.null(chains)) {
    it <- max(100L, as.integer(iter))
    wu <- min(max(10L, as.integer(warmup)), it - 1L)
    ch <- max(1L, as.integer(chains))
    old_mc <- options(
      mc.iterations  = it,
      mc.warmup      = wu,
      mc.chains      = ch,
      jfa.iterations = it
    )
    on.exit(options(old_mc), add = TRUE)
  }
  jaspNg::jasp_with_sandbox_guards(
    single_core       = TRUE,
    null_device       = TRUE,
    quiet             = quiet,
    suppress_warnings = suppress_warnings,
    expr              = jaspNg::jasp_with_optional_seed(isTRUE(set_seed), seed, expr)
  )
}

.audit_null_or_empty <- function(x) {
  if (is.null(x) || length(x) == 0L) return(TRUE)
  if (is.character(x)) return(all(is.na(x) | !nzchar(trimws(x))))
  FALSE
}

.audit_disp <- function(data, col) {
  if (.audit_null_or_empty(col)) return("")
  col1 <- as.character(col)[1L]
  if (!is.null(data) && is.function(data$display_name)) {
    dn <- tryCatch(data$display_name(col1), error = function(e) NULL)
    if (!is.null(dn) && nzchar(dn)) return(as.character(dn)[1L])
  }
  jaspNg::jasp_decode(col1)
}

.audit_section <- function(report, id, title, fn, collapsed_by_default = FALSE) {
  sub <- jaspNg::jasp_report()
  fn(sub)
  if (length(sub$.nodes) > 0L) {
    report$section(
      id                   = jaspNg::jasp_slug_id(id),
      title                = title,
      children             = sub$.nodes,
      collapsed_by_default = isTRUE(collapsed_by_default)
    )
  }
  invisible(NULL)
}

.audit_format_pval <- function(p) {
  v <- suppressWarnings(as.numeric(p)[1L])
  if (is.na(v) || !is.finite(v)) return("NA")
  if (v < 0.001) "< .001" else sprintf("%.3f", v)
}

# Thin normalizer mapping Audit QML's lowercase `"logBF10"` to `jaspBayesNg`'s
# canonical `"LogBF10"` (since `jaspBayesNg:::.jb_normalize_bf_type()` is case-sensitive).
.audit_norm_bf_type <- function(bf_type) {
  bt <- as.character(bf_type %||% "BF10")[1L]
  if (identical(bt, "logBF10")) "LogBF10" else bt
}

.audit_col_type_for_display <- function(display) {
  if (identical(display, "percent")) "percent" else "number"
}

.audit_normalize_prop <- function(val, default = 0.0) {
  v <- suppressWarnings(as.numeric(val)[1L])
  if (is.na(v) || !is.finite(v)) return(default)
  if (v > 1.0 && v <= 100.0) v <- v / 100.0
  v
}

# Exact Classic Audit Risk Model (ARM) mapping matching jaspAudit.
.audit_arm_calc <- function(conf_level, ir = "high", ir_custom = 1.0,
                            cr = "high", cr_custom = 1.0,
                            car = "high", car_custom = 1.0) {
  ar <- 1.0 - as.numeric(conf_level)
  ir_val <- switch(as.character(ir)[1L],
    "high" = 1.0, "medium" = 0.63, "low" = 0.40,
    "custom" = .audit_normalize_prop(ir_custom, 1.0), 1.0
  )
  cr_val <- switch(as.character(cr)[1L],
    "high" = 1.0, "medium" = 0.52, "low" = 0.34,
    "custom" = .audit_normalize_prop(cr_custom, 1.0), 1.0
  )
  car_val <- switch(as.character(car)[1L],
    "high" = 1.0, "medium" = 0.50, "low" = 0.25,
    "custom" = .audit_normalize_prop(car_custom, 1.0), 1.0
  )
  denom <- ir_val * cr_val * car_val
  list(ar = ar, ir = ir_val, cr = cr_val, car = car_val, dr = if (denom <= 0) Inf else ar / denom)
}

# Exact multinomial Bayes factor matching jfa:::.multinomialBf
.audit_multinomial_bf <- function(y, p, alpha_scalar) {
  a <- rep(as.numeric(alpha_scalar), length(y))
  lbeta_xa <- sum(lgamma(a + y)) - lgamma(sum(a + y))
  lbeta_a  <- sum(lgamma(a)) - lgamma(sum(a))
  log_bf10 <- if (any(p == 0 & y == 0)) {
    lbeta_xa - lbeta_a
  } else {
    nz <- y > 0
    (lbeta_xa - lbeta_a) - sum(y[nz] * log(p[nz]))
  }
  jaspBayesNg::jb_safe_exp(log_bf10)
}

# Exact 2 x C contingency table Bayes factor matching jfa:::.contingencyTableBf
.audit_contingency_bf <- function(y, prior_a, fixed = "none") {
  y <- as.matrix(y)
  a_mat <- matrix(as.numeric(prior_a), nrow = nrow(y), ncol = ncol(y))
  a_row <- rowSums(a_mat)
  a_col <- colSums(a_mat)
  xi_row <- a_row - (ncol(y) - 1)
  xi_col <- a_col - (nrow(y) - 1)
  ldir <- function(v) sum(lgamma(v)) - lgamma(sum(v))
  part1 <- switch(fixed,
    "rows" = ldir(colSums(y) + xi_col) - ldir(xi_col),
    ldir(rowSums(y) + xi_row) - ldir(xi_row)
  )
  part2 <- switch(fixed,
    "none"    = ldir(colSums(y) + xi_col) - ldir(xi_col),
    "rows"    = ldir(rowSums(y) + a_row) - ldir(a_row),
    "columns" = ldir(colSums(y) + a_col) - ldir(a_col)
  )
  log_bf01 <- part1 + part2 + (ldir(a_mat) - ldir(y + a_mat))
  jaspBayesNg::jb_safe_exp(-log_bf01)
}

# Format error message cleanly and decode any D11 aliases/tokens if present
.audit_clean_error <- function(err, alias_map = NULL, data = NULL) {
  msg <- tryCatch(conditionMessage(err), error = function(e) as.character(err))
  if (!is.null(alias_map)) {
    msg <- jaspNg::jasp_decode_aliases(msg, alias_map, data = data)
  }
  jaspNg::jasp_decode(msg)
}
