# Shared utilities, null-PDF guards, ARM calculations, formatting, and
# D11-safe CRAN bridge helpers for `jaspAuditNg`.

`%||%` <- function(a, b) if (!is.null(a)) a else b

# Evaluate an expression with a null PDF graphics device active so no stray
# `Rplots.pdf` file can ever be created by third-party packages.
.audit_with_null_pdf <- function(expr) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  force(expr)
}

# Run a `jfa` call with deterministic seed and single-core / bounded MCMC options,
# restoring all global R options cleanly on exit.
.audit_with_jfa_options <- function(expr, iter = NULL, warmup = NULL, chains = NULL,
                                    seed = NULL, set_seed = FALSE) {
  old_opts <- options(mc.cores = 1L)
  on.exit(options(old_opts), add = TRUE)
  if (!is.null(iter) && !is.null(warmup) && !is.null(chains)) {
    it <- max(100L, as.integer(iter))
    wu <- min(max(10L, as.integer(warmup)), it - 1L)
    ch <- max(1L, as.integer(chains))
    old_mc <- options(
      mc.iterations  = it,
      mc.warmup      = wu,
      mc.chains      = ch,
      mc.cores       = 1L,
      jfa.iterations = it
    )
    on.exit(options(old_mc), add = TRUE)
  }
  .audit_with_null_pdf({
    jaspNg::jasp_with_optional_seed(isTRUE(set_seed), seed, expr)
  })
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

.audit_safe_num <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NULL)
  v <- suppressWarnings(as.numeric(x)[1L])
  if (is.na(v) && !is.nan(v)) return(NULL)
  v
}

.audit_safe_int <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NULL)
  v <- suppressWarnings(as.integer(round(as.numeric(x)[1L])))
  if (is.na(v)) return(NULL)
  v
}

.audit_first_dataset <- function(datasets) {
  if (is.null(datasets)) return(NULL)
  if (inherits(datasets, "jasp_dataset") || is.environment(datasets)) {
    if (!is.null(datasets$columns)) return(datasets)
  }
  if (is.list(datasets) && length(datasets) > 0L) {
    for (el in datasets) {
      if (!is.null(el)) return(el)
    }
  }
  NULL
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

.audit_bf_title <- function(bf_type) {
  switch(as.character(bf_type)[1L],
    "BF01"    = "BF\u2080\u2081",
    "logBF10" = "Log(BF\u2081\u2080)",
    "LogBF10" = "Log(BF\u2081\u2080)",
    "BF\u2081\u2080"
  )
}

.audit_bf_value <- function(bf10, bf_type) {
  v <- suppressWarnings(as.numeric(bf10)[1L])
  if (is.na(v)) return(NULL)
  switch(as.character(bf_type)[1L],
    "BF01"    = if (v == 0) Inf else 1.0 / v,
    "logBF10" = if (v <= 0) -Inf else log(v),
    "LogBF10" = if (v <= 0) -Inf else log(v),
    v
  )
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
    "high"   = 1.0,
    "medium" = 0.63,
    "low"    = 0.40,
    "custom" = .audit_normalize_prop(ir_custom, 1.0),
    1.0
  )
  cr_val <- switch(as.character(cr)[1L],
    "high"   = 1.0,
    "medium" = 0.52,
    "low"    = 0.34,
    "custom" = .audit_normalize_prop(cr_custom, 1.0),
    1.0
  )
  car_val <- switch(as.character(car)[1L],
    "high"   = 1.0,
    "medium" = 0.50,
    "low"    = 0.25,
    "custom" = .audit_normalize_prop(car_custom, 1.0),
    1.0
  )
  denom <- ir_val * cr_val * car_val
  dr <- if (denom <= 0) Inf else ar / denom
  list(
    ar  = ar,
    ir  = ir_val,
    cr  = cr_val,
    car = car_val,
    dr  = dr
  )
}

# Exact multinomial Bayes factor matching jfa:::.multinomialBf
.audit_multinomial_bf <- function(y, p, alpha_scalar) {
  k <- length(y)
  a <- rep(as.numeric(alpha_scalar), k)
  lbeta_xa <- sum(lgamma(a + y)) - lgamma(sum(a + y))
  lbeta_a  <- sum(lgamma(a)) - lgamma(sum(a))
  if (any(p == 0 & y == 0)) {
    log_bf10 <- lbeta_xa - lbeta_a
  } else {
    nz <- y > 0
    log_bf10 <- (lbeta_xa - lbeta_a) - sum(y[nz] * log(p[nz]))
  }
  exp(log_bf10)
}

# Exact 2 x C contingency table Bayes factor matching jfa:::.contingencyTableBf
.audit_contingency_bf <- function(y, prior_a, fixed = "none") {
  y <- as.matrix(y)
  C <- ncol(y)
  R <- nrow(y)
  ystardot <- rowSums(y)
  ydotstar <- colSums(y)
  a_mat <- matrix(as.numeric(prior_a), nrow = R, ncol = C)
  a_row <- rowSums(a_mat)
  a_col <- colSums(a_mat)
  xi_row <- a_row - (C - 1)
  xi_col <- a_col - (R - 1)
  ldir <- function(v) sum(lgamma(v)) - lgamma(sum(v))
  part1 <- switch(fixed,
    "none"    = ldir(ystardot + xi_row) - ldir(xi_row),
    "rows"    = ldir(ydotstar + xi_col) - ldir(xi_col),
    "columns" = ldir(ystardot + xi_row) - ldir(xi_row)
  )
  part2 <- switch(fixed,
    "none"    = ldir(ydotstar + xi_col) - ldir(xi_col),
    "rows"    = ldir(ystardot + a_row) - ldir(a_row),
    "columns" = ldir(ydotstar + a_col) - ldir(a_col)
  )
  part3 <- ldir(a_mat) - ldir(y + a_mat)
  log_bf01 <- part1 + part2 + part3
  exp(-log_bf01)
}

# Format error message cleanly and decode any D11 aliases/tokens if present
.audit_clean_error <- function(err, alias_map = NULL, data = NULL) {
  msg <- tryCatch(conditionMessage(err), error = function(e) as.character(err))
  if (!is.null(alias_map)) {
    msg <- jaspNg::jasp_decode_aliases(msg, alias_map, data = data)
  }
  jaspNg::jasp_decode(msg)
}
