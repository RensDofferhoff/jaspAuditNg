# Theme-free Vega-Lite v6 plot builders for `jaspAuditNg` using `jaspGraphsNg`.
#
# Invariants enforced on every builder:
# - Theme-free (zero hardcoded fonts/backgrounds; zero `jasp_zoom`).
# - `clip = TRUE` on all curves, bars, points, rules, ribbons, and text marks.
# - `vl_text()` for text channels (NEVER `vl_t()`, which is temporal!).
# - `vl_field()` for `x2`/`y2` secondary channels.
# - Shared `jaspGraphsNg` builders (`jg_distribution_plot`, `jg_prior_and_posterior`,
#   `jg_curve_with_bands`, `jg_forest_plot`, `jg_bf_sequential`, `jg_discrete_color_scale`).
# - Consistent axis titles and shared color scales/legends across `vl_layer()`.
# - Lazy `data.frame` inside `vl_chart()` for automatic Arrow sidecar offload.

.AUDIT_LOG10_SUPERSCRIPT_EXPR <- paste0(
  "'10' + replace(replace(replace(replace(replace(replace(replace(replace(",
  "replace(replace(replace(format(round(log(datum.value) / LN10), 'd'), ",
  "/[-\u2212]/g, '\u207b'), /0/g, '\u2070'), /1/g, '\u00b9'), /2/g, '\u00b2'), ",
  "/3/g, '\u00b3'), /4/g, '\u2074'), /5/g, '\u2075'), /6/g, '\u2076'), ",
  "/7/g, '\u2077'), /8/g, '\u2078'), /9/g, '\u2079')"
)

.audit_bf_log_y_scale_and_axis <- function(y_lo, y_hi, y_title, is_log = FALSE) {
  if (isTRUE(is_log)) {
    lo_raw <- if (is.finite(y_lo)) as.numeric(y_lo) else 0.0
    hi_raw <- if (is.finite(y_hi)) as.numeric(y_hi) else 0.0
    pad <- max(0.5, 0.08 * (hi_raw - lo_raw))
    dom_lo <- lo_raw - pad
    dom_hi <- hi_raw + pad
    return(list(
      y_scale = jaspGraphsNg::vl_scale(type = "linear", domain = c(dom_lo, dom_hi), nice = FALSE),
      y_axis  = jaspGraphsNg::vl_axis(title = y_title),
      dom_lo  = dom_lo,
      dom_hi  = dom_hi
    ))
  }
  lo_pos <- if (is.finite(y_lo) && y_lo > 0.0) as.numeric(y_lo) else 1.0
  hi_pos <- if (is.finite(y_hi) && y_hi > 0.0) as.numeric(y_hi) else 1.0
  if (hi_pos < lo_pos) { tmp <- lo_pos; lo_pos <- hi_pos; hi_pos <- tmp }
  exp_lo <- as.integer(floor(log10(max(lo_pos, 1e-300))))
  exp_hi <- as.integer(ceiling(log10(max(hi_pos, 1e-300))))
  if (exp_hi <= exp_lo) exp_hi <- exp_lo + 1L
  n_dec <- exp_hi - exp_lo
  step <- if (n_dec <= 5L) 1L else if (n_dec <= 12L) 2L else as.integer(ceiling(n_dec / 6))
  e_start <- as.integer(floor(exp_lo / step) * step)
  e_end   <- as.integer(ceiling(exp_hi / step) * step)
  tick_exps <- seq.int(e_start, e_end, by = step)
  tick_exps <- tick_exps[tick_exps >= -308L & tick_exps <= 308L]
  if (length(tick_exps) == 0L) tick_exps <- 0L
  tick_vals <- 10.0^tick_exps
  dom_lo <- min(lo_pos, 10.0^max(e_start, -308L))
  dom_hi <- max(hi_pos, 10.0^min(e_end, 308L))
  y_sc <- jaspGraphsNg::vl_scale(type = "log", domain = c(dom_lo, dom_hi), nice = FALSE)
  y_ax <- if (max(abs(e_start), abs(e_end)) >= 4L) {
    jaspGraphsNg::vl_axis(title = y_title, values = tick_vals, labelExpr = .AUDIT_LOG10_SUPERSCRIPT_EXPR)
  } else {
    jaspGraphsNg::vl_axis(title = y_title, values = tick_vals, format = "~g")
  }
  list(y_scale = y_sc, y_axis = y_ax, dom_lo = dom_lo, dom_hi = dom_hi)
}

# ---------------------------------------------------------------------------
# 1. Book Values Distribution Histogram + Summary Markers
# ---------------------------------------------------------------------------

.audit_binned_hist_layer <- function(vals, x_label, y_label = "Frequency",
                                     min_bins = 5L, max_bins = 20L,
                                     opacity = 0.72, num_fmt = ",.2f") {
  if (length(vals) < 1L || (max(vals) - min(vals)) <= 1e-12) {
    v0 <- if (length(vals) >= 1L) vals[1L] else 0.0
    hist_df <- data.frame(bin_start = v0 - 0.5, bin_end = v0 + 0.5, count = as.numeric(length(vals)))
  } else {
    n_bins <- min(as.integer(max_bins), max(as.integer(min_bins), as.integer(sqrt(length(vals)))))
    edges <- jaspGraphsNg::jg_histogram_bin_edges(
      vals, bin_width_type = "manual", manual_bins = n_bins, use_pretty = FALSE
    )$edges
    if (length(edges) < 2L || edges[length(edges)] <= edges[1L]) {
      edges <- c(vals[1L] - 0.5, vals[1L] + 0.5)
    }
    h <- graphics::hist(vals, breaks = edges, plot = FALSE, right = TRUE, include.lowest = TRUE)
    hist_df <- data.frame(
      bin_start = as.numeric(edges[-length(edges)]),
      bin_end   = as.numeric(edges[-1L]),
      count     = as.numeric(h$counts)
    )
  }
  bars <- jaspGraphsNg::vl_chart(hist_df) |>
    jaspGraphsNg::vl_mark_bar(opacity = opacity, color = "#94A3B8", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("bin_start", bin = list(binned = TRUE), title = x_label),
      x2      = jaspGraphsNg::vl_field("bin_end"),
      y       = jaspGraphsNg::vl_q("count", title = y_label),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("bin_start:Q", title = "From", format = num_fmt),
        jaspGraphsNg::vl_tooltip("bin_end:Q", title = "To", format = num_fmt),
        jaspGraphsNg::vl_tooltip("count:Q", title = y_label, format = ",.0f")
      )
    )
  list(bars = bars, df = hist_df)
}

.audit_labeled_hbar <- function(df, y_col, x_col, txt_col, y_order, colors,
                                y_title, x_title, tooltip_list, width, height,
                                x_pad_mult = 1.25) {
  x_vals <- as.numeric(df[[x_col]])
  x_max <- max(x_vals[is.finite(x_vals)], 0.0, na.rm = TRUE)
  if (!is.finite(x_max) || x_max <= 0.0) x_max <- 1.0
  x_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, x_max * as.numeric(x_pad_mult)), nice = TRUE)

  y_ax <- jaspGraphsNg::vl_axis(labelLimit = 240L)
  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y       = jaspGraphsNg::vl_n(y_col, sort = y_order, title = y_title, axis = y_ax),
      x       = jaspGraphsNg::vl_q(x_col, title = x_title, scale = x_sc),
      color   = jaspGraphsNg::vl_n(
        y_col,
        scale  = jaspGraphsNg::jg_discrete_color_scale(df[[y_col]], custom_colors = colors),
        legend = NULL
      ),
      tooltip = tooltip_list
    )
  lbls <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_text(align = "left", dx = 5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y    = jaspGraphsNg::vl_n(y_col, sort = y_order, title = y_title, axis = y_ax),
      x    = jaspGraphsNg::vl_q(x_col, title = x_title, scale = x_sc),
      text = jaspGraphsNg::vl_text(txt_col)
    )
  jaspGraphsNg::vl_layer(bars, lbls) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

.plot_book_distribution <- function(values, mean_val, sd_val, quartiles,
                                    value_label = "Book value") {
  vals <- as.numeric(values)
  vals <- vals[is.finite(vals)]
  if (length(vals) < 1L) return(NULL)

  hist_obj <- .audit_binned_hist_layer(vals, x_label = value_label, y_label = "Frequency",
                                       min_bins = 5L, max_bins = 20L, opacity = 0.72, num_fmt = ",.2f")
  hist_df <- hist_obj$df
  max_count <- max(1.0, max(hist_df$count, na.rm = TRUE))

  # Round 5-step enclosing x-ticks (e.g. 0, 5000, 10000, 15000, 20000); anchor at 0 when
  # observed book values are non-negative so negative Mean-SD does not skew ticks off 0.
  non_neg <- length(vals) > 0L && min(vals, na.rm = TRUE) >= 0.0
  x_lo_cand <- if (non_neg) 0.0 else min(c(hist_df$bin_start, mean_val - sd_val), na.rm = TRUE)
  x_hi_cand <- max(c(hist_df$bin_end, mean_val + sd_val, quartiles[3L]), na.rm = TRUE)
  x_brks <- as.numeric(pretty(c(x_lo_cand, x_hi_cand), n = 5L))
  if (length(x_brks) < 2L) x_brks <- c(x_lo_cand, max(x_hi_cand, x_lo_cand + 1.0))
  x_dom_lo <- min(x_lo_cand, min(x_brks))
  x_dom_hi <- max(x_hi_cand, max(x_brks))
  x_sc <- jaspGraphsNg::vl_scale(domain = c(x_dom_lo, x_dom_hi), zero = FALSE, nice = FALSE)
  x_ax <- jaspGraphsNg::vl_axis(title = value_label, values = x_brks, labelFlush = TRUE)
  y_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, max_count * 1.08), nice = TRUE)

  bars <- jaspGraphsNg::vl_chart(hist_df) |>
    jaspGraphsNg::vl_mark_bar(opacity = 0.72, color = "#94A3B8", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("bin_start", bin = list(binned = TRUE), scale = x_sc, axis = x_ax),
      x2      = jaspGraphsNg::vl_field("bin_end"),
      y       = jaspGraphsNg::vl_q("count", title = "Frequency", scale = y_sc),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("bin_start:Q", title = "From", format = ",.2f"),
        jaspGraphsNg::vl_tooltip("bin_end:Q", title = "To", format = ",.2f"),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Frequency", format = ",.0f")
      )
    )

  # Lift markers cleanly above y=0 (never half-clipped) and draw red Mean last & slightly
  # above orange Quartile dots so Mean is never occluded.
  y_base <- 0.03 * max_count
  y_mean <- 0.058 * max_count
  m_rows <- data.frame(
    x    = c(quartiles[1L], quartiles[2L], quartiles[3L], mean_val - sd_val, mean_val + sd_val, mean_val),
    y    = c(y_base, y_base, y_base, y_base, y_base, y_mean),
    stat = c("Quartile", "Quartile", "Quartile", "Mean \u00b1 SD", "Mean \u00b1 SD", "Mean"),
    stringsAsFactors = FALSE
  )
  m_rows <- m_rows[is.finite(m_rows$x) & m_rows$x >= (x_dom_lo - 1e-12) & m_rows$x <= (x_dom_hi + 1e-12), , drop = FALSE]
  stat_order  <- c("Mean", "Mean \u00b1 SD", "Quartile")
  stat_colors <- c("#DC2626", "#2563EB", "#F59E0B")

  pts <- jaspGraphsNg::vl_chart(m_rows) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 95, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("x", scale = x_sc, axis = x_ax),
      y       = jaspGraphsNg::vl_q("y", title = "Frequency", scale = y_sc),
      color   = jaspGraphsNg::vl_n(
        "stat", title = "Summary", sort = stat_order,
        scale  = jaspGraphsNg::jg_discrete_color_scale(stat_order, custom_colors = stat_colors),
        legend = jaspGraphsNg::vl_legend(title = "Summary")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("stat:N", title = "Statistic"),
        jaspGraphsNg::vl_tooltip("x:Q", title = value_label, format = ",.2f")
      )
    )

  jaspGraphsNg::vl_layer(bars, pts) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 480L, height = 300L)
}

# ---------------------------------------------------------------------------
# 2. Planning Sample Size Comparison Plots
# ---------------------------------------------------------------------------

.plot_sample_size_distributions <- function(names_vec, sample_sizes, expected_errors) {
  n_items <- length(names_vec)
  if (n_items < 1L) return(NULL)

  nv <- as.numeric(sample_sizes)
  kv <- pmax(0.0, pmin(nv, as.numeric(expected_errors)))
  seg_order  <- c("Expected errors", "Expected error-free")
  seg_colors <- c("#EF4444", "#22C55E")
  df <- data.frame(
    dist    = rep(names_vec, each = 2L),
    segment = rep(seg_order, times = n_items),
    start   = as.numeric(rbind(rep(0.0, n_items), kv)),
    end     = as.numeric(rbind(kv, nv)),
    stringsAsFactors = FALSE
  )

  x_max <- max(nv[is.finite(nv)], 1.0, na.rm = TRUE)
  x_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, x_max * 1.18), nice = TRUE)

  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y       = jaspGraphsNg::vl_n("dist", sort = names_vec, title = NULL),
      x       = jaspGraphsNg::vl_q("start", title = "Minimum sample size", scale = x_sc),
      x2      = jaspGraphsNg::vl_field("end"),
      color   = jaspGraphsNg::vl_n(
        "segment", title = "Composition", sort = seg_order,
        scale  = jaspGraphsNg::jg_discrete_color_scale(seg_order, custom_colors = seg_colors),
        legend = jaspGraphsNg::vl_legend(title = "Composition")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("dist:N", title = "Distribution"),
        jaspGraphsNg::vl_tooltip("segment:N", title = "Segment"),
        jaspGraphsNg::vl_tooltip("end:Q", title = "Value", format = ",.2f")
      )
    )

  lbl_df <- data.frame(
    dist = names_vec, n = nv, txt = as.character(as.integer(round(nv))),
    stringsAsFactors = FALSE
  )
  lbls <- jaspGraphsNg::vl_chart(lbl_df) |>
    jaspGraphsNg::vl_mark_text(align = "left", dx = 5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y    = jaspGraphsNg::vl_n("dist", sort = names_vec, title = NULL),
      x    = jaspGraphsNg::vl_q("n", title = "Minimum sample size", scale = x_sc),
      text = jaspGraphsNg::vl_text("txt")
    )

  jaspGraphsNg::vl_layer(bars, lbls) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 480L, height = 220L)
}

.plot_sample_size_errors <- function(error_counts, sample_sizes) {
  labels <- as.character(error_counts)
  df <- data.frame(
    errors = labels,
    n      = as.numeric(sample_sizes),
    txt    = paste0("n = ", as.integer(round(sample_sizes))),
    stringsAsFactors = FALSE
  )
  .audit_labeled_hbar(
    df = df, y_col = "errors", x_col = "n", txt_col = "txt",
    y_order = labels, colors = c("#22C55E", "#F59E0B", "#EA580C", "#EF4444")[seq_along(labels)],
    y_title = "Expected errors", x_title = "Minimum sample size",
    tooltip_list = list(
      jaspGraphsNg::vl_tooltip("errors:N", title = "Expected errors"),
      jaspGraphsNg::vl_tooltip("n:Q", title = "Minimum sample size", format = ",.0f")
    ),
    width = 420L, height = 220L
  )
}

# ---------------------------------------------------------------------------
# 3. Classical Presumed Error Distribution PMF
# ---------------------------------------------------------------------------

.plot_classical_error_dist <- function(likelihood, n, x_expected, materiality, N_units = 0) {
  n_int <- max(1L, as.integer(round(n)))
  k_tol <- as.integer(floor(as.numeric(x_expected) + 1e-12))
  mat <- if (is.null(materiality) || !is.finite(materiality) || materiality <= 0) 0.05 else as.numeric(materiality)
  lam <- max(1e-6, n_int * mat)
  k_max <- max(k_tol + 6L, as.integer(ceiling(lam + 4.0 * sqrt(lam) + 3.0)))
  if (likelihood %in% c("binomial", "hypergeometric")) k_max <- min(k_max, n_int)
  ks <- seq.int(0L, max(1L, k_max))
  pmf <- if (identical(likelihood, "poisson")) {
    stats::dpois(ks, lambda = lam)
  } else if (identical(likelihood, "binomial")) {
    stats::dbinom(ks, size = n_int, prob = min(1.0, max(0.0, mat)))
  } else {
    N_int <- max(n_int, as.integer(ceiling(as.numeric(N_units))))
    K_M   <- min(N_int, max(1L, as.integer(ceiling(N_int * mat))))
    stats::dhyper(ks, m = K_M, n = N_int - K_M, k = n_int)
  }
  pmf[!is.finite(pmf)] <- 0.0
  reg_order  <- c("Tolerable (\u2264 x)", "Intolerable (> x)")
  reg_colors <- c("#EF4444", "#94A3B8")
  df <- data.frame(k = ks, prob = pmf, region = ifelse(ks <= k_tol, reg_order[1L], reg_order[2L]),
                   stringsAsFactors = FALSE)

  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_o("k", title = "Number of misstatements (k)"),
      y       = jaspGraphsNg::vl_q("prob", title = "Probability"),
      color   = jaspGraphsNg::vl_n(
        "region", title = "Region", sort = reg_order,
        scale  = jaspGraphsNg::jg_discrete_color_scale(reg_order, custom_colors = reg_colors),
        legend = jaspGraphsNg::vl_legend(title = "Region")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("k:O", title = "Misstatements"),
        jaspGraphsNg::vl_tooltip("prob:Q", title = "Probability", format = ".4f"),
        jaspGraphsNg::vl_tooltip("region:N", title = "Region")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 460L, height = 300L)
}

# ---------------------------------------------------------------------------
# 4. Bayesian Prior & Posterior Distribution Plot
# ---------------------------------------------------------------------------

.audit_hypothesis_meta <- function(alternative) {
  alt_s <- tolower(trimws(as.character(alternative %||% "less")[1L]))
  if (identical(alt_s, "less")) {
    return(list(h1 = "H\u208b", h0 = "H\u208a", bf = "BF\u208b\u208a", bf_inv = "BF\u208a\u208b", two_sided = FALSE))
  }
  if (identical(alt_s, "greater")) {
    return(list(h1 = "H\u208a", h0 = "H\u208b", bf = "BF\u208a\u208b", bf_inv = "BF\u208b\u208a", two_sided = FALSE))
  }
  list(h1 = "H\u2081", h0 = "H\u2080", bf = "BF\u2081\u2080", bf_inv = "BF\u2080\u2081", two_sided = TRUE)
}

.audit_jeffreys_label <- function(bf10, h1_lbl, h0_lbl) {
  if (bf10 == 1.0) return("No evidence")
  if (bf10 == 0.0) return(paste("Extreme for", h0_lbl))
  mag <- if (bf10 > 1.0) bf10 else (1.0 / bf10)
  target <- if (bf10 > 1.0) h1_lbl else h0_lbl
  strength <- if (mag < 3.0) {
    "Anecdotal"
  } else if (mag < 10.0) {
    "Moderate"
  } else if (mag < 30.0) {
    "Strong"
  } else if (mag < 100.0) {
    "Very strong"
  } else {
    "Extreme"
  }
  paste(strength, "for", target)
}

.build_audit_prior_posterior_info <- function(grid, pr_y, po_y, bf10, point_est, stat_label,
                                              ci_lo, ci_hi, ci_level, alternative,
                                              materiality, x_upper,
                                              width = 480L, height = 300L) {
  hm <- .audit_hypothesis_meta(alternative)
  param_lbl <- "Population misstatement (\u03b8)"

  n_g <- length(grid)
  curves_df <- data.frame(
    x       = c(grid, grid),
    density = c(pr_y, po_y),
    curve   = c(rep("Prior", n_g), rep("Posterior", n_g)),
    stringsAsFactors = FALSE
  )
  max_y <- max(c(pr_y, po_y, 1e-9), na.rm = TRUE)
  y_top <- max_y * 1.22
  x_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, as.numeric(x_upper)), nice = (x_upper > 1.0))
  y_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, y_top))

  curve_order <- c("Posterior", "Prior")
  dash_range <- I(list(I(list(1, 0)), I(list(6, 4))))
  lines_layer <- jaspGraphsNg::vl_chart(curves_df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x          = jaspGraphsNg::vl_q("x", title = param_lbl, scale = x_sc),
      y          = jaspGraphsNg::vl_q("density", title = "Density", scale = y_sc),
      strokeDash = jaspGraphsNg::vl_n("curve", title = NULL, sort = curve_order,
                                      scale = jaspGraphsNg::vl_scale(domain = curve_order, range = dash_range)),
      color      = jaspGraphsNg::vl_n("curve", title = NULL, sort = curve_order),
      tooltip    = list(
        jaspGraphsNg::vl_tooltip("curve:N", title = "Distribution"),
        jaspGraphsNg::vl_tooltip("x:Q", format = ".3f", title = param_lbl),
        jaspGraphsNg::vl_tooltip("density:Q", format = ".4f", title = "Density")
      )
    )
  layers <- list(lines_layer)

  if (isTRUE(hm$two_sided) && !is.null(materiality) && is.finite(materiality) && materiality > 0) {
    null_pt <- as.numeric(materiality)
    p0 <- stats::approx(grid, pr_y, xout = null_pt, rule = 2)$y
    q0 <- stats::approx(grid, po_y, xout = null_pt, rule = 2)$y
    if (is.finite(p0) && is.finite(q0)) {
      null_lbl <- sprintf("%g", null_pt)
      sd_df <- data.frame(
        x       = c(null_pt, null_pt),
        density = c(p0, q0),
        point   = c(paste("Prior at", null_lbl), paste("Posterior at", null_lbl)),
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(sd_df) |>
        jaspGraphsNg::vl_mark_point(size = 75, filled = TRUE, strokeWidth = 1.5, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x     = jaspGraphsNg::vl_q("x", title = param_lbl, scale = x_sc),
          y     = jaspGraphsNg::vl_q("density", title = "Density", scale = y_sc),
          shape = jaspGraphsNg::vl_n("point", legend = NULL),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("point:N", title = "Savage\u2013Dickey"),
            jaspGraphsNg::vl_tooltip("density:Q", format = ".4f", title = "Density")
          )
        )
    }
  }

  bar_y <- max_y * 1.12
  ci_pct <- as.integer(round(ci_level * 100))
  ci_df <- data.frame(lo = as.numeric(ci_lo), hi = as.numeric(ci_hi), y = bar_y)
  layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(ci_df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 2.0, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x  = jaspGraphsNg::vl_q("lo", title = param_lbl, scale = x_sc),
      x2 = jaspGraphsNg::vl_field("hi"),
      y  = jaspGraphsNg::vl_q("y", title = "Density", scale = y_sc)
    )
  ticks_df <- data.frame(
    x     = c(as.numeric(ci_lo), as.numeric(ci_hi)),
    y     = c(bar_y, bar_y),
    label = c(sprintf("%d%% CI Lower", ci_pct), sprintf("%d%% CI Upper", ci_pct)),
    stringsAsFactors = FALSE
  )
  layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(ticks_df) |>
    jaspGraphsNg::vl_mark_tick(thickness = 2.0, size = 10, orient = "vertical", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = param_lbl, scale = x_sc),
      y = jaspGraphsNg::vl_q("y", title = "Density", scale = y_sc),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("label:N"),
        jaspGraphsNg::vl_tooltip("x:Q", format = ".3f", title = "Value")
      )
    )
  if (!is.null(point_est) && is.finite(point_est)) {
    pt_df <- data.frame(x = as.numeric(point_est), y = bar_y, label = paste("Posterior", stat_label), stringsAsFactors = FALSE)
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(pt_df) |>
      jaspGraphsNg::vl_mark_point(filled = TRUE, size = 65, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("x", title = param_lbl, scale = x_sc),
        y = jaspGraphsNg::vl_q("y", title = "Density", scale = y_sc),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("label:N"),
          jaspGraphsNg::vl_tooltip("x:Q", format = ".3f", title = stat_label)
        )
      )
  }

  main_chart <- jaspGraphsNg::vl_layer(layers) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))

  lines_text <- c(
    sprintf("%s = %s  (%s)", hm$bf, jaspGraphsNg::jg_format_bf_text(bf10, "BF10"),
            .audit_jeffreys_label(bf10, hm$h1, hm$h0)),
    sprintf("%s = %s", hm$bf_inv, jaspGraphsNg::jg_format_bf_text(bf10, "BF01"))
  )
  if (!is.null(point_est) && is.finite(point_est)) {
    # Exact decimal half-to-even rounding to 3 decimals (matches Classic jfa: 0.0125 -> 0.012)
    sc3 <- round(as.numeric(point_est) * 1000.0, 9L)
    fl3 <- floor(sc3)
    pt_disp <- (if (abs((sc3 - fl3) - 0.5) < 1e-9) {
      if ((fl3 %% 2) == 0) fl3 else (fl3 + 1.0)
    } else {
      round(sc3)
    }) / 1000.0
    lines_text <- c(lines_text, sprintf("%s = %.3f, %d%% CI: [%.3f, %.3f]",
                                        stat_label, pt_disp, ci_pct, as.numeric(ci_lo), as.numeric(ci_hi)))
  } else {
    lines_text <- c(lines_text, sprintf("%d%% CI: [%.3f, %.3f]", ci_pct, as.numeric(ci_lo), as.numeric(ci_hi)))
  }

  text_df <- data.frame(line = lines_text, row = seq.int(0L, length.out = length(lines_text)), stringsAsFactors = FALSE)
  summary_panel <- jaspGraphsNg::vl_chart(text_df) |>
    jaspGraphsNg::vl_mark_text(align = "left", baseline = "middle", fontSize = 11) |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_value(6),
      y    = jaspGraphsNg::vl_o("row", axis = NULL),
      text = jaspGraphsNg::vl_text("line")
    ) |>
    jaspGraphsNg::vl_properties(width = max(180L, as.integer(width) - 190L), height = max(64L, length(lines_text) * 18L))

  probs <- jaspGraphsNg::jg_bf_posterior_probs(bf10)
  hyp_order <- c(paste("data |", hm$h1), paste("data |", hm$h0))
  pizza_df <- data.frame(hypothesis = hyp_order, prob = probs, order = c(0L, 1L), stringsAsFactors = FALSE)
  pizza_panel <- jaspGraphsNg::vl_chart(pizza_df) |>
    jaspGraphsNg::vl_mark_arc(outerRadius = 33L, strokeWidth = 0L) |>
    jaspGraphsNg::vl_encode(
      theta = jaspGraphsNg::vl_q("prob", stack = TRUE),
      order = jaspGraphsNg::vl_q("order"),
      color = jaspGraphsNg::vl_n("hypothesis", title = NULL, sort = hyp_order,
                                 legend = jaspGraphsNg::vl_legend(orient = "right", labelFontSize = 10, symbolSize = 60)),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("hypothesis:N", title = "Evidence"),
        jaspGraphsNg::vl_tooltip("prob:Q", format = ".1%", title = "P(H | data)")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 76L, height = 76L)

  header <- jaspGraphsNg::vl_hconcat(summary_panel, pizza_panel, spacing = 12L) |>
    jaspGraphsNg::vl_resolve_scale(color = "independent")
  jaspGraphsNg::vl_vconcat(header, main_chart, spacing = 6L) |>
    jaspGraphsNg::vl_resolve_scale(color = "independent", shape = "independent", strokeDash = "independent")
}

.plot_audit_prior_posterior <- function(prior_obj, posterior_obj = NULL,
                                        materiality = NULL, conf_level = 0.95,
                                        alternative = "less",
                                        show_posterior = TRUE,
                                        show_info = FALSE,
                                        N_units = NULL) {
  if (is.null(prior_obj) || is.null(prior_obj$description)) return(NULL)
  p_desc    <- prior_obj$description
  post_desc <- if (!is.null(posterior_obj) && isTRUE(show_posterior)) posterior_obj$description else NULL
  dens_type <- as.character(p_desc$density %||% "beta")[1L]

  # Discrete Beta-Binomial case
  if (identical(dens_type, "beta-binomial")) {
    N_pr <- max(1L, as.integer(round(prior_obj$N.units %||% N_units %||% 100L)))
    a0 <- as.numeric(p_desc$alpha); b0 <- as.numeric(p_desc$beta)
    mat_val <- if (!is.null(materiality) && is.finite(materiality) && materiality > 0) materiality else 0.25
    k_max <- min(N_pr, max(15L, as.integer(ceiling(mat_val * N_pr * 2.5))))
    if (!is.null(post_desc) && !identical(post_desc$density, "MCMC")) {
      ub_po <- suppressWarnings(as.numeric(posterior_obj$statistics$ub))
      if (is.finite(ub_po)) {
        k_max <- min(N_pr, max(k_max, as.integer(ceiling(ub_po * N_pr * 1.5)) + 5L))
      }
    }
    ks <- seq.int(0L, k_max, by = max(1L, as.integer(k_max %/% 60L)))
    pr_pmf <- extraDistr::dbbinom(ks, size = N_pr, alpha = a0, beta = b0)
    pr_pmf[!is.finite(pr_pmf)] <- 0.0

    if (is.null(post_desc) || identical(post_desc$density, "MCMC")) {
      return(jaspGraphsNg::jg_distribution_plot(
        x = ks, y = pr_pmf, type = "discrete", curve_label = "Prior",
        x_label = "Population misstatements (K)", y_label = "Probability",
        width = 480L, height = 320L
      ))
    }

    n_seen <- as.integer(round(post_desc$n %||% 0L))
    x_seen <- as.integer(round(post_desc$x %||% 0L))
    N_rem  <- max(1L, N_pr - n_seen)
    po_pmf <- ifelse(
      ks >= x_seen & (ks - x_seen) <= N_rem,
      extraDistr::dbbinom(pmax(0L, ks - x_seen), size = N_rem,
                          alpha = as.numeric(post_desc$alpha), beta = as.numeric(post_desc$beta)),
      0.0
    )
    po_pmf[!is.finite(po_pmf)] <- 0.0
    df_bb <- rbind(
      data.frame(k = ks, prob = pr_pmf, dist = "Prior",     stringsAsFactors = FALSE),
      data.frame(k = ks, prob = po_pmf, dist = "Posterior", stringsAsFactors = FALSE)
    )
    mat_v <- if (!is.null(materiality) && is.finite(materiality) && materiality > 0) {
      c(Materiality = as.numeric(ceiling(materiality * N_pr)))
    } else {
      NULL
    }
    return(jaspGraphsNg::jg_curve_with_bands(
      df = df_bb, x = "k", y = "prob", group = "dist", vlines = mat_v,
      x_label = "Population misstatements (K)", y_label = "Probability",
      group_label = "Distribution", group_order = c("Prior", "Posterior"),
      width = 480L, height = 320L, show_legend = TRUE
    ))
  }

  # Continuous density: Beta, Gamma, or MCMC — match Classic jfa [0, 1] x-range
  x_upper <- 1.0
  if (identical(dens_type, "gamma")) {
    ub_chk <- if (!is.null(posterior_obj) && isTRUE(show_posterior)) {
      suppressWarnings(as.numeric(posterior_obj$statistics$ub))
    } else {
      suppressWarnings(as.numeric(prior_obj$statistics$ub))
    }
    if (is.finite(ub_chk) && ub_chk > 1.0) {
      x_upper <- min(5.0, ub_chk * 1.2)
    }
  }

  grid <- sort(unique(c(
    seq(1e-5, min(0.25, x_upper), length.out = 260L),
    seq(1e-5, x_upper, length.out = 280L)
  )))
  a0 <- as.numeric(p_desc$alpha); b0 <- as.numeric(p_desc$beta)
  pr_y <- if (b0 <= 0) {
    rep(0.0, length(grid))
  } else if (identical(dens_type, "gamma")) {
    stats::dgamma(grid, shape = a0, rate = b0)
  } else {
    stats::dbeta(grid, shape1 = a0, shape2 = b0)
  }
  pr_y[!is.finite(pr_y)] <- 0.0

  po_y <- NULL
  if (!is.null(post_desc)) {
    if (identical(post_desc$density, "MCMC")) {
      if (!is.null(posterior_obj$fitted.density) &&
          is.numeric(posterior_obj$fitted.density$x) &&
          is.numeric(posterior_obj$fitted.density$y)) {
        po_y <- stats::approx(posterior_obj$fitted.density$x, posterior_obj$fitted.density$y,
                              xout = grid, rule = 2)$y
      } else if (!is.null(posterior_obj$samples) && length(posterior_obj$samples) > 5L) {
        s_vec <- tryCatch(
          as.numeric(jaspBayesNg::jb_extract_draws_array(posterior_obj$samples)),
          error = function(e) as.numeric(posterior_obj$samples)
        )
        s_vec <- s_vec[is.finite(s_vec)]
        if (length(s_vec) > 5L && isTRUE(jaspStatsNg::js_safe_std(s_vec) > 1e-12)) {
          kde <- jaspGraphsNg::jg_gaussian_kde(s_vec, n_grid = 256L)
          po_y <- stats::approx(kde$x, kde$y, xout = grid, rule = 2)$y
        } else {
          po_y <- rep(0.0, length(grid))
        }
      } else {
        po_y <- rep(0.0, length(grid))
      }
    } else if (identical(post_desc$density, "gamma")) {
      po_y <- stats::dgamma(grid, shape = as.numeric(post_desc$alpha), rate = as.numeric(post_desc$beta))
    } else {
      po_y <- stats::dbeta(grid, shape1 = as.numeric(post_desc$alpha), shape2 = as.numeric(post_desc$beta))
    }
    po_y[!is.finite(po_y)] <- 0.0
  }

  param_lbl <- "Population misstatement (\u03b8)"
  if (is.null(po_y)) {
    return(jaspGraphsNg::jg_distribution_plot(
      x = grid, y = pr_y, type = "continuous", curve_label = "Prior",
      x_label = param_lbl, y_label = "Density", width = 480L, height = 320L
    ))
  }

  bf10   <- suppressWarnings(as.numeric(posterior_obj$hypotheses$bf.h1 %||% NA_real_))
  st     <- posterior_obj$statistics
  mode_v <- suppressWarnings(as.numeric(st$mode %||% NA_real_))
  med_v  <- suppressWarnings(as.numeric(st$median %||% NA_real_))
  if (length(mode_v) == 1L && is.finite(mode_v)) {
    point_est  <- mode_v
    stat_label <- "Mode"
  } else if (length(med_v) == 1L && is.finite(med_v)) {
    point_est  <- med_v
    stat_label <- "Median"
  } else {
    point_est  <- NULL
    stat_label <- "Mode"
  }
  ci_lo <- suppressWarnings(as.numeric(st$lb %||% 0.0))
  ci_hi <- suppressWarnings(as.numeric(st$ub %||% NA_real_))

  if (isTRUE(show_info) && is.finite(bf10) && bf10 > 0 && is.finite(ci_hi)) {
    return(.build_audit_prior_posterior_info(
      grid = grid, pr_y = pr_y, po_y = po_y, bf10 = bf10,
      point_est = point_est, stat_label = stat_label,
      ci_lo = if (is.finite(ci_lo)) ci_lo else 0.0, ci_hi = ci_hi,
      ci_level = conf_level, alternative = alternative,
      materiality = materiality, x_upper = x_upper,
      width = 480L, height = 300L
    ))
  }

  jaspGraphsNg::jg_prior_and_posterior(
    x = grid, prior_density = pr_y, posterior_density = po_y,
    bf10 = NULL, parameter_label = param_lbl,
    show_pizza = FALSE, show_savage_dickey = FALSE, show_cri = FALSE,
    width = 480L, height = 320L
  )
}

# ---------------------------------------------------------------------------
# 5. Prior / Posterior Predictive Distribution
# ---------------------------------------------------------------------------

.plot_predictive_dist <- function(dist_obj, size, title_prefix = "Prior") {
  size_i <- as.integer(round(as.numeric(size)))
  if (!is.finite(size_i) || size_i <= 0L || is.null(dist_obj)) return(NULL)

  pmf_df <- tryCatch({
    if (size_i <= 500L && (inherits(dist_obj, "jfaPrior") || inherits(dist_obj, "jfaPosterior"))) {
      probs <- as.numeric(stats::predict(dist_obj, n = size_i))
      ks <- seq.int(0L, length(probs) - 1L)
      cs <- cumsum(ifelse(is.finite(probs), probs, 0.0))
      keep_max <- max(10L, min(length(ks), which(cs >= 0.999)[1L] %||% length(ks)))
      ks <- ks[seq_len(keep_max)]; probs <- probs[seq_len(keep_max)]
      if (length(ks) > 60L) {
        idx <- unique(round(seq(1, length(ks), length.out = 60L)))
        ks <- ks[idx]; probs <- probs[idx]
      }
      data.frame(k = ks, prob = ifelse(is.finite(probs), probs, 0.0))
    } else {
      desc <- dist_obj$description
      a <- as.numeric(desc$alpha); b <- as.numeric(desc$beta)
      lik <- as.character(dist_obj$likelihood %||% "binomial")[1L]
      if (identical(lik, "poisson")) {
        mean_k <- a * size_i / max(1e-9, b)
        sd_k   <- sqrt(max(1.0, mean_k * (1.0 + size_i / max(1e-9, b))))
        k_max  <- min(size_i, max(10L, as.integer(ceiling(mean_k + 4.0 * sd_k))))
        ks     <- seq.int(0L, k_max, by = max(1L, as.integer(k_max %/% 50L)))
        probs  <- stats::dnbinom(ks, size = a, prob = b / (b + size_i))
      } else {
        k_max <- min(size_i, max(10L, as.integer(ceiling(extraDistr::qbbinom(0.995, size = size_i, alpha = a, beta = b)))))
        ks    <- seq.int(0L, k_max, by = max(1L, as.integer(k_max %/% 50L)))
        probs <- extraDistr::dbbinom(ks, size = size_i, alpha = a, beta = b)
      }
      data.frame(k = ks, prob = ifelse(is.finite(probs), probs, 0.0))
    }
  }, error = function(e) NULL)

  if (is.null(pmf_df) || nrow(pmf_df) < 1L) return(NULL)
  y_lbl <- sprintf("%s predictive probability", title_prefix)
  jaspGraphsNg::jg_distribution_plot(
    x = pmf_df$k, y = pmf_df$prob, type = "discrete",
    curve_label = y_lbl,
    x_label = sprintf("Predicted misstatements (n = %d)", size_i),
    y_label = y_lbl, width = 480L, height = 300L
  )
}

# ---------------------------------------------------------------------------
# 6. Evaluation of Sampling Objectives Horizontal Bar Chart
# ---------------------------------------------------------------------------

.plot_evaluation_objectives <- function(mle, ub, precision,
                                        materiality = NULL,
                                        min_precision = NULL,
                                        overall_materiality = NULL,
                                        display = "number",
                                        N_units = 1.0) {
  is_amount <- identical(display, "amount") && is.finite(N_units) && N_units > 0
  scale_f   <- if (is_amount) as.numeric(N_units) else 1.0

  target_mat  <- if (!is.null(overall_materiality) && is.finite(overall_materiality)) overall_materiality else materiality
  bound_color <- if (!is.null(target_mat) && is.finite(target_mat)) (if (ub < target_mat) "#10B981" else "#EF4444") else "#0284C7"
  prec_color  <- if (!is.null(min_precision) && is.finite(min_precision)) (if (precision <= min_precision) "#10B981" else "#EF4444") else "#0284C7"

  labels <- c("Most likely error", "Upper bound")
  vals   <- c(mle * scale_f, ub * scale_f)
  colors <- c("#0284C7", bound_color)

  if (!is.null(materiality) && is.finite(materiality)) {
    labels <- c(labels, "Performance materiality"); vals <- c(vals, materiality * scale_f); colors <- c(colors, "#F59E0B")
  }
  if (!is.null(overall_materiality) && is.finite(overall_materiality)) {
    labels <- c(labels, "Overall materiality"); vals <- c(vals, overall_materiality * scale_f); colors <- c(colors, "#D97706")
  }
  if (!is.null(min_precision) && is.finite(min_precision)) {
    labels <- c(labels, "Obtained precision", "Minimum precision")
    vals   <- c(vals, precision * scale_f, min_precision * scale_f)
    colors <- c(colors, prec_color, "#F59E0B")
  }

  if (any(!is.finite(vals))) return(NULL)
  df <- data.frame(
    label = labels, value = vals,
    text  = if (is_amount) sprintf("%.0f", vals) else sprintf("%.2f%%", vals * 100),
    stringsAsFactors = FALSE
  )
  .audit_labeled_hbar(
    df = df, y_col = "label", x_col = "value", txt_col = "text",
    y_order = rev(labels), colors = colors,
    y_title = NULL, x_title = if (is_amount) "Monetary value" else "Misstatement proportion",
    tooltip_list = list(
      jaspGraphsNg::vl_tooltip("label:N", title = "Quantity"),
      jaspGraphsNg::vl_tooltip("text:N", title = "Value")
    ),
    width = 480L, height = max(200L, as.integer(42L * length(labels)))
  )
}

# ---------------------------------------------------------------------------
# 7. Estimates Interval Plot (Population + Optional Strata)
# ---------------------------------------------------------------------------

.plot_estimates <- function(labels, estimates, lowers, uppers, materiality = NULL) {
  ok <- is.finite(estimates) & is.finite(lowers) & is.finite(uppers)
  if (!any(ok)) return(NULL)
  lbls <- as.character(labels[ok])
  ests <- as.numeric(estimates[ok])
  los  <- as.numeric(lowers[ok])
  his  <- as.numeric(uppers[ok])

  has_mat <- !is.null(materiality) && is.finite(materiality) && materiality > 0
  all_vals <- c(ests, los, his, if (has_mat) as.numeric(materiality))
  max_v <- max(all_vals[is.finite(all_vals)], 1.0, na.rm = TRUE)
  if (max_v <= 1.0) {
    y_top   <- 1.0
    y_scale <- jaspGraphsNg::vl_scale(domain = c(0.0, 1.0), zero = TRUE, nice = FALSE)
    y_axis  <- jaspGraphsNg::vl_axis(title = "Misstatement", values = c(0.0, 0.2, 0.4, 0.6, 0.8, 1.0), format = ".1f")
  } else {
    y_brks <- jaspGraphsNg::jg_pretty_breaks(0.0, max_v * 1.05, n = 6L)
    y_brks <- y_brks[is.finite(y_brks) & y_brks >= 0.0]
    y_top  <- max(max_v * 1.05, if (length(y_brks) > 0L) max(y_brks) else max_v * 1.05)
    y_scale <- jaspGraphsNg::vl_scale(domain = c(0.0, y_top), zero = TRUE, nice = FALSE)
    y_axis  <- if (length(y_brks) >= 2L) {
      jaspGraphsNg::vl_axis(title = "Misstatement", values = as.numeric(y_brks))
    } else {
      jaspGraphsNg::vl_axis(title = "Misstatement")
    }
  }

  x_enc <- jaspGraphsNg::vl_n("label", sort = lbls, title = NULL, axis = jaspGraphsNg::vl_axis(labelAngle = 0L))
  df <- data.frame(label = lbls, est = ests, lo = los, hi = his, stringsAsFactors = FALSE)

  layers <- list()
  if (has_mat && as.numeric(materiality) < y_top) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(m = as.numeric(materiality))) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), strokeWidth = 1.4, color = "#DC2626", clip = TRUE) |>
      jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("m", scale = y_scale, axis = y_axis))
  }

  layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 1.8, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x  = x_enc,
      y  = jaspGraphsNg::vl_q("lo", scale = y_scale, axis = y_axis),
      y2 = jaspGraphsNg::vl_field("hi")
    )

  cap_df <- data.frame(label = c(lbls, lbls), y = c(los, his), stringsAsFactors = FALSE)
  layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(cap_df) |>
    jaspGraphsNg::vl_mark_tick(orient = "horizontal", thickness = 1.8, size = 24, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = x_enc,
      y = jaspGraphsNg::vl_q("y", scale = y_scale, axis = y_axis)
    )

  layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 80, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = x_enc,
      y = jaspGraphsNg::vl_q("est", scale = y_scale, axis = y_axis),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("label:N", title = "Group"),
        jaspGraphsNg::vl_tooltip("est:Q", title = "Estimate", format = ".4f"),
        jaspGraphsNg::vl_tooltip("lo:Q", title = "Lower", format = ".4f"),
        jaspGraphsNg::vl_tooltip("hi:Q", title = "Upper", format = ".4f")
      )
    )

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_properties(
      width  = max(360L, min(640L, as.integer(120L * length(lbls)))),
      height = 320L
    )
}

# ---------------------------------------------------------------------------
# 8. Book vs. Audit Values Scatter Plot (with `_row_id` brushing!)
# ---------------------------------------------------------------------------

.plot_book_audit_scatter <- function(book_values, audit_values,
                                     row_ids = NULL, item_ids = NULL,
                                     show_correlation = FALSE,
                                     show_ids = FALSE,
                                     book_label = "Book value",
                                     audit_label = "Audit value") {
  bv <- as.numeric(book_values); av <- as.numeric(audit_values)
  ok <- is.finite(bv) & is.finite(av)
  if (!any(ok)) return(NULL)
  bv <- bv[ok]; av <- av[ok]

  df <- data.frame(book = bv, audit = av,
                   status = ifelse(abs(bv - av) > 1e-12, "Misstated", "Correct"),
                   stringsAsFactors = FALSE)
  if (!is.null(item_ids) && length(item_ids) == length(ok)) df$item_id <- as.character(item_ids[ok])
  has_sel <- !is.null(row_ids) && length(row_ids) == length(ok)
  if (has_sel) df[["_row_id"]] <- as.integer(row_ids[ok])

  lo <- min(c(bv, av)); hi <- max(c(bv, av))
  if (hi <= lo) { lo <- lo - 1.0; hi <- hi + 1.0 }
  bx_ax <- jaspGraphsNg::vl_axis(title = book_label, tickCount = 5L)

  diag_layer <- jaspGraphsNg::vl_chart(data.frame(x = c(lo, hi), y = c(lo, hi))) |>
    jaspGraphsNg::vl_mark_line(strokeDash = c(5, 4), color = "#64748B", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", axis = bx_ax),
      y = jaspGraphsNg::vl_q("y", title = audit_label)
    )

  st_order  <- c("Correct", "Misstated")
  st_colors <- c("#64748B", "#DC2626")
  tt <- c(
    if ("item_id" %in% names(df)) list(jaspGraphsNg::vl_tooltip("item_id:N", title = "ID")),
    list(
      jaspGraphsNg::vl_tooltip("book:Q", title = book_label, format = ",.2f"),
      jaspGraphsNg::vl_tooltip("audit:Q", title = audit_label, format = ",.2f"),
      jaspGraphsNg::vl_tooltip("status:N", title = "Status")
    )
  )
  col_enc <- jaspGraphsNg::vl_n(
    "status", title = "Status", sort = st_order,
    scale  = jaspGraphsNg::jg_discrete_color_scale(st_order, custom_colors = st_colors),
    legend = jaspGraphsNg::vl_legend(title = "Status")
  )

  pts <- if (has_sel) {
    jaspGraphsNg::vl_chart(df) |>
      jaspGraphsNg::vl_mark_circle(size = 60, clip = TRUE) |>
      jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points()) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("book", axis = bx_ax),
        y = jaspGraphsNg::vl_q("audit", title = audit_label),
        color = col_enc, opacity = jaspGraphsNg::vl_cond("jasp_select", 0.9, 0.25), tooltip = tt
      )
  } else {
    jaspGraphsNg::vl_chart(df) |>
      jaspGraphsNg::vl_mark_circle(size = 60, opacity = 0.85, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("book", axis = bx_ax),
        y = jaspGraphsNg::vl_q("audit", title = audit_label),
        color = col_enc, tooltip = tt
      )
  }

  layers <- list(diag_layer, pts)
  if (isTRUE(show_correlation) && length(bv) >= 2L && isTRUE(jaspStatsNg::js_safe_std(bv) > 0)) {
    co <- stats::coef(stats::lm(av ~ bv))
    r_val <- jaspStatsNg::js_safe_cor(bv, av)
    if (!is.finite(r_val)) r_val <- 0.0
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(
      data.frame(x = c(lo, hi), y = as.numeric(co[1L] + co[2L] * c(lo, hi)))
    ) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 2, color = "#1D4ED8", clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("x", axis = bx_ax),
        y = jaspGraphsNg::vl_q("y", title = audit_label)
      )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(
      x = lo + 0.05 * (hi - lo), y = hi - 0.08 * (hi - lo),
      txt = sprintf("r = %.3f", r_val), stringsAsFactors = FALSE
    )) |>
      jaspGraphsNg::vl_mark_text(align = "left", fontSize = 13, fontWeight = "bold", clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("x", axis = bx_ax),
        y = jaspGraphsNg::vl_q("y", title = audit_label),
        text = jaspGraphsNg::vl_text("txt")
      )
  }

  if (isTRUE(show_ids) && ("item_id" %in% names(df))) {
    mis_df <- df[df$status == "Misstated", , drop = FALSE]
    if (nrow(mis_df) > 0L) {
      span <- max(1e-6, hi - lo)
      if (nrow(mis_df) > 10L) {
        ord_big <- order(-abs(mis_df$book - mis_df$audit))
        mis_df <- mis_df[ord_big[seq_len(10L)], , drop = FALSE]
      }
      mis_df <- mis_df[order(mis_df$audit, mis_df$book), , drop = FALSE]
      n_lbl <- nrow(mis_df)
      min_dy <- max(0.062 * span, min(0.095 * span, (0.76 * span) / max(1.0, n_lbl)))

      ly_vals <- numeric(n_lbl)
      for (ii in seq_len(n_lbl)) {
        y0 <- max(lo + 0.04 * span, mis_df$audit[ii])
        if (ii > 1L && y0 < ly_vals[ii - 1L] + min_dy) {
          y0 <- ly_vals[ii - 1L] + min_dy
        }
        ly_vals[ii] <- y0
      }
      y_cap <- hi - 0.05 * span
      if (n_lbl > 0L && ly_vals[n_lbl] > y_cap) {
        shift <- ly_vals[n_lbl] - y_cap
        ly_vals <- pmax(lo + 0.03 * span, ly_vals - shift)
      }

      is_left <- mis_df$book > (lo + 0.72 * span)
      lx_vals <- ifelse(
        is_left,
        pmax(lo + 0.16 * span, mis_df$book - 0.12 * span),
        pmin(hi - 0.18 * span, pmax(mis_df$book + 0.16 * span, ly_vals + 0.06 * span))
      )
      too_close <- (!is_left) & (lx_vals <= mis_df$book + 0.04 * span)
      lx_vals[too_close] <- pmin(hi - 0.18 * span, mis_df$book[too_close] + 0.14 * span)

      ldr_df <- data.frame(
        book = mis_df$book, audit = mis_df$audit,
        lx = lx_vals, ly = ly_vals, item_id = mis_df$item_id,
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(ldr_df) |>
        jaspGraphsNg::vl_mark_rule(strokeWidth = 0.9, opacity = 0.65, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x  = jaspGraphsNg::vl_q("book", axis = bx_ax),
          y  = jaspGraphsNg::vl_q("audit", title = audit_label),
          x2 = jaspGraphsNg::vl_field("lx"),
          y2 = jaspGraphsNg::vl_field("ly")
        )
      r_df <- ldr_df[!is_left, , drop = FALSE]
      if (nrow(r_df) > 0L) {
        layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(r_df) |>
          jaspGraphsNg::vl_mark_text(align = "left", dx = 3, baseline = "middle", fontSize = 10, clip = TRUE) |>
          jaspGraphsNg::vl_encode(
            x    = jaspGraphsNg::vl_q("lx", axis = bx_ax),
            y    = jaspGraphsNg::vl_q("ly", title = audit_label),
            text = jaspGraphsNg::vl_text("item_id")
          )
      }
      l_df <- ldr_df[is_left, , drop = FALSE]
      if (nrow(l_df) > 0L) {
        layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(l_df) |>
          jaspGraphsNg::vl_mark_text(align = "right", dx = -3, baseline = "middle", fontSize = 10, clip = TRUE) |>
          jaspGraphsNg::vl_encode(
            x    = jaspGraphsNg::vl_q("lx", axis = bx_ax),
            y    = jaspGraphsNg::vl_q("ly", title = audit_label),
            text = jaspGraphsNg::vl_text("item_id")
          )
      }
    }
  }

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 460L, height = 340L)
}

# ---------------------------------------------------------------------------
# 9. Sequential Bayes Factor Plot (Single-Series & Multi-Prior Series)
# ---------------------------------------------------------------------------

.audit_format_bf_compact <- function(val, is_log = FALSE) {
  if (!is.finite(val)) return(if (is.na(val)) "NaN" else if (val > 0) "\u221e" else "-\u221e")
  if (isTRUE(is_log)) return(sprintf("%.3f", val))
  if (val == 0.0) return("< 1e-300")
  if (val >= 1000.0 || val < 0.001) return(sprintf("%.2e", val))
  sprintf("%.3f", val)
}

.audit_jeffreys_right_margin_panel <- function(y_dom_lo, y_dom_hi, bft, height = 320L, width = 104L) {
  is_log  <- identical(bft, "LogBF10")
  top_lbl <- if (identical(bft, "BF01")) "H\u2080" else "H\u2081"
  bot_lbl <- if (identical(bft, "BF01")) "H\u2081" else "H\u2080"

  to_y <- function(bf_pos) if (is_log) log(bf_pos) else bf_pos
  to_px <- function(yv) {
    if (is_log) {
      span <- max(1e-9, y_dom_hi - y_dom_lo)
      as.numeric(height) * (y_dom_hi - yv) / span
    } else {
      lo_l <- log10(max(1e-300, y_dom_lo))
      hi_l <- log10(max(1e-300, y_dom_hi))
      span <- max(1e-9, hi_l - lo_l)
      as.numeric(height) * (hi_l - log10(max(1e-300, yv))) / span
    }
  }

  cutoffs_raw <- c(1 / 100, 1 / 30, 1 / 10, 1 / 3, 3, 10, 30, 100)
  cut_y <- vapply(cutoffs_raw, to_y, numeric(1L))
  cut_in <- cut_y[cut_y > y_dom_lo & cut_y < y_dom_hi]

  b_lo   <- c(100, 1e-300, 1, 1 / 3, 3, 1 / 10, 10, 1 / 30, 30, 1 / 100)
  b_hi   <- c(1e300, 1 / 100, 3, 1, 10, 1 / 3, 30, 1 / 10, 100, 1 / 30)
  b_lbl  <- c(
    sprintf("Extreme (%s)", top_lbl),     sprintf("Extreme (%s)", bot_lbl),
    sprintf("Anecdotal (%s)", top_lbl),   sprintf("Anecdotal (%s)", bot_lbl),
    sprintf("Moderate (%s)", top_lbl),    sprintf("Moderate (%s)", bot_lbl),
    sprintf("Strong (%s)", top_lbl),      sprintf("Strong (%s)", bot_lbl),
    sprintf("Very strong (%s)", top_lbl), sprintf("Very strong (%s)", bot_lbl)
  )
  b_prio <- c(0L, 0L, 1L, 1L, 2L, 2L, 3L, 3L, 4L, 4L)

  cand_prio <- integer(0); cand_px <- numeric(0); cand_y <- numeric(0); cand_txt <- character(0)
  for (i in seq_along(b_lo)) {
    ylo <- max(if (b_lo[i] > 1e-200) to_y(b_lo[i]) else y_dom_lo, y_dom_lo)
    yhi <- min(if (b_hi[i] < 1e200) to_y(b_hi[i]) else y_dom_hi, y_dom_hi)
    if (yhi <= ylo) next
    band_px <- abs(to_px(ylo) - to_px(yhi))
    if (band_px < 12.0) next
    ymid <- if (is_log) 0.5 * (ylo + yhi) else sqrt(ylo * yhi)
    cand_prio <- c(cand_prio, b_prio[i])
    cand_px   <- c(cand_px, to_px(ymid))
    cand_y    <- c(cand_y, ymid)
    cand_txt  <- c(cand_txt, b_lbl[i])
  }

  if (length(cand_y) == 0L) return(list(cut_in = cut_in, panel = NULL))
  ord <- order(cand_prio, cand_px)
  acc_px <- numeric(0); acc_y <- numeric(0); acc_txt <- character(0)
  for (idx in ord) {
    if (length(acc_px) == 0L || all(abs(cand_px[idx] - acc_px) >= 14.0)) {
      acc_px  <- c(acc_px, cand_px[idx])
      acc_y   <- c(acc_y, cand_y[idx])
      acc_txt <- c(acc_txt, cand_txt[idx])
    }
  }
  if (length(acc_y) == 0L) return(list(cut_in = cut_in, panel = NULL))

  y_sc <- if (is_log) {
    jaspGraphsNg::vl_scale(type = "linear", domain = c(y_dom_lo, y_dom_hi), nice = FALSE)
  } else {
    jaspGraphsNg::vl_scale(type = "log", domain = c(y_dom_lo, y_dom_hi), nice = FALSE)
  }

  ev_layers <- list()
  ref_val <- if (is_log) 0.0 else 1.0
  if (y_dom_lo <= ref_val && ref_val <= y_dom_hi) {
    ev_layers[[length(ev_layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(y = ref_val)) |>
      jaspGraphsNg::vl_mark_rule(opacity = 0.45, strokeWidth = 1.0, clip = TRUE) |>
      jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc))
  }
  if (length(cut_in) > 0L) {
    ev_layers[[length(ev_layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(y = cut_in)) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(3, 3), opacity = 0.25, strokeWidth = 0.9, clip = TRUE) |>
      jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc))
  }
  lbl_df <- data.frame(y = acc_y, evidence = acc_txt, stringsAsFactors = FALSE)
  ev_layers[[length(ev_layers) + 1L]] <- jaspGraphsNg::vl_chart(lbl_df) |>
    jaspGraphsNg::vl_mark_text(align = "left", baseline = "middle", fontSize = 9.5, opacity = 0.78, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_value(4),
      y    = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
      text = jaspGraphsNg::vl_text("evidence")
    )

  panel <- do.call(jaspGraphsNg::vl_layer, ev_layers) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
  list(cut_in = cut_in, panel = panel)
}

.plot_sequential_bf <- function(n_vals, bf_vals, bf_type = "BF10",
                                extra_series = NULL, hypothesis = "two-sided") {
  ns  <- as.integer(n_vals)
  bfs <- as.numeric(bf_vals)
  bft <- .audit_norm_bf_type(bf_type)
  is_log <- identical(bft, "LogBF10")
  has_extra <- !is.null(extra_series) && length(extra_series) > 0L
  ref_val <- if (is_log) 0.0 else 1.0
  y_title <- jaspBayesNg::jb_bf_header(bft)

  ok <- is.finite(bfs) & bfs > 0
  if (!has_extra) {
    # Single-series sequential BF chart: summary pizza header + collision-free right-margin Jeffreys panel
    # Uses clean H1/H0 and BF10/BF01 notation matching Classic jfa (avoids H- subscript-minus glyphs)
    ns_v <- if (any(ok)) ns[ok] else 0L
    bf_raw_v <- if (any(ok)) bfs[ok] else 1.0
    y_vals <- jaspBayesNg::jb_recode_bf(bf_raw_v, bf_type = bft)
    ok2 <- is.finite(y_vals) & (is_log | y_vals > 0)
    if (any(ok2)) {
      ns_v <- ns_v[ok2]; bf_raw_v <- bf_raw_v[ok2]; y_vals <- y_vals[ok2]
    } else {
      ns_v <- 0L; bf_raw_v <- 1.0; y_vals <- ref_val
    }
    df_s <- data.frame(n = ns_v, bf = y_vals, stringsAsFactors = FALSE)

    y_cfg <- if (is_log) {
      .audit_bf_log_y_scale_and_axis(min(c(y_vals, ref_val)), max(c(y_vals, ref_val)), y_title, is_log = TRUE)
    } else {
      pos_y <- c(y_vals[y_vals > 0], 1.0)
      .audit_bf_log_y_scale_and_axis(min(pos_y), max(pos_y), y_title, is_log = FALSE)
    }
    y_sc <- y_cfg$y_scale; y_ax <- y_cfg$y_axis
    y_dom_lo <- y_cfg$dom_lo; y_dom_hi <- y_cfg$dom_hi

    max_n_s <- max(as.numeric(ns_v), 1.0, na.rm = TRUE)
    x_brks_s <- as.numeric(pretty(c(0.0, max_n_s), n = 6L))
    x_sc_s <- jaspGraphsNg::vl_scale(domain = c(min(0.0, min(x_brks_s)), max(max_n_s, max(x_brks_s))), zero = FALSE, nice = FALSE)
    x_ax_s <- jaspGraphsNg::vl_axis(title = "n", values = x_brks_s, labelFlush = TRUE)

    ev <- .audit_jeffreys_right_margin_panel(y_dom_lo, y_dom_hi, bft = bft, height = 320L, width = 112L)
    main_layers <- list()
    if (length(ev$cut_in) > 0L) {
      main_layers[[length(main_layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(y = ev$cut_in)) |>
        jaspGraphsNg::vl_mark_rule(strokeDash = c(3, 3), opacity = 0.28, strokeWidth = 1.0, clip = TRUE) |>
        jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("y", axis = y_ax, scale = y_sc))
    }
    main_layers[[length(main_layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(y = ref_val)) |>
      jaspGraphsNg::vl_mark_rule(opacity = 0.65, strokeWidth = 1.2, clip = TRUE) |>
      jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("y", axis = y_ax, scale = y_sc))
    main_layers[[length(main_layers) + 1L]] <- jaspGraphsNg::vl_chart(df_s) |>
      jaspGraphsNg::vl_mark_line(point = (length(ns_v) <= 80L), strokeWidth = 2.0, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("n", scale = x_sc_s, axis = x_ax_s),
        y = jaspGraphsNg::vl_q("bf", axis = y_ax, scale = y_sc),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("n:Q", title = "n"),
          jaspGraphsNg::vl_tooltip("bf:Q", title = y_title, format = ".3g")
        )
      )
    main_chart <- do.call(jaspGraphsNg::vl_layer, main_layers) |>
      jaspGraphsNg::vl_properties(width = 420L, height = 320L)
    body <- if (!is.null(ev$panel)) jaspGraphsNg::vl_hconcat(main_chart, ev$panel, spacing = 4L) else main_chart

    last_i <- length(ns_v)
    final_bf10 <- bf_raw_v[last_i]
    final_disp <- y_vals[last_i]
    ev_str <- jaspGraphsNg::jg_jeffreys_evidence_label(final_bf10, hypothesis = "two-sided")
    txt_df <- data.frame(
      line = c(
        sprintf("Final (n = %d): %s = %s", ns_v[last_i], y_title, .audit_format_bf_compact(final_disp, is_log)),
        ev_str
      ),
      row = c(0L, 1L),
      stringsAsFactors = FALSE
    )
    summary_ch <- jaspGraphsNg::vl_chart(txt_df) |>
      jaspGraphsNg::vl_mark_text(align = "left", baseline = "middle", fontSize = 11L) |>
      jaspGraphsNg::vl_encode(
        x    = jaspGraphsNg::vl_value(6),
        y    = jaspGraphsNg::vl_o("row", axis = NULL),
        text = jaspGraphsNg::vl_text("line")
      ) |>
      jaspGraphsNg::vl_properties(width = 300L, height = 64L)
    pizza <- jaspGraphsNg::jg_bf_pizza(final_bf10, hypothesis = "two-sided", size = 76L)
    header <- jaspGraphsNg::vl_hconcat(summary_ch, pizza, spacing = 12L) |>
      jaspGraphsNg::vl_resolve_scale(color = "independent")
    return(
      jaspGraphsNg::vl_vconcat(header, body, spacing = 6L) |>
        jaspGraphsNg::vl_resolve_scale(color = "independent")
    )
  }

  # Multi-series sequential BF chart with clean right-margin evidence band (zero curve overlap)
  series_list <- c(list(`User prior` = bfs), if (has_extra) extra_series else list())
  order_vec <- names(series_list)
  parts <- list()
  all_y <- numeric(0)
  for (lbl in order_vec) {
    arr <- as.numeric(series_list[[lbl]])
    k_len <- min(length(ns), length(arr))
    if (k_len < 1L) next
    raw_v <- arr[seq_len(k_len)]
    ok_s <- is.finite(raw_v) & raw_v > 0
    if (!any(ok_s)) next
    yv <- jaspBayesNg::jb_recode_bf(raw_v[ok_s], bf_type = bft)
    ok2 <- is.finite(yv) & (is_log | yv > 0)
    if (!any(ok2)) next
    parts[[length(parts) + 1L]] <- data.frame(
      n = ns[seq_len(k_len)][ok_s][ok2],
      bf = yv[ok2],
      series = rep(lbl, sum(ok2)),
      stringsAsFactors = FALSE
    )
    all_y <- c(all_y, yv[ok2])
  }

  ref_val <- if (is_log) 0.0 else 1.0
  y_title <- jaspBayesNg::jb_bf_header(bft)
  if (length(parts) == 0L) {
    df <- data.frame(n = 0L, bf = ref_val, series = "User prior", stringsAsFactors = FALSE)
    order_vec <- "User prior"
    all_y <- ref_val
  } else {
    df <- do.call(rbind, parts)
    order_vec <- order_vec[order_vec %in% unique(df$series)]
  }

  y_cfg <- if (is_log) {
    .audit_bf_log_y_scale_and_axis(min(c(all_y, ref_val)), max(c(all_y, ref_val)), y_title, is_log = TRUE)
  } else {
    pos_y <- c(all_y[all_y > 0], 1.0)
    .audit_bf_log_y_scale_and_axis(min(pos_y), max(pos_y), y_title, is_log = FALSE)
  }
  y_sc <- y_cfg$y_scale; y_ax <- y_cfg$y_axis
  y_dom_lo <- y_cfg$dom_lo; y_dom_hi <- y_cfg$dom_hi

  max_n_m <- max(as.numeric(df$n), 1.0, na.rm = TRUE)
  x_brks_m <- as.numeric(pretty(c(0.0, max_n_m), n = 6L))
  x_sc_m <- jaspGraphsNg::vl_scale(domain = c(min(0.0, min(x_brks_m)), max(max_n_m, max(x_brks_m))), zero = FALSE, nice = FALSE)
  x_ax_m <- jaspGraphsNg::vl_axis(title = "Sample size (n)", values = x_brks_m, labelFlush = TRUE)

  pal <- c("#0F172A", "#64748B", "#D97706", "#2563EB", "#059669", "#9333EA")
  dash_pal <- list(I(list(1, 0)), I(list(2, 2)), I(list(6, 4)), I(list(8, 3, 2, 3)), I(list(4, 2)), I(list(10, 4)))
  n_ord <- length(order_vec)
  col_rng <- pal[((seq_len(n_ord) - 1L) %% length(pal)) + 1L]
  dash_rng <- I(lapply(seq_len(n_ord), function(k) dash_pal[[((k - 1L) %% length(dash_pal)) + 1L]]))

  ev <- .audit_jeffreys_right_margin_panel(y_dom_lo, y_dom_hi, bft = bft, height = 320L, width = 104L)

  main_layers <- list()
  if (length(ev$cut_in) > 0L) {
    main_layers[[length(main_layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(y = ev$cut_in)) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(3, 3), opacity = 0.28, strokeWidth = 1.0, clip = TRUE) |>
      jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("y", axis = y_ax, scale = y_sc))
  }
  main_layers[[length(main_layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(y = ref_val)) |>
    jaspGraphsNg::vl_mark_rule(opacity = 0.65, strokeWidth = 1.2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("y", axis = y_ax, scale = y_sc))

  main_layers[[length(main_layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x          = jaspGraphsNg::vl_q("n", scale = x_sc_m, axis = x_ax_m),
      y          = jaspGraphsNg::vl_q("bf", axis = y_ax, scale = y_sc),
      color      = jaspGraphsNg::vl_n(
        "series", title = "Prior", sort = order_vec,
        scale  = jaspGraphsNg::jg_discrete_color_scale(order_vec, custom_colors = col_rng),
        legend = jaspGraphsNg::vl_legend(title = "Prior", labelLimit = 0L)
      ),
      strokeDash = jaspGraphsNg::vl_n(
        "series", title = "Prior", sort = order_vec,
        scale  = jaspGraphsNg::vl_scale(domain = I(as.list(order_vec)), range = dash_rng),
        legend = jaspGraphsNg::vl_legend(title = "Prior", labelLimit = 0L)
      ),
      tooltip    = list(
        jaspGraphsNg::vl_tooltip("series:N", title = "Prior"),
        jaspGraphsNg::vl_tooltip("n:Q", title = "n"),
        jaspGraphsNg::vl_tooltip("bf:Q", title = y_title, format = ".3g")
      )
    )

  main_chart <- do.call(jaspGraphsNg::vl_layer, main_layers) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared", strokeDash = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared", strokeDash = "shared") |>
    jaspGraphsNg::vl_properties(width = 430L, height = 320L)

  if (!is.null(ev$panel)) {
    return(jaspGraphsNg::vl_hconcat(main_chart, ev$panel, spacing = 4L))
  }
  main_chart
}

# ---------------------------------------------------------------------------
# 10. Bayesian True Value Estimation Prior & Posterior Plot
# ---------------------------------------------------------------------------

.plot_estimation_prior_posterior <- function(est_result) {
  post <- est_result$posterior
  pr   <- est_result$prior
  if (is.null(post) || !is.finite(post$mu) || !is.finite(post$sigma) || post$sigma <= 0 || post$nu <= 0) {
    return(NULL)
  }
  has_prior <- !is.null(pr$mu) && !is.null(pr$sigma) &&
    is.finite(pr$mu) && is.finite(pr$sigma) && is.finite(pr$nu) &&
    pr$nu > 0 && pr$sigma > 0

  lo <- extraDistr::qlst(0.0005, df = post$nu, mu = post$mu, sigma = post$sigma)
  hi <- extraDistr::qlst(0.9995, df = post$nu, mu = post$mu, sigma = post$sigma)
  if (has_prior) {
    lo <- min(lo, extraDistr::qlst(0.0005, df = pr$nu, mu = pr$mu, sigma = pr$sigma))
    hi <- max(hi, extraDistr::qlst(0.9995, df = pr$nu, mu = pr$mu, sigma = pr$sigma))
  }
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(NULL)

  grid <- seq(lo, hi, length.out = 300L)
  po_y <- extraDistr::dlst(grid, df = post$nu, mu = post$mu, sigma = post$sigma)
  po_y[!is.finite(po_y)] <- 0.0

  if (!has_prior) {
    return(jaspGraphsNg::jg_distribution_plot(
      x = grid, y = po_y, type = "continuous", curve_label = "Posterior",
      x_label = "True population value", y_label = "Density",
      median = post$mu, ci_lower = est_result$lb, ci_upper = est_result$ub,
      width = 480L, height = 320L
    ))
  }

  pr_y <- extraDistr::dlst(grid, df = pr$nu, mu = pr$mu, sigma = pr$sigma)
  pr_y[!is.finite(pr_y)] <- 0.0
  jaspGraphsNg::jg_prior_and_posterior(
    x = grid, prior_density = pr_y, posterior_density = po_y,
    bf10 = NULL, median = post$mu, ci_lower = est_result$lb, ci_upper = est_result$ub,
    median_prefix = "mode", parameter_label = "True population value",
    show_pizza = FALSE, show_savage_dickey = FALSE, show_cri = TRUE,
    width = 480L, height = 320L
  )
}

# ---------------------------------------------------------------------------
# 11. Benford's Law Plots (Observed vs Expected & Dirichlet BF Robustness)
# ---------------------------------------------------------------------------

.plot_benford_observed_expected <- function(digits, obs_props, exp_props,
                                            lb = NULL, ub = NULL,
                                            deviation = NULL,
                                            reference_label = "Benford's law",
                                            digit_label = "Leading digit") {
  d_strs  <- as.character(digits)
  has_dev <- !is.null(deviation) && any(isTRUE(deviation) | as.logical(deviation))
  bar_cat <- if (has_dev) ifelse(as.logical(deviation), "Deviation", "Expected") else rep("Expected", length(d_strs))

  df_bars <- data.frame(digit = d_strs, observed = as.numeric(obs_props),
                        expected = as.numeric(exp_props), category = bar_cat, stringsAsFactors = FALSE)
  df_obs  <- data.frame(digit = d_strs, observed = as.numeric(obs_props),
                        expected = as.numeric(exp_props), category = rep("Observed", length(d_strs)),
                        stringsAsFactors = FALSE)

  cat_order  <- if (has_dev) c("Expected", "Deviation", "Observed") else c("Expected", "Observed")
  cat_colors <- if (has_dev) c("#94A3B8", "#DC2626", "#2563EB") else c("#94A3B8", "#2563EB")
  col_enc <- jaspGraphsNg::vl_n(
    "category", title = "Series", sort = cat_order,
    scale  = jaspGraphsNg::jg_discrete_color_scale(cat_order, custom_colors = cat_colors),
    legend = jaspGraphsNg::vl_legend(title = "Series")
  )

  bars <- jaspGraphsNg::vl_chart(df_bars) |>
    jaspGraphsNg::vl_mark_bar(opacity = 0.65, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_o("digit", sort = d_strs, title = digit_label),
      y = jaspGraphsNg::vl_q("expected", title = "Relative frequency"),
      color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("digit:O", title = digit_label),
        jaspGraphsNg::vl_tooltip("expected:Q", title = reference_label, format = ".4f"),
        jaspGraphsNg::vl_tooltip("observed:Q", title = "Observed", format = ".4f")
      )
    )

  obs_line <- jaspGraphsNg::vl_chart(df_obs) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_o("digit", sort = d_strs, title = digit_label),
      y = jaspGraphsNg::vl_q("observed", title = "Relative frequency"),
      color = col_enc
    )

  obs_pts <- jaspGraphsNg::vl_chart(df_obs) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = if (length(digits) <= 15L) 60 else 25, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_o("digit", sort = d_strs, title = digit_label),
      y = jaspGraphsNg::vl_q("observed", title = "Relative frequency"),
      color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("digit:O", title = digit_label),
        jaspGraphsNg::vl_tooltip("observed:Q", title = "Observed", format = ".4f"),
        jaspGraphsNg::vl_tooltip("expected:Q", title = reference_label, format = ".4f")
      )
    )

  layers <- list(bars)
  if (!is.null(lb) && !is.null(ub) && length(lb) == length(digits)) {
    ci_df <- data.frame(digit = d_strs, lb = as.numeric(lb), ub = as.numeric(ub), stringsAsFactors = FALSE)
    ci_df <- ci_df[is.finite(ci_df$lb) & is.finite(ci_df$ub), , drop = FALSE]
    if (nrow(ci_df) > 0L) {
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(ci_df) |>
        jaspGraphsNg::vl_mark_rule(strokeWidth = 1.4, color = "#1E293B", clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_o("digit", sort = d_strs, title = digit_label),
          y = jaspGraphsNg::vl_q("lb", title = "Relative frequency"),
          y2 = jaspGraphsNg::vl_field("ub")
        )
      cap_df <- data.frame(
        digit = c(ci_df$digit, ci_df$digit),
        y     = c(ci_df$lb, ci_df$ub),
        stringsAsFactors = FALSE
      )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(cap_df) |>
        jaspGraphsNg::vl_mark_tick(
          orient = "horizontal",
          thickness = 1.4,
          size = if (length(digits) <= 15L) 10 else 4,
          color = "#1E293B",
          clip = TRUE
        ) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_o("digit", sort = d_strs, title = digit_label),
          y = jaspGraphsNg::vl_q("y", title = "Relative frequency")
        )
    }
  }
  layers <- c(layers, list(obs_line, obs_pts))

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = if (length(digits) > 15L) 540L else 460L, height = 320L)
}

.plot_bf_robustness_concentration <- function(concentrations, bf10_vals,
                                              user_concentration,
                                              bf_type = "BF10") {
  bft     <- .audit_norm_bf_type(bf_type)
  is_log  <- identical(bft, "LogBF10")
  y_title <- jaspBayesNg::jb_bf_header(bft)
  ref_val <- if (is_log) 0.0 else 1.0

  cs <- as.numeric(concentrations); bs <- as.numeric(bf10_vals)
  ok <- is.finite(cs) & is.finite(bs) & bs > 0
  vals <- if (any(ok)) jaspBayesNg::jb_recode_bf(bs[ok], bf_type = bft) else numeric(0)
  ok2 <- is.finite(vals) & (is_log | vals > 0)
  df <- if (any(ok2)) {
    d <- data.frame(concentration = cs[ok][ok2], bf = vals[ok2])
    d[order(d$concentration), , drop = FALSE]
  } else {
    data.frame(concentration = as.numeric(user_concentration), bf = ref_val)
  }

  c_min <- min(df$concentration)
  c_max <- max(df$concentration)
  if (c_max <= c_min) { c_min <- c_min - 1.0; c_max <- c_max + 1.0 }
  c_pad <- max(1.0, 0.015 * (c_max - c_min))
  x_sc <- jaspGraphsNg::vl_scale(domain = c(max(0.0, c_min - c_pad), c_max + c_pad), zero = FALSE, nice = FALSE)

  y_min_d <- min(df$bf); y_max_d <- max(df$bf)
  if (is_log) {
    show_ref <- (y_min_d - 2.0 <= 0.0 && 0.0 <= y_max_d + 2.0)
    y_sc <- jaspGraphsNg::vl_scale(type = "linear")
    y_ax <- jaspGraphsNg::vl_axis(title = y_title)
  } else {
    show_ref <- (y_min_d <= 100.0 && y_max_d >= 0.01)
    y_cfg <- .audit_bf_log_y_scale_and_axis(
      if (show_ref) min(y_min_d, 1.0) else y_min_d,
      if (show_ref) max(y_max_d, 1.0) else y_max_d,
      y_title,
      is_log = FALSE
    )
    y_sc <- y_cfg$y_scale
    y_ax <- y_cfg$y_axis
  }

  # Key reference markers shown cleanly in legend (zero floating text colliding with curve)
  idx_max <- which.max(df$bf)
  idx_u   <- which.min(abs(df$concentration - as.numeric(user_concentration)))
  m_lbls <- c(
    sprintf("Max %s (\u03b1 = %g): %s", y_title, df$concentration[idx_max], .audit_format_bf_compact(df$bf[idx_max], is_log)),
    sprintf("User prior (\u03b1 = %g): %s", as.numeric(user_concentration), .audit_format_bf_compact(df$bf[idx_u], is_log))
  )
  m_cs   <- c(df$concentration[idx_max], as.numeric(user_concentration))
  m_bfs  <- c(df$bf[idx_max], df$bf[idx_u])
  m_cols <- c("#DC2626", "#2563EB")
  m_shps <- c("circle", "diamond")

  anchors <- list(
    list(c = 1.0,  name = "Uniform (\u03b1 = 1)",           col = "#0F172A", shp = "square"),
    list(c = 10.0, name = "Concentrated (\u03b1 = 10)",     col = "#059669", shp = "triangle-up"),
    list(c = 50.0, name = "Ultraconcentrated (\u03b1 = 50)", col = "#D97706", shp = "triangle-down")
  )
  for (an in anchors) {
    if (an$c >= c_min - 1e-9 && an$c <= c_max + 1e-9) {
      ai <- which.min(abs(df$concentration - an$c))
      if (abs(df$concentration[ai] - an$c) <= 1.0) {
        m_lbls <- c(m_lbls, sprintf("%s: %s", an$name, .audit_format_bf_compact(df$bf[ai], is_log)))
        m_cs   <- c(m_cs, df$concentration[ai])
        m_bfs  <- c(m_bfs, df$bf[ai])
        m_cols <- c(m_cols, an$col)
        m_shps <- c(m_shps, an$shp)
      }
    }
  }
  # Draw User prior and Max BF on top of anchor markers while preserving legend order
  draw_ord <- c(if (length(m_lbls) > 2L) seq.int(3L, length(m_lbls)) else integer(0), 2L, 1L)
  m_df <- data.frame(
    label = m_lbls[draw_ord],
    concentration = m_cs[draw_ord],
    bf = m_bfs[draw_ord],
    stringsAsFactors = FALSE
  )

  curve_layer <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, color = "#0F172A", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("concentration", title = "Dirichlet concentration (\u03b1)", scale = x_sc),
      y = jaspGraphsNg::vl_q("bf", axis = y_ax, scale = y_sc),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("concentration:Q", title = "\u03b1", format = ".2f"),
        jaspGraphsNg::vl_tooltip("bf:Q", title = y_title, format = ".3g")
      )
    )

  pts_layer <- jaspGraphsNg::vl_chart(m_df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 90, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("concentration", title = "Dirichlet concentration (\u03b1)", scale = x_sc),
      y = jaspGraphsNg::vl_q("bf", axis = y_ax, scale = y_sc),
      color = jaspGraphsNg::vl_n(
        "label", title = "Prior", sort = m_lbls,
        scale  = jaspGraphsNg::jg_discrete_color_scale(m_lbls, custom_colors = m_cols),
        legend = jaspGraphsNg::vl_legend(title = "Prior", labelLimit = 0L)
      ),
      shape = jaspGraphsNg::vl_n(
        "label", title = "Prior", sort = m_lbls,
        scale  = jaspGraphsNg::vl_scale(domain = I(as.list(m_lbls)), range = I(as.list(m_shps))),
        legend = jaspGraphsNg::vl_legend(title = "Prior", labelLimit = 0L)
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("label:N", title = "Prior"),
        jaspGraphsNg::vl_tooltip("concentration:Q", title = "\u03b1", format = ".2f"),
        jaspGraphsNg::vl_tooltip("bf:Q", title = y_title, format = ".3g")
      )
    )

  layers <- list()
  if (isTRUE(show_ref)) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(y = ref_val)) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#64748B", clip = TRUE) |>
      jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("y", axis = y_ax, scale = y_sc))
  }
  layers <- c(layers, list(curve_layer, pts_layer))

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared", shape = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared", shape = "shared") |>
    jaspGraphsNg::vl_properties(width = 460L, height = 320L)
}

# ---------------------------------------------------------------------------
# 12. Repeated Values / Number Bunching Plots
# ---------------------------------------------------------------------------

.plot_number_bunching_sim <- function(simulated, observed, x_label = "Average frequency") {
  sim <- as.numeric(simulated)
  sim <- sim[is.finite(sim)]
  obs_f <- as.numeric(observed)
  hist_obj <- .audit_binned_hist_layer(
    if (length(sim) >= 1L) sim else obs_f,
    x_label = x_label, y_label = "Simulated frequency",
    min_bins = 8L, max_bins = 25L, opacity = 0.75, num_fmt = ".4f"
  )

  x_lo_raw <- min(c(obs_f, hist_obj$df$bin_start), na.rm = TRUE)
  x_hi_raw <- max(c(obs_f, hist_obj$df$bin_end), na.rm = TRUE)
  x_brks <- as.numeric(pretty(c(x_lo_raw, x_hi_raw), n = 6L))
  if (length(x_brks) < 2L) x_brks <- c(x_lo_raw, max(x_hi_raw, x_lo_raw + 1.0))
  x_dom_lo <- min(x_lo_raw, min(x_brks))
  x_dom_hi <- max(x_hi_raw, max(x_brks))
  x_sc <- jaspGraphsNg::vl_scale(domain = c(x_dom_lo, x_dom_hi), zero = FALSE, nice = FALSE)
  x_ax <- jaspGraphsNg::vl_axis(title = x_label, values = x_brks)

  max_y <- max(1.0, max(hist_obj$df$count, na.rm = TRUE))
  y_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, max_y * 1.15), nice = TRUE)

  bars <- jaspGraphsNg::vl_chart(hist_obj$df) |>
    jaspGraphsNg::vl_mark_bar(opacity = 0.75, color = "#94A3B8", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("bin_start", bin = list(binned = TRUE), scale = x_sc, axis = x_ax),
      x2      = jaspGraphsNg::vl_field("bin_end"),
      y       = jaspGraphsNg::vl_q("count", title = "Simulated frequency", scale = y_sc),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("bin_start:Q", title = "From", format = ".4f"),
        jaspGraphsNg::vl_tooltip("bin_end:Q", title = "To", format = ".4f"),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Simulated frequency", format = ",.0f")
      )
    )

  obs_rule <- jaspGraphsNg::vl_chart(data.frame(obs = obs_f)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 2, color = "#2563EB", clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("obs", scale = x_sc, axis = x_ax))

  # Align Observed label toward the open interior of the plot so it never clips at left/right edge
  obs_on_left <- obs_f <= 0.5 * (x_dom_lo + x_dom_hi)
  lbl <- jaspGraphsNg::vl_chart(data.frame(
    obs = obs_f, y = max_y * 1.04,
    txt = sprintf("Observed = %.3f", obs_f), stringsAsFactors = FALSE
  )) |>
    jaspGraphsNg::vl_mark_text(
      align = if (obs_on_left) "left" else "right",
      dx = if (obs_on_left) 6L else -6L,
      color = "#2563EB", fontWeight = "bold", clip = TRUE
    ) |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_q("obs", scale = x_sc, axis = x_ax),
      y    = jaspGraphsNg::vl_q("y", title = "Simulated frequency", scale = y_sc),
      text = jaspGraphsNg::vl_text("txt")
    )

  jaspGraphsNg::vl_layer(bars, obs_rule, lbl) |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
}

.plot_number_bunching_values <- function(unique_values, unique_counts,
                                         value_label = "Value", no_heads = 0L) {
  vals <- as.numeric(unique_values); cnts <- as.integer(unique_counts)
  ok <- is.finite(vals) & is.finite(cnts)
  if (!any(ok)) return(NULL)
  vals <- vals[ok]; cnts <- cnts[ok]

  nh <- as.integer(no_heads)
  y_max <- max(cnts, 1L, na.rm = TRUE)
  y_top <- if (nh > 0L) as.numeric(max(2L, ceiling(y_max * 1.25))) else as.numeric(y_max)
  y_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, y_top), nice = TRUE)
  y_ax <- jaspGraphsNg::vl_axis(tickMinStep = 1L)

  bars <- jaspGraphsNg::vl_chart(data.frame(x = vals, y = cnts)) |>
    jaspGraphsNg::vl_mark_bar(size = if (length(vals) > 80L) 3 else 6, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = value_label),
      y = jaspGraphsNg::vl_q("y", title = "Frequency", scale = y_sc, axis = y_ax),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x:Q", title = value_label, format = ".4g"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Frequency", format = ",.0f")
      )
    )

  layers <- list(bars)
  if (nh > 0L && length(vals) > 0L) {
    ord <- order(-cnts, vals)[seq_len(min(nh, length(vals)))]
    layers[[2L]] <- jaspGraphsNg::vl_chart(data.frame(
      x = vals[ord], y = cnts[ord], lbl = format(vals[ord], trim = TRUE, digits = 6),
      stringsAsFactors = FALSE
    )) |>
      jaspGraphsNg::vl_mark_text(dy = -8, fontSize = 11, fontWeight = "bold", clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x    = jaspGraphsNg::vl_q("x", title = value_label),
        y    = jaspGraphsNg::vl_q("y", title = "Frequency", scale = y_sc, axis = y_ax),
        text = jaspGraphsNg::vl_text("lbl")
      )
  }

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_properties(width = 500L, height = 320L)
}

# ---------------------------------------------------------------------------
# 13. Algorithmic Fairness Plots
# ---------------------------------------------------------------------------

.plot_fairness_parity <- function(groups, parity, lo, hi,
                                  metric_title, privileged,
                                  show_80_rule = FALSE) {
  groups <- as.character(groups); parity <- as.numeric(parity)
  lo <- as.numeric(lo); hi <- as.numeric(hi)
  ok <- is.finite(parity)
  if (!any(ok)) return(NULL)
  groups <- groups[ok]; parity <- parity[ok]
  lo <- ifelse(is.finite(lo[ok]), lo[ok], parity)
  hi <- ifelse(is.finite(hi[ok]), hi[ok], parity)

  x_title <- sprintf("Parity (%s ratio vs. %s)", metric_title, privileged)
  x_min_raw <- min(c(0.0, parity, lo), na.rm = TRUE)
  x_max_raw <- max(c(1.0, parity, hi), na.rm = TRUE)
  x_brks <- as.numeric(pretty(c(x_min_raw, x_max_raw), n = 6L))
  if (length(x_brks) < 2L) x_brks <- c(0.0, max(1.0, x_max_raw))
  x_sc <- jaspGraphsNg::vl_scale(domain = c(min(x_min_raw, min(x_brks)), max(x_max_raw, max(x_brks))), zero = FALSE, nice = FALSE)
  x_ax <- jaspGraphsNg::vl_axis(title = x_title, values = x_brks)

  df <- data.frame(group = groups, parity = parity, lo = lo, hi = hi, stringsAsFactors = FALSE)
  ref1 <- jaspGraphsNg::vl_chart(data.frame(x = 1.0)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#64748B", clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", scale = x_sc, axis = x_ax))
  whisk <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y  = jaspGraphsNg::vl_n("group", sort = groups, title = NULL),
      x  = jaspGraphsNg::vl_q("lo", scale = x_sc, axis = x_ax),
      x2 = jaspGraphsNg::vl_field("hi")
    )
  pts <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 85, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y = jaspGraphsNg::vl_n("group", sort = groups, title = NULL),
      x = jaspGraphsNg::vl_q("parity", scale = x_sc, axis = x_ax),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("group:N", title = "Group"),
        jaspGraphsNg::vl_tooltip("parity:Q", title = "Parity", format = ".3f"),
        jaspGraphsNg::vl_tooltip("lo:Q", title = "Lower CI", format = ".3f"),
        jaspGraphsNg::vl_tooltip("hi:Q", title = "Upper CI", format = ".3f")
      )
    )
  layers <- list(ref1, whisk, pts)
  if (isTRUE(show_80_rule)) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(x = 0.8)) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(3, 3), color = "#DC2626", clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", scale = x_sc, axis = x_ax))
  }
  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_properties(width = 460L, height = max(180L, as.integer(42L * length(groups))))
}

.plot_fairness_posterior <- function(mf_bayes, privileged) {
  if (is.null(mf_bayes) || is.null(mf_bayes$odds.ratio)) return(NULL)
  unpriv <- as.character(mf_bayes$unprivileged)
  if (length(unpriv) < 1L) return(NULL)

  bounds <- lapply(unpriv, function(g) mf_bayes$odds.ratio[[g]]$density)
  xmins  <- unlist(lapply(bounds, function(d) if (!is.null(d)) d$xmin))
  xmaxs  <- unlist(lapply(bounds, function(d) if (!is.null(d)) d$xmax))
  d1 <- mf_bayes$odds.ratio[[unpriv[1L]]]$density
  # Include effective prior support (>= 2% of peak, capped at [-6, 6]) so Prior tails are not truncated
  pr_lo <- NA_real_; pr_hi <- NA_real_
  if (!is.null(d1) && !is.null(d1$prior_x) && !is.null(d1$prior_y)) {
    pmax_y <- max(d1$prior_y, na.rm = TRUE)
    if (is.finite(pmax_y) && pmax_y > 0) {
      keep_p <- is.finite(d1$prior_x) & is.finite(d1$prior_y) & (d1$prior_y >= 0.02 * pmax_y)
      if (any(keep_p)) {
        pr_lo <- max(-6.0, min(d1$prior_x[keep_p]))
        pr_hi <- min(6.0, max(d1$prior_x[keep_p]))
      }
    }
  }
  lo_raw <- min(c(xmins, pr_lo, -2.0), na.rm = TRUE)
  hi_raw <- max(c(xmaxs, pr_hi, 2.0), na.rm = TRUE)
  if (!is.finite(lo_raw) || !is.finite(hi_raw) || hi_raw <= lo_raw) { lo_raw <- -6.0; hi_raw <- 6.0 }
  x_brks <- pretty(c(0.0, lo_raw, hi_raw), n = 6L)
  lo <- min(x_brks); hi <- max(x_brks)
  grid <- seq(lo, hi, length.out = 260L)

  rows_list <- list()
  order_vec <- character(0)
  if (!is.null(d1) && !is.null(d1$prior_x) && !is.null(d1$prior_y)) {
    py <- stats::approx(d1$prior_x, d1$prior_y, xout = grid, rule = 2)$y
    py[!is.finite(py)] <- 0.0
    order_vec <- "Prior"
    rows_list[[1L]] <- data.frame(x = grid, y = py, series = "Prior", stringsAsFactors = FALSE)
  }
  for (g in unpriv) {
    d <- mf_bayes$odds.ratio[[g]]$density
    if (is.null(d) || is.null(d$x) || is.null(d$y)) next
    gy <- stats::approx(d$x, d$y, xout = grid, rule = 2)$y
    gy[!is.finite(gy)] <- 0.0
    order_vec <- c(order_vec, g)
    rows_list[[length(rows_list) + 1L]] <- data.frame(x = grid, y = gy, series = g, stringsAsFactors = FALSE)
  }
  if (length(rows_list) < 1L) return(NULL)

  jaspGraphsNg::jg_curve_with_bands(
    df = do.call(rbind, rows_list), x = "x", y = "y", group = "series",
    vlines = 0.0,
    x_label = sprintf("Log odds ratio vs. %s", privileged), y_label = "Density",
    group_label = "Distribution", group_order = order_vec,
    x_scale = jaspGraphsNg::vl_scale(domain = c(lo, hi), zero = FALSE, nice = FALSE),
    width = 480L, height = 320L, show_legend = TRUE
  )
}

.plot_fairness_workflow <- function(selected_measure, active_path) {
  nodes <- data.frame(
    id        = c("q1", "pp", "q2", "eo", "q3", "q4c", "ap", "q4a", "q4b",
                  "prp", "tprp", "sp", "npvp", "fprp", "fnrp"),
    x         = c(6.2, 1.6, 9.4, 12.5, 5.4, 11.1, 8.9, 2.3, 6.7,
                  1.2, 3.4, 5.6, 7.8, 10.0, 12.2),
    y         = c(9.4, 7.2, 7.2, 5.3, 5.3, 3.4, 3.4, 3.4, 3.4,
                  1.35, 1.35, 1.35, 1.35, 1.35, 1.35),
    label     = c("Ground truth relevant?", "Disparate\nImpact", "Classification\nfocus?",
                  "Equalized\nOdds", "Correct:\nWhich class?", "Incorrect:\nCostly error?",
                  "Accuracy\nParity", "Positive:\nCostly error?", "Negative:\nCostly error?",
                  "Predictive Rate\nParity", "Equal\nOpportunity", "Specificity\nParity",
                  "NPV\nParity", "FPR\nParity", "FNR\nParity"),
    tt_label  = c("Ground truth relevant?", "Disparate Impact", "Classification focus?",
                  "Equalized Odds", "Correct: Which class?", "Incorrect: Costly error?",
                  "Accuracy Parity", "Positive: Costly error?", "Negative: Costly error?",
                  "Predictive Rate Parity", "Equal Opportunity", "Specificity Parity",
                  "NPV Parity", "FPR Parity", "FNR Parity"),
    placement = c("above", "below", "above_right", "below", "above_left", "above_right", "below", "above_left", "left",
                  "below", "below", "below", "below", "below", "below"),
    stringsAsFactors = FALSE
  )
  edges <- data.frame(
    src   = c("q1", "q1", "q2", "q2", "q2", "q3", "q3", "q3", "q4a", "q4a", "q4b", "q4b", "q4c", "q4c"),
    dst   = c("pp", "q2", "q3", "q4c", "eo", "q4a", "q4b", "ap", "prp", "tprp", "sp", "npvp", "fprp", "fnrp"),
    lbl   = c("No", "Yes", "Correct", "Incorrect", "Both", "Positive", "Negative", "Both", "FP", "FN", "FP", "FN", "FP", "FN"),
    tag   = c("q1_no", "q1_yes", "q2_correct", "q2_incorrect", "q2_both",
              "q3_pos", "q3_neg", "q3_both", "q4a_fp", "q4a_fn",
              "q4b_fp", "q4b_fn", "q4c_fp", "q4c_fn"),
    ox    = c(-0.35, 0.35, -0.35, 0.22, 0.32, -0.32, -0.22, 0.28, -0.24, 0.24, -0.24, 0.24, -0.24, 0.24),
    oy    = c(0.22, 0.22, 0.20, 0.10, 0.20, 0.20, -0.04, 0.18, 0.04, 0.04, 0.04, 0.04, 0.04, 0.04),
    align = c("right", "left", "right", "left", "left", "right", "right", "left", "right", "left", "right", "left", "right", "left"),
    stringsAsFactors = FALSE
  )

  active_edges <- edges$tag %in% active_path
  active_nodes <- unique(c("q1", selected_measure, edges$src[active_edges], edges$dst[active_edges]))

  pos_x <- stats::setNames(nodes$x, nodes$id)
  pos_y <- stats::setNames(nodes$y, nodes$id)
  # Anchor every edge strictly on the outer perimeter of the square node boxes (size=420 -> half ~11px)
  box_hx <- 11.0 / (760.0 / 14.0)
  box_hy <- 11.0 / (480.0 / 10.6)
  ex1 <- unname(pos_x[edges$src])
  ey1 <- unname(pos_y[edges$src])
  ex2 <- unname(pos_x[edges$dst])
  ey2 <- unname(pos_y[edges$dst])
  edx <- ex2 - ex1
  edy <- ey2 - ey1
  t_clip <- pmin(0.45, 1.0 / pmax(abs(edx) / box_hx, abs(edy) / box_hy, 1e-9))
  e_df <- data.frame(
    x     = ex1 + t_clip * edx,
    y     = ey1 + t_clip * edy,
    x2    = ex2 - t_clip * edx,
    y2    = ey2 - t_clip * edy,
    lx    = 0.5 * (ex1 + ex2) + edges$ox,
    ly    = 0.5 * (ey1 + ey2) + edges$oy,
    lbl   = edges$lbl,
    align = edges$align,
    state = ifelse(active_edges, "Selected", "Ignored"),
    stringsAsFactors = FALSE
  )
  n_df <- data.frame(
    id            = nodes$id,
    x             = nodes$x,
    y             = nodes$y,
    label         = nodes$label,
    tooltip_label = nodes$tt_label,
    placement     = nodes$placement,
    state         = ifelse(nodes$id %in% active_nodes, "Selected", "Ignored"),
    stringsAsFactors = FALSE
  )

  state_order  <- c("Selected", "Ignored")
  state_colors <- c("#1D4ED8", "#CBD5E1")
  col_enc <- jaspGraphsNg::vl_n(
    "state", title = "Path", sort = state_order,
    scale  = jaspGraphsNg::jg_discrete_color_scale(state_order, custom_colors = state_colors),
    legend = jaspGraphsNg::vl_legend(title = "Path")
  )
  x_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, 14.0))
  y_sc <- jaspGraphsNg::vl_scale(domain = c(0.0, 10.6))

  segs <- jaspGraphsNg::vl_chart(e_df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", axis = NULL, scale = x_sc),
      y = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
      x2 = jaspGraphsNg::vl_field("x2"), y2 = jaspGraphsNg::vl_field("y2"), color = col_enc
    )

  layers <- list(segs)
  for (ea in c("left", "right")) {
    sub_e <- e_df[e_df$align == ea, , drop = FALSE]
    if (nrow(sub_e) > 0L) {
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(sub_e) |>
        jaspGraphsNg::vl_mark_text(fontSize = 9.5, align = ea, baseline = "middle", clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_q("lx", axis = NULL, scale = x_sc),
          y = jaspGraphsNg::vl_q("ly", axis = NULL, scale = y_sc),
          text = jaspGraphsNg::vl_text("lbl")
        )
    }
  }

  boxes <- jaspGraphsNg::vl_chart(n_df) |>
    jaspGraphsNg::vl_mark_point(shape = "square", filled = TRUE, size = 420, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", axis = NULL, scale = x_sc),
      y = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
      color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("tooltip_label:N", title = "Step"),
        jaspGraphsNg::vl_tooltip("state:N", title = "Path")
      )
    )
  layers[[length(layers) + 1L]] <- boxes

  place_cfg <- list(
    above       = list(align = "center", baseline = "bottom", dx = 0L,   dy = -16L),
    below       = list(align = "center", baseline = "top",    dx = 0L,   dy = 16L),
    left        = list(align = "right",  baseline = "middle", dx = -18L, dy = 0L),
    right       = list(align = "left",   baseline = "middle", dx = 18L,  dy = 0L),
    above_left  = list(align = "right",  baseline = "bottom", dx = -14L, dy = -12L),
    above_right = list(align = "left",   baseline = "bottom", dx = 14L,  dy = -12L)
  )
  for (pl in names(place_cfg)) {
    sub_n <- n_df[n_df$placement == pl, , drop = FALSE]
    if (nrow(sub_n) > 0L) {
      cfg <- place_cfg[[pl]]
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(sub_n) |>
        jaspGraphsNg::vl_mark_text(
          fontSize = 10, fontWeight = "bold",
          align = cfg$align, baseline = cfg$baseline,
          dx = cfg$dx, dy = cfg$dy,
          lineBreak = "\n", lineHeight = 12, clip = TRUE
        ) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_q("x", axis = NULL, scale = x_sc),
          y = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
          text = jaspGraphsNg::vl_text("label")
        )
    }
  }

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 760L, height = 480L)
}
