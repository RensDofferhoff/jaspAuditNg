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
                                y_title, x_title, tooltip_list, width, height) {
  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y       = jaspGraphsNg::vl_n(y_col, sort = y_order, title = y_title),
      x       = jaspGraphsNg::vl_q(x_col, title = x_title),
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
      y    = jaspGraphsNg::vl_n(y_col, sort = y_order, title = y_title),
      x    = jaspGraphsNg::vl_q(x_col, title = x_title),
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

  m_rows <- data.frame(
    x    = c(mean_val, mean_val - sd_val, mean_val + sd_val, quartiles[1L], quartiles[2L], quartiles[3L]),
    y    = rep(0.0, 6L),
    stat = c("Mean", "Mean \u00b1 SD", "Mean \u00b1 SD", "Quartile", "Quartile", "Quartile"),
    stringsAsFactors = FALSE
  )
  m_rows <- m_rows[is.finite(m_rows$x), , drop = FALSE]
  stat_order  <- c("Mean", "Mean \u00b1 SD", "Quartile")
  stat_colors <- c("#DC2626", "#2563EB", "#F59E0B")

  pts <- jaspGraphsNg::vl_chart(m_rows) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 90, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("x", title = value_label),
      y       = jaspGraphsNg::vl_q("y", title = "Frequency"),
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

  jaspGraphsNg::vl_layer(hist_obj$bars, pts) |>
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

  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y       = jaspGraphsNg::vl_n("dist", sort = names_vec, title = NULL),
      x       = jaspGraphsNg::vl_q("start", title = "Minimum sample size"),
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
      x    = jaspGraphsNg::vl_q("n", title = "Minimum sample size"),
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

  # Continuous density: Beta, Gamma, or MCMC
  x_upper <- if (!is.null(materiality) && is.finite(materiality) && materiality > 0) {
    min(1.0, max(0.05, materiality * 3.0))
  } else {
    1.0
  }
  if (!is.null(posterior_obj) && isTRUE(show_posterior)) {
    ub <- suppressWarnings(as.numeric(posterior_obj$statistics$ub))
    if (is.finite(ub) && ub > 0) {
      cap <- if (identical(dens_type, "gamma")) max(1.0, ub * 1.5) else 1.0
      x_upper <- min(cap, max(x_upper, ub * 1.45))
    }
  } else if (identical(dens_type, "gamma")) {
    ub0 <- suppressWarnings(as.numeric(prior_obj$statistics$ub))
    x_upper <- min(5.0, max(0.1, if (is.finite(ub0)) ub0 * 1.1 else 1.0))
  }

  grid <- seq(1e-5, max(0.01, x_upper), length.out = 300L)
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

  bf10  <- suppressWarnings(as.numeric(posterior_obj$hypotheses$bf.h1 %||% NA_real_))
  st    <- posterior_obj$statistics
  med   <- suppressWarnings(as.numeric(st$median %||% NA_real_))
  ci_lo <- suppressWarnings(as.numeric(st$lb %||% 0.0))
  ci_hi <- suppressWarnings(as.numeric(st$ub %||% NA_real_))

  if (isTRUE(show_info) && is.finite(bf10) && bf10 > 0 && is.finite(ci_hi)) {
    hyp_label <- jaspBayesNg::jb_normalize_hypothesis(alternative)
    null_pt <- if (!is.null(materiality) && is.finite(materiality) && materiality > 0) materiality else 0.0
    pr_m <- stats::approx(grid, pr_y, xout = null_pt, rule = 2)$y
    po_m <- stats::approx(grid, po_y, xout = null_pt, rule = 2)$y
    return(jaspGraphsNg::jg_prior_and_posterior(
      x = grid, prior_density = pr_y, posterior_density = po_y,
      bf10 = bf10, median = if (is.finite(med)) med else NULL,
      ci_lower = if (is.finite(ci_lo)) ci_lo else 0.0, ci_upper = ci_hi, ci_level = conf_level,
      prior_at_zero = if (is.finite(pr_m)) pr_m else NULL,
      posterior_at_zero = if (is.finite(po_m)) po_m else NULL,
      null_x = null_pt, parameter_label = param_lbl,
      hypothesis = hyp_label, bf_type = "BF10",
      show_savage_dickey = identical(hyp_label, "two-sided"),
      width = 480L, height = 320L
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
  has_mat <- !is.null(materiality) && is.finite(materiality) && materiality > 0 && materiality < 1
  jaspGraphsNg::jg_forest_plot(
    labels          = lbls,
    estimates       = as.numeric(estimates[ok]),
    ci_lower        = as.numeric(lowers[ok]),
    ci_upper        = as.numeric(uppers[ok]),
    zero_line       = has_mat,
    reference_value = if (has_mat) as.numeric(materiality) else 0.0,
    value_label     = "Misstatement",
    label_title     = "Group",
    interval_label  = "",
    width           = 460L,
    height          = max(180L, as.integer(45L * length(lbls)))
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

  diag_layer <- jaspGraphsNg::vl_chart(data.frame(x = c(lo, hi), y = c(lo, hi))) |>
    jaspGraphsNg::vl_mark_line(strokeDash = c(5, 4), color = "#64748B", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = book_label),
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
        x = jaspGraphsNg::vl_q("book", title = book_label),
        y = jaspGraphsNg::vl_q("audit", title = audit_label),
        color = col_enc, opacity = jaspGraphsNg::vl_cond("jasp_select", 0.9, 0.25), tooltip = tt
      )
  } else {
    jaspGraphsNg::vl_chart(df) |>
      jaspGraphsNg::vl_mark_circle(size = 60, opacity = 0.85, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("book", title = book_label),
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
        x = jaspGraphsNg::vl_q("x", title = book_label),
        y = jaspGraphsNg::vl_q("y", title = audit_label)
      )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(
      x = lo + 0.05 * (hi - lo), y = hi - 0.08 * (hi - lo),
      txt = sprintf("r = %.3f", r_val), stringsAsFactors = FALSE
    )) |>
      jaspGraphsNg::vl_mark_text(align = "left", fontSize = 13, fontWeight = "bold", clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("x", title = book_label),
        y = jaspGraphsNg::vl_q("y", title = audit_label),
        text = jaspGraphsNg::vl_text("txt")
      )
  }

  if (isTRUE(show_ids) && ("item_id" %in% names(df))) {
    mis_df <- df[df$status == "Misstated", , drop = FALSE]
    if (nrow(mis_df) > 0L) {
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(mis_df) |>
        jaspGraphsNg::vl_mark_text(align = "left", dx = 6, dy = -4, fontSize = 10, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_q("book", title = book_label),
          y = jaspGraphsNg::vl_q("audit", title = audit_label),
          text = jaspGraphsNg::vl_text("item_id")
        )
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

.plot_sequential_bf <- function(n_vals, bf_vals, bf_type = "BF10",
                                extra_series = NULL, hypothesis = "two-sided") {
  ns  <- as.integer(n_vals)
  bfs <- as.numeric(bf_vals)
  bft <- .audit_norm_bf_type(bf_type)
  has_extra <- !is.null(extra_series) && length(extra_series) > 0L

  ok <- is.finite(bfs) & bfs > 0
  if (sum(ok) >= 2L) {
    rob_curves <- NULL
    if (has_extra) {
      rob_curves <- list()
      for (lbl in names(extra_series)) {
        arr <- as.numeric(extra_series[[lbl]])
        k_len <- min(length(ns), length(arr))
        if (k_len < 1L) next
        ok_s <- is.finite(arr[seq_len(k_len)]) & arr[seq_len(k_len)] > 0
        if (any(ok_s)) {
          rob_curves[[lbl]] <- list(n = ns[seq_len(k_len)][ok_s], bf10 = arr[seq_len(k_len)][ok_s])
        }
      }
      if (length(rob_curves) == 0L) rob_curves <- NULL
    }
    return(jaspGraphsNg::jg_bf_sequential(
      n                   = ns[ok],
      bf10                = bfs[ok],
      hypothesis          = jaspBayesNg::jb_normalize_hypothesis(hypothesis),
      bf_type             = bft,
      robustness_curves   = rob_curves,
      show_evidence_bands = TRUE,
      show_pizza          = !has_extra,
      width               = 480L,
      height              = 320L
    ))
  }

  # Degenerate fallback when fewer than 2 finite positive BFs exist
  is_log <- identical(bft, "LogBF10")
  df <- data.frame(n = 1L, bf = if (is_log) 0.0 else 1.0, series = "User prior", stringsAsFactors = FALSE)
  jaspGraphsNg::jg_curve_with_bands(
    df = df, x = "n", y = "bf", group = "series",
    hlines = if (is_log) 0.0 else 1.0,
    x_label = "Sample size (n)", y_label = jaspBayesNg::jb_bf_header(bft),
    group_label = "Prior", y_scale = if (is_log) "linear" else "log",
    width = 480L, height = 320L, show_legend = TRUE
  )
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

  cs <- as.numeric(concentrations); bs <- as.numeric(bf10_vals)
  ok <- is.finite(cs) & is.finite(bs) & bs > 0
  vals <- if (any(ok)) jaspBayesNg::jb_recode_bf(bs[ok], bf_type = bft) else numeric(0)
  ok2 <- is.finite(vals) & (is_log | vals > 0)
  df <- if (any(ok2)) {
    data.frame(concentration = cs[ok][ok2], bf = vals[ok2])
  } else {
    data.frame(concentration = as.numeric(user_concentration), bf = if (is_log) 0.0 else 1.0)
  }

  idx_u <- which.min(abs(df$concentration - as.numeric(user_concentration)))
  u_df  <- data.frame(concentration = as.numeric(user_concentration), bf = df$bf[idx_u],
                      label = sprintf("User \u03b1 = %g", as.numeric(user_concentration)),
                      stringsAsFactors = FALSE)

  jaspGraphsNg::jg_curve_with_bands(
    df = df, x = "concentration", y = "bf",
    hlines = if (is_log) 0.0 else 1.0,
    points_df = u_df,
    x_label = "Dirichlet concentration (\u03b1)", y_label = y_title,
    y_scale = if (is_log) "linear" else "log",
    width = 480L, height = 320L
  )
}

# ---------------------------------------------------------------------------
# 12. Repeated Values / Number Bunching Plots
# ---------------------------------------------------------------------------

.plot_number_bunching_sim <- function(simulated, observed, x_label = "Average frequency") {
  sim <- as.numeric(simulated)
  sim <- sim[is.finite(sim)]
  hist_obj <- .audit_binned_hist_layer(
    if (length(sim) >= 1L) sim else as.numeric(observed),
    x_label = x_label, y_label = "Simulated frequency",
    min_bins = 8L, max_bins = 25L, opacity = 0.75, num_fmt = ".4f"
  )

  obs_rule <- jaspGraphsNg::vl_chart(data.frame(obs = as.numeric(observed))) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 2, color = "#2563EB", clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("obs", title = x_label))

  lbl <- jaspGraphsNg::vl_chart(data.frame(
    obs = as.numeric(observed), y = max(1.0, max(hist_obj$df$count)) * 0.92,
    txt = sprintf("Observed = %.3f", as.numeric(observed)), stringsAsFactors = FALSE
  )) |>
    jaspGraphsNg::vl_mark_text(align = "right", dx = -6, color = "#2563EB", fontWeight = "bold", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("obs", title = x_label),
      y = jaspGraphsNg::vl_q("y", title = "Simulated frequency"),
      text = jaspGraphsNg::vl_text("txt")
    )

  jaspGraphsNg::vl_layer(hist_obj$bars, obs_rule, lbl) |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
}

.plot_number_bunching_values <- function(unique_values, unique_counts,
                                         value_label = "Value", no_heads = 0L) {
  vals <- as.numeric(unique_values); cnts <- as.integer(unique_counts)
  ok <- is.finite(vals) & is.finite(cnts)
  if (!any(ok)) return(NULL)
  vals <- vals[ok]; cnts <- cnts[ok]

  bars <- jaspGraphsNg::vl_chart(data.frame(x = vals, y = cnts)) |>
    jaspGraphsNg::vl_mark_bar(size = if (length(vals) > 80L) 3 else 6, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = value_label),
      y = jaspGraphsNg::vl_q("y", title = "Frequency"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x:Q", title = value_label, format = ".4g"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Frequency", format = ",.0f")
      )
    )

  layers <- list(bars)
  nh <- as.integer(no_heads)
  if (nh > 0L && length(vals) > 0L) {
    ord <- order(-cnts, vals)[seq_len(min(nh, length(vals)))]
    layers[[2L]] <- jaspGraphsNg::vl_chart(data.frame(
      x = vals[ord], y = cnts[ord], lbl = format(vals[ord], trim = TRUE, digits = 6),
      stringsAsFactors = FALSE
    )) |>
      jaspGraphsNg::vl_mark_text(dy = -8, fontSize = 11, fontWeight = "bold", clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("x", title = value_label),
        y = jaspGraphsNg::vl_q("y", title = "Frequency"),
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

  jaspGraphsNg::jg_forest_plot(
    labels          = groups,
    estimates       = parity,
    ci_lower        = lo,
    ci_upper        = hi,
    zero_line       = TRUE,
    reference_value = if (isTRUE(show_80_rule)) c(1.0, 0.8) else 1.0,
    value_label     = sprintf("Parity (%s ratio vs. %s)", metric_title, privileged),
    label_title     = "Group",
    interval_label  = "",
    width           = 460L,
    height          = max(180L, as.integer(42L * length(groups)))
  )
}

.plot_fairness_posterior <- function(mf_bayes, privileged) {
  if (is.null(mf_bayes) || is.null(mf_bayes$odds.ratio)) return(NULL)
  unpriv <- as.character(mf_bayes$unprivileged)
  if (length(unpriv) < 1L) return(NULL)

  bounds <- lapply(unpriv, function(g) mf_bayes$odds.ratio[[g]]$density)
  xmins  <- unlist(lapply(bounds, function(d) if (!is.null(d)) d$xmin))
  xmaxs  <- unlist(lapply(bounds, function(d) if (!is.null(d)) d$xmax))
  lo <- if (length(xmins) > 0L) min(xmins, na.rm = TRUE) else -2.0
  hi <- if (length(xmaxs) > 0L) max(xmaxs, na.rm = TRUE) else 2.0
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) { lo <- -2.0; hi <- 2.0 }
  grid <- seq(lo, hi, length.out = 240L)

  rows_list <- list()
  order_vec <- character(0)
  d1 <- mf_bayes$odds.ratio[[unpriv[1L]]]$density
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
    width = 480L, height = 320L, show_legend = TRUE
  )
}

.plot_fairness_workflow <- function(selected_measure, active_path) {
  nodes <- data.frame(
    id    = c("q1", "pp", "q2", "eo", "q3", "q4c", "ap", "q4a", "q4b",
              "prp", "tprp", "sp", "npvp", "fprp", "fnrp"),
    x     = c(5.0, 1.2, 6.5, 9.2, 4.5, 7.8, 5.8, 2.2, 4.2,
              1.2, 2.8, 4.3, 5.8, 7.4, 9.0),
    y     = c(9.0, 6.8, 6.8, 4.8, 4.8, 3.0, 2.8, 2.8, 2.8,
              0.8, 0.8, 0.8, 0.8, 0.8, 0.8),
    label = c("Ground truth relevant?", "Disparate Impact", "Classification focus?",
              "Equalized Odds", "Correct: Which class?", "Incorrect: Costly error?",
              "Accuracy Parity", "Positive: Costly error?", "Negative: Costly error?",
              "Predictive Rate Parity", "Equal Opportunity", "Specificity Parity",
              "NPV Parity", "FPR Parity", "FNR Parity"),
    stringsAsFactors = FALSE
  )
  edges <- data.frame(
    src = c("q1", "q1", "q2", "q2", "q2", "q3", "q3", "q3", "q4a", "q4a", "q4b", "q4b", "q4c", "q4c"),
    dst = c("pp", "q2", "q3", "q4c", "eo", "q4a", "q4b", "ap", "prp", "tprp", "sp", "npvp", "fprp", "fnrp"),
    lbl = c("No", "Yes", "Correct", "Incorrect", "Both", "Positive", "Negative", "Both", "FP", "FN", "FP", "FN", "FP", "FN"),
    tag = c("q1_no", "q1_yes", "q2_correct", "q2_incorrect", "q2_both",
            "q3_pos", "q3_neg", "q3_both", "q4a_fp", "q4a_fn",
            "q4b_fp", "q4b_fn", "q4c_fp", "q4c_fn"),
    stringsAsFactors = FALSE
  )

  active_edges <- edges$tag %in% active_path
  active_nodes <- unique(c("q1", selected_measure, edges$src[active_edges], edges$dst[active_edges]))

  pos_x <- stats::setNames(nodes$x, nodes$id)
  pos_y <- stats::setNames(nodes$y, nodes$id)
  e_df <- data.frame(
    x = unname(pos_x[edges$src]), y = unname(pos_y[edges$src]),
    x2 = unname(pos_x[edges$dst]), y2 = unname(pos_y[edges$dst]),
    mx = 0.5 * (unname(pos_x[edges$src]) + unname(pos_x[edges$dst])),
    my = 0.5 * (unname(pos_y[edges$src]) + unname(pos_y[edges$dst])),
    lbl = edges$lbl, state = ifelse(active_edges, "Selected", "Ignored"),
    stringsAsFactors = FALSE
  )
  n_df <- data.frame(
    id = nodes$id, x = nodes$x, y = nodes$y, label = nodes$label,
    state = ifelse(nodes$id %in% active_nodes, "Selected", "Ignored"),
    stringsAsFactors = FALSE
  )

  state_order  <- c("Selected", "Ignored")
  state_colors <- c("#1D4ED8", "#CBD5E1")
  col_enc <- jaspGraphsNg::vl_n(
    "state", title = "Path", sort = state_order,
    scale  = jaspGraphsNg::jg_discrete_color_scale(state_order, custom_colors = state_colors),
    legend = jaspGraphsNg::vl_legend(title = "Path")
  )
  x_sc <- jaspGraphsNg::vl_scale(domain = c(0, 10.2))
  y_sc <- jaspGraphsNg::vl_scale(domain = c(0, 10.0))

  segs <- jaspGraphsNg::vl_chart(e_df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", axis = NULL, scale = x_sc),
      y = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
      x2 = jaspGraphsNg::vl_field("x2"), y2 = jaspGraphsNg::vl_field("y2"), color = col_enc
    )

  e_lbl <- jaspGraphsNg::vl_chart(e_df) |>
    jaspGraphsNg::vl_mark_text(fontSize = 9, dy = -6, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("mx", axis = NULL, scale = x_sc),
      y = jaspGraphsNg::vl_q("my", axis = NULL, scale = y_sc),
      text = jaspGraphsNg::vl_text("lbl")
    )

  boxes <- jaspGraphsNg::vl_chart(n_df) |>
    jaspGraphsNg::vl_mark_point(shape = "square", filled = TRUE, size = 480, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", axis = NULL, scale = x_sc),
      y = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
      color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("label:N", title = "Step"),
        jaspGraphsNg::vl_tooltip("state:N", title = "Path")
      )
    )

  n_lbl <- jaspGraphsNg::vl_chart(n_df) |>
    jaspGraphsNg::vl_mark_text(fontSize = 10, dy = 18, fontWeight = "bold", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", axis = NULL, scale = x_sc),
      y = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
      text = jaspGraphsNg::vl_text("label")
    )

  jaspGraphsNg::vl_layer(segs, e_lbl, boxes, n_lbl) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 620L, height = 440L)
}
