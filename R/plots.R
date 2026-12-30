# Theme-free Vega-Lite v6 plot builders for `jaspAuditNg` using `jaspGraphsNg`.
#
# Invariants enforced on every builder:
# - Theme-free (zero hardcoded fonts/backgrounds; zero `jasp_zoom`).
# - `clip = TRUE` on all curves, bars, points, rules, ribbons, and text marks.
# - `vl_text()` for text channels (NEVER `vl_t()`, which is temporal!).
# - `vl_field()` for `x2`/`y2` secondary channels.
# - `as.list()` on 1-element `vl_scale(domain = ..., range = ...)`.
# - Consistent axis titles and shared color scales/legends across `vl_layer()`.
# - Lazy `data.frame` inside `vl_chart()` for automatic Arrow sidecar offload.

# ---------------------------------------------------------------------------
# 1. Book Values Distribution Histogram + Summary Markers
# ---------------------------------------------------------------------------

.plot_book_distribution <- function(values, mean_val, sd_val, quartiles,
                                    value_label = "Book value") {
  vals <- as.numeric(values)
  vals <- vals[is.finite(vals)]
  if (length(vals) < 1L) return(NULL)

  n_bins <- min(20L, max(5L, as.integer(sqrt(length(vals)))))
  be <- jaspGraphsNg::jg_histogram_bin_edges(
    vals,
    bin_width_type = "manual",
    manual_bins    = n_bins,
    use_pretty     = FALSE
  )
  edges <- be$edges
  if (length(edges) < 2L || edges[length(edges)] <= edges[1L]) {
    v0 <- vals[1L]
    edges <- c(v0 - 0.5, v0 + 0.5)
  }
  h <- graphics::hist(vals, breaks = edges, plot = FALSE, right = TRUE, include.lowest = TRUE)
  hist_df <- data.frame(
    bin_start = as.numeric(edges[-length(edges)]),
    bin_end   = as.numeric(edges[-1L]),
    count     = as.numeric(h$counts)
  )

  bars <- jaspGraphsNg::vl_chart(hist_df) |>
    jaspGraphsNg::vl_mark_bar(opacity = 0.72, color = "#94A3B8", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("bin_start", bin = list(binned = TRUE), title = value_label),
      x2      = jaspGraphsNg::vl_field("bin_end"),
      y       = jaspGraphsNg::vl_q("count", title = "Frequency"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("bin_start:Q", title = "From", format = ",.2f"),
        jaspGraphsNg::vl_tooltip("bin_end:Q", title = "To", format = ",.2f"),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Frequency", format = ",.0f")
      )
    )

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
        "stat",
        title  = "Summary",
        sort   = stat_order,
        scale  = jaspGraphsNg::vl_scale(domain = as.list(stat_order), range = as.list(stat_colors)),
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

  dist_col <- character(0)
  seg_col  <- character(0)
  s_col    <- numeric(0)
  e_col    <- numeric(0)
  for (i in seq_len(n_items)) {
    nv <- as.numeric(sample_sizes[i])
    kv <- max(0.0, min(nv, as.numeric(expected_errors[i])))
    dist_col <- c(dist_col, names_vec[i], names_vec[i])
    seg_col  <- c(seg_col, "Expected errors", "Expected error-free")
    s_col    <- c(s_col, 0.0, kv)
    e_col    <- c(e_col, kv, nv)
  }
  df <- data.frame(
    dist    = dist_col,
    segment = seg_col,
    start   = s_col,
    end     = e_col,
    stringsAsFactors = FALSE
  )
  seg_order  <- c("Expected errors", "Expected error-free")
  seg_colors <- c("#EF4444", "#22C55E")

  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y       = jaspGraphsNg::vl_n("dist", sort = names_vec, title = NULL),
      x       = jaspGraphsNg::vl_q("start", title = "Minimum sample size"),
      x2      = jaspGraphsNg::vl_field("end"),
      color   = jaspGraphsNg::vl_n(
        "segment",
        title  = "Composition",
        sort   = seg_order,
        scale  = jaspGraphsNg::vl_scale(domain = as.list(seg_order), range = as.list(seg_colors)),
        legend = jaspGraphsNg::vl_legend(title = "Composition")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("dist:N", title = "Distribution"),
        jaspGraphsNg::vl_tooltip("segment:N", title = "Segment"),
        jaspGraphsNg::vl_tooltip("end:Q", title = "Value", format = ",.2f")
      )
    )

  lbl_df <- data.frame(
    dist = names_vec,
    n    = as.numeric(sample_sizes),
    txt  = as.character(as.integer(round(sample_sizes))),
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
  colors <- c("#22C55E", "#F59E0B", "#EA580C", "#EF4444")[seq_along(labels)]

  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y       = jaspGraphsNg::vl_n("errors", sort = labels, title = "Expected errors"),
      x       = jaspGraphsNg::vl_q("n", title = "Minimum sample size"),
      color   = jaspGraphsNg::vl_n(
        "errors",
        scale  = jaspGraphsNg::vl_scale(domain = as.list(labels), range = as.list(colors)),
        legend = NULL
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("errors:N", title = "Expected errors"),
        jaspGraphsNg::vl_tooltip("n:Q", title = "Minimum sample size", format = ",.0f")
      )
    )

  lbls <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_text(align = "left", dx = 5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y    = jaspGraphsNg::vl_n("errors", sort = labels, title = "Expected errors"),
      x    = jaspGraphsNg::vl_q("n", title = "Minimum sample size"),
      text = jaspGraphsNg::vl_text("txt")
    )

  jaspGraphsNg::vl_layer(bars, lbls) |>
    jaspGraphsNg::vl_properties(width = 420L, height = 220L)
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
  if (likelihood %in% c("binomial", "hypergeometric")) {
    k_max <- min(k_max, n_int)
  }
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
  region <- ifelse(ks <= k_tol, "Tolerable (\u2264 x)", "Intolerable (> x)")
  df <- data.frame(k = ks, prob = pmf, region = region, stringsAsFactors = FALSE)
  reg_order  <- c("Tolerable (\u2264 x)", "Intolerable (> x)")
  reg_colors <- c("#EF4444", "#94A3B8")

  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_o("k", title = "Number of misstatements (k)"),
      y       = jaspGraphsNg::vl_q("prob", title = "Probability"),
      color   = jaspGraphsNg::vl_n(
        "region",
        title  = "Region",
        sort   = reg_order,
        scale  = jaspGraphsNg::vl_scale(domain = as.list(reg_order), range = as.list(reg_colors)),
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
  p_desc <- prior_obj$description
  post_desc <- if (!is.null(posterior_obj) && isTRUE(show_posterior)) posterior_obj$description else NULL
  dens_type <- as.character(p_desc$density %||% "beta")[1L]

  # Discrete Beta-Binomial case
  if (identical(dens_type, "beta-binomial")) {
    N_pr <- max(1L, as.integer(round(prior_obj$N.units %||% N_units %||% 100L)))
    a0 <- as.numeric(p_desc$alpha)
    b0 <- as.numeric(p_desc$beta)
    mat_val <- if (!is.null(materiality) && is.finite(materiality) && materiality > 0) materiality else 0.25
    k_max <- min(N_pr, max(15L, as.integer(ceiling(mat_val * N_pr * 2.5))))
    if (!is.null(post_desc) && !identical(post_desc$density, "MCMC")) {
      ub_po <- suppressWarnings(as.numeric(posterior_obj$statistics$ub))
      if (is.finite(ub_po)) {
        k_max <- min(N_pr, max(k_max, as.integer(ceiling(ub_po * N_pr * 1.5)) + 5L))
      }
    }
    step <- max(1L, as.integer(k_max %/% 60L))
    ks <- seq.int(0L, k_max, by = step)
    pr_pmf <- extraDistr::dbbinom(ks, size = N_pr, alpha = a0, beta = b0)
    pr_pmf[!is.finite(pr_pmf)] <- 0.0
    df_list <- list(data.frame(k = ks, prob = pr_pmf, dist = "Prior", stringsAsFactors = FALSE))
    order_vec <- "Prior"
    if (!is.null(post_desc) && !identical(post_desc$density, "MCMC")) {
      n_seen <- as.integer(round(post_desc$n %||% 0L))
      x_seen <- as.integer(round(post_desc$x %||% 0L))
      N_rem  <- max(1L, N_pr - n_seen)
      a1 <- as.numeric(post_desc$alpha)
      b1 <- as.numeric(post_desc$beta)
      po_pmf <- ifelse(ks >= x_seen & (ks - x_seen) <= N_rem,
                       extraDistr::dbbinom(pmax(0L, ks - x_seen), size = N_rem, alpha = a1, beta = b1),
                       0.0)
      po_pmf[!is.finite(po_pmf)] <- 0.0
      df_list[[2L]] <- data.frame(k = ks, prob = po_pmf, dist = "Posterior", stringsAsFactors = FALSE)
      order_vec <- c("Prior", "Posterior")
    }
    df <- do.call(rbind, df_list)
    dash_range <- if (length(order_vec) == 1L) list(c(5, 4)) else list(c(5, 4), c(1, 0))
    col_range  <- if (length(order_vec) == 1L) as.list("#64748B") else as.list(c("#64748B", "#1D4ED8"))
    main_layer <- jaspGraphsNg::vl_chart(df) |>
      jaspGraphsNg::vl_mark_line(point = TRUE, strokeWidth = 2, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("k", title = "Population misstatements (K)"),
        y = jaspGraphsNg::vl_q("prob", title = "Probability"),
        color = jaspGraphsNg::vl_n(
          "dist",
          title  = "Distribution",
          sort   = order_vec,
          scale  = jaspGraphsNg::vl_scale(domain = as.list(order_vec), range = col_range),
          legend = jaspGraphsNg::vl_legend(title = "Distribution")
        ),
        strokeDash = jaspGraphsNg::vl_n(
          "dist",
          title  = "Distribution",
          sort   = order_vec,
          scale  = jaspGraphsNg::vl_scale(domain = as.list(order_vec), range = dash_range),
          legend = jaspGraphsNg::vl_legend(title = "Distribution")
        ),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("dist:N", title = "Distribution"),
          jaspGraphsNg::vl_tooltip("k:Q", title = "K"),
          jaspGraphsNg::vl_tooltip("prob:Q", title = "Probability", format = ".4f")
        )
      )
    layers <- list(main_layer)
    if (!is.null(materiality) && is.finite(materiality) && materiality > 0) {
      k_m <- as.numeric(ceiling(materiality * N_pr))
      rule_layer <- jaspGraphsNg::vl_chart(data.frame(k_m = k_m)) |>
        jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#DC2626", clip = TRUE) |>
        jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("k_m", title = "Population misstatements (K)"))
      layers[[2L]] <- rule_layer
    }
    return(
      do.call(jaspGraphsNg::vl_layer, layers) |>
        jaspGraphsNg::vl_resolve_scale(color = "shared") |>
        jaspGraphsNg::vl_resolve_legend(color = "shared") |>
        jaspGraphsNg::vl_properties(width = 480L, height = 320L)
    )
  }

  # Continuous density: Beta, Gamma, or MCMC
  x_upper <- 1.0
  if (!is.null(materiality) && is.finite(materiality) && materiality > 0) {
    x_upper <- min(1.0, max(0.05, materiality * 3.0))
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
  a0 <- as.numeric(p_desc$alpha)
  b0 <- as.numeric(p_desc$beta)
  pr_y <- if (identical(dens_type, "gamma")) {
    if (b0 > 0) stats::dgamma(grid, shape = a0, rate = b0) else rep(0.0, length(grid))
  } else {
    if (b0 > 0) stats::dbeta(grid, shape1 = a0, shape2 = b0) else rep(0.0, length(grid))
  }
  pr_y[!is.finite(pr_y)] <- 0.0

  po_y <- NULL
  if (!is.null(post_desc)) {
    if (identical(post_desc$density, "MCMC")) {
      if (!is.null(posterior_obj$fitted.density) &&
          is.numeric(posterior_obj$fitted.density$x) &&
          is.numeric(posterior_obj$fitted.density$y)) {
        po_y <- stats::approx(
          x = posterior_obj$fitted.density$x,
          y = posterior_obj$fitted.density$y,
          xout = grid,
          rule = 2
        )$y
      } else if (!is.null(posterior_obj$samples) && length(posterior_obj$samples) > 5L) {
        s_vec <- as.numeric(posterior_obj$samples)
        s_vec <- s_vec[is.finite(s_vec)]
        if (length(s_vec) > 5L && stats::sd(s_vec) > 1e-12) {
          kde <- jaspGraphsNg::jg_gaussian_kde(s_vec, n_grid = 256L)
          po_y <- stats::approx(x = kde$x, y = kde$y, xout = grid, rule = 2)$y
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

  # Use canonical jg_prior_and_posterior when show_info = TRUE and finite BF10 > 0
  if (isTRUE(show_info) && !is.null(po_y) && !is.null(posterior_obj)) {
    bf10 <- suppressWarnings(as.numeric(posterior_obj$hypotheses$bf.h1 %||% NA_real_))
    st <- posterior_obj$statistics
    med <- suppressWarnings(as.numeric(st$median %||% NA_real_))
    ci_lo <- suppressWarnings(as.numeric(st$lb %||% 0.0))
    ci_hi <- suppressWarnings(as.numeric(st$ub %||% NA_real_))
    if (is.finite(bf10) && bf10 > 0 && is.finite(ci_hi)) {
      hyp_label <- switch(as.character(alternative)[1L],
        "less"    = "less",
        "greater" = "greater",
        "two-sided"
      )
      null_pt <- if (!is.null(materiality) && is.finite(materiality) && materiality > 0) materiality else 0.0
      pr_m <- stats::approx(grid, pr_y, xout = null_pt, rule = 2)$y
      po_m <- stats::approx(grid, po_y, xout = null_pt, rule = 2)$y
      return(
        jaspGraphsNg::jg_prior_and_posterior(
          x                  = grid,
          prior_density      = pr_y,
          posterior_density  = po_y,
          bf10               = bf10,
          median             = if (is.finite(med)) med else NULL,
          ci_lower           = if (is.finite(ci_lo)) ci_lo else 0.0,
          ci_upper           = ci_hi,
          ci_level           = conf_level,
          prior_at_zero      = if (is.finite(pr_m)) pr_m else NULL,
          posterior_at_zero  = if (is.finite(po_m)) po_m else NULL,
          null_x             = null_pt,
          parameter_label    = "Population misstatement (\u03b8)",
          hypothesis         = hyp_label,
          bf_type            = "BF10",
          show_savage_dickey = identical(hyp_label, "two-sided")
        )
      )
    }
  }

  df_list <- list(data.frame(theta = grid, density = pr_y, dist = "Prior", stringsAsFactors = FALSE))
  order_vec <- "Prior"
  if (!is.null(po_y)) {
    df_list[[2L]] <- data.frame(theta = grid, density = po_y, dist = "Posterior", stringsAsFactors = FALSE)
    order_vec <- c("Prior", "Posterior")
  }
  df <- do.call(rbind, df_list)
  dash_range <- if (length(order_vec) == 1L) list(c(6, 4)) else list(c(6, 4), c(1, 0))
  col_range  <- if (length(order_vec) == 1L) as.list("#64748B") else as.list(c("#64748B", "#1D4ED8"))

  lines_layer <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("theta", title = "Population misstatement (\u03b8)"),
      y = jaspGraphsNg::vl_q("density", title = "Density"),
      color = jaspGraphsNg::vl_n(
        "dist",
        title  = "Distribution",
        sort   = order_vec,
        scale  = jaspGraphsNg::vl_scale(domain = as.list(order_vec), range = col_range),
        legend = jaspGraphsNg::vl_legend(title = "Distribution")
      ),
      strokeDash = jaspGraphsNg::vl_n(
        "dist",
        title  = "Distribution",
        sort   = order_vec,
        scale  = jaspGraphsNg::vl_scale(domain = as.list(order_vec), range = dash_range),
        legend = jaspGraphsNg::vl_legend(title = "Distribution")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("dist:N", title = "Distribution"),
        jaspGraphsNg::vl_tooltip("theta:Q", title = "\u03b8", format = ".4f"),
        jaspGraphsNg::vl_tooltip("density:Q", title = "Density", format = ".3f")
      )
    )

  layers <- list(lines_layer)
  if (!is.null(materiality) && is.finite(materiality) && materiality > 0 && materiality <= x_upper) {
    rule_layer <- jaspGraphsNg::vl_chart(data.frame(m = as.numeric(materiality))) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#DC2626", clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("m", title = "Population misstatement (\u03b8)"))
    layers[[2L]] <- rule_layer
  }

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
}

# ---------------------------------------------------------------------------
# 5. Prior / Posterior Predictive Distribution
# ---------------------------------------------------------------------------

.plot_predictive_dist <- function(dist_obj, size, title_prefix = "Prior") {
  size_i <- as.integer(round(as.numeric(size)))
  if (!is.finite(size_i) || size_i <= 0L || is.null(dist_obj)) return(NULL)

  # Use exact jfa::predict() PMF when size is manageable, else compute direct closed form
  pmf_df <- tryCatch({
    if (size_i <= 500L && (inherits(dist_obj, "jfaPrior") || inherits(dist_obj, "jfaPosterior"))) {
      pr <- stats::predict(dist_obj, n = size_i)
      probs <- as.numeric(pr)
      ks <- seq.int(0L, length(probs) - 1L)
      # Trim negligible tail beyond 99.9% cumulative probability for readability
      cs <- cumsum(ifelse(is.finite(probs), probs, 0.0))
      keep_max <- max(10L, min(length(ks), which(cs >= 0.999)[1L] %||% length(ks)))
      ks <- ks[seq_len(keep_max)]
      probs <- probs[seq_len(keep_max)]
      if (length(ks) > 60L) {
        idx <- unique(round(seq(1, length(ks), length.out = 60L)))
        ks <- ks[idx]
        probs <- probs[idx]
      }
      data.frame(k = ks, prob = ifelse(is.finite(probs), probs, 0.0))
    } else {
      desc <- dist_obj$description
      a <- as.numeric(desc$alpha)
      b <- as.numeric(desc$beta)
      lik <- as.character(dist_obj$likelihood %||% "binomial")[1L]
      if (identical(lik, "poisson")) {
        p_nb <- b / (b + size_i)
        mean_k <- a * size_i / max(1e-9, b)
        sd_k <- sqrt(max(1.0, mean_k * (1.0 + size_i / max(1e-9, b))))
        k_max <- min(size_i, max(10L, as.integer(ceiling(mean_k + 4.0 * sd_k))))
        step <- max(1L, as.integer(k_max %/% 50L))
        ks <- seq.int(0L, k_max, by = step)
        probs <- stats::dnbinom(ks, size = a, prob = p_nb)
      } else {
        k_max <- min(size_i, max(10L, as.integer(ceiling(extraDistr::qbbinom(0.995, size = size_i, alpha = a, beta = b)))))
        step <- max(1L, as.integer(k_max %/% 50L))
        ks <- seq.int(0L, k_max, by = step)
        probs <- extraDistr::dbbinom(ks, size = size_i, alpha = a, beta = b)
      }
      data.frame(k = ks, prob = ifelse(is.finite(probs), probs, 0.0))
    }
  }, error = function(e) NULL)

  if (is.null(pmf_df) || nrow(pmf_df) < 1L) return(NULL)

  jaspGraphsNg::vl_chart(pmf_df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_o("k", title = sprintf("Predicted misstatements (n = %d)", size_i)),
      y       = jaspGraphsNg::vl_q("prob", title = sprintf("%s predictive probability", title_prefix)),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("k:O", title = "Misstatements"),
        jaspGraphsNg::vl_tooltip("prob:Q", title = "Probability", format = ".4f")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 480L, height = 300L)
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
  scale_f <- if (identical(display, "amount") && is.finite(N_units) && N_units > 0) as.numeric(N_units) else 1.0
  is_amount <- identical(display, "amount") && is.finite(N_units) && N_units > 0

  target_mat <- if (!is.null(overall_materiality) && is.finite(overall_materiality)) overall_materiality else materiality
  bound_color <- if (!is.null(target_mat) && is.finite(target_mat)) {
    if (ub < target_mat) "#10B981" else "#EF4444"
  } else {
    "#0284C7"
  }
  prec_color <- if (!is.null(min_precision) && is.finite(min_precision)) {
    if (precision <= min_precision) "#10B981" else "#EF4444"
  } else {
    "#0284C7"
  }

  labels <- c("Most likely error", "Upper bound")
  vals   <- c(mle * scale_f, ub * scale_f)
  colors <- c("#0284C7", bound_color)

  if (!is.null(materiality) && is.finite(materiality)) {
    labels <- c(labels, "Performance materiality")
    vals   <- c(vals, materiality * scale_f)
    colors <- c(colors, "#F59E0B")
  }
  if (!is.null(overall_materiality) && is.finite(overall_materiality)) {
    labels <- c(labels, "Overall materiality")
    vals   <- c(vals, overall_materiality * scale_f)
    colors <- c(colors, "#D97706")
  }
  if (!is.null(min_precision) && is.finite(min_precision)) {
    labels <- c(labels, "Obtained precision", "Minimum precision")
    vals   <- c(vals, precision * scale_f, min_precision * scale_f)
    colors <- c(colors, prec_color, "#F59E0B")
  }

  if (any(!is.finite(vals))) return(NULL)
  txt_labels <- if (is_amount) sprintf("%.0f", vals) else sprintf("%.2f%%", vals * 100)
  x_title <- if (is_amount) "Monetary value" else "Misstatement proportion"

  df <- data.frame(
    label = labels,
    value = vals,
    text  = txt_labels,
    stringsAsFactors = FALSE
  )

  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y       = jaspGraphsNg::vl_n("label", sort = rev(labels), title = NULL),
      x       = jaspGraphsNg::vl_q("value", title = x_title),
      color   = jaspGraphsNg::vl_n(
        "label",
        scale  = jaspGraphsNg::vl_scale(domain = as.list(labels), range = as.list(colors)),
        legend = NULL
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("label:N", title = "Quantity"),
        jaspGraphsNg::vl_tooltip("text:N", title = "Value")
      )
    )

  txt <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_text(align = "left", dx = 5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y    = jaspGraphsNg::vl_n("label", sort = rev(labels), title = NULL),
      x    = jaspGraphsNg::vl_q("value", title = x_title),
      text = jaspGraphsNg::vl_text("text")
    )

  jaspGraphsNg::vl_layer(bars, txt) |>
    jaspGraphsNg::vl_properties(width = 480L, height = max(200L, as.integer(42L * length(labels))))
}

# ---------------------------------------------------------------------------
# 7. Estimates Interval Plot (Population + Optional Strata)
# ---------------------------------------------------------------------------

.plot_estimates <- function(labels, estimates, lowers, uppers, materiality = NULL) {
  ok <- is.finite(estimates) & is.finite(lowers) & is.finite(uppers)
  if (!any(ok)) return(NULL)
  labels    <- as.character(labels[ok])
  estimates <- as.numeric(estimates[ok])
  lowers    <- as.numeric(lowers[ok])
  uppers    <- as.numeric(uppers[ok])

  df <- data.frame(
    label = labels,
    est   = estimates,
    lo    = lowers,
    hi    = uppers,
    stringsAsFactors = FALSE
  )

  whisk <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y  = jaspGraphsNg::vl_n("label", sort = labels, title = NULL),
      x  = jaspGraphsNg::vl_q("lo", title = "Misstatement"),
      x2 = jaspGraphsNg::vl_field("hi")
    )

  pts <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 80, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y       = jaspGraphsNg::vl_n("label", sort = labels, title = NULL),
      x       = jaspGraphsNg::vl_q("est", title = "Misstatement"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("label:N", title = "Group"),
        jaspGraphsNg::vl_tooltip("est:Q", title = "Estimate", format = ".4f"),
        jaspGraphsNg::vl_tooltip("lo:Q", title = "Lower", format = ".4f"),
        jaspGraphsNg::vl_tooltip("hi:Q", title = "Upper", format = ".4f")
      )
    )

  layers <- list(whisk, pts)
  if (!is.null(materiality) && is.finite(materiality) && materiality > 0 && materiality < 1) {
    m_rule <- jaspGraphsNg::vl_chart(data.frame(m = as.numeric(materiality))) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#DC2626", clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("m", title = "Misstatement"))
    layers[[3L]] <- m_rule
  }

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_properties(width = 460L, height = max(180L, as.integer(45L * length(labels))))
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
  bv <- as.numeric(book_values)
  av <- as.numeric(audit_values)
  ok <- is.finite(bv) & is.finite(av)
  if (!any(ok)) return(NULL)
  bv <- bv[ok]
  av <- av[ok]

  status <- ifelse(abs(bv - av) > 1e-12, "Misstated", "Correct")
  df <- data.frame(book = bv, audit = av, status = status, stringsAsFactors = FALSE)
  if (!is.null(item_ids) && length(item_ids) == length(ok)) {
    df$item_id <- as.character(item_ids[ok])
  }
  has_sel <- !is.null(row_ids) && length(row_ids) == length(ok)
  if (has_sel) {
    df[["_row_id"]] <- as.integer(row_ids[ok])
  }

  lo <- min(c(bv, av))
  hi <- max(c(bv, av))
  if (hi <= lo) {
    lo <- lo - 1.0
    hi <- hi + 1.0
  }
  diag_df <- data.frame(x = c(lo, hi), y = c(lo, hi))
  diag_layer <- jaspGraphsNg::vl_chart(diag_df) |>
    jaspGraphsNg::vl_mark_line(strokeDash = c(5, 4), color = "#64748B", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = book_label),
      y = jaspGraphsNg::vl_q("y", title = audit_label)
    )

  st_order  <- c("Correct", "Misstated")
  st_colors <- c("#64748B", "#DC2626")
  tt <- list(
    jaspGraphsNg::vl_tooltip("book:Q", title = book_label, format = ",.2f"),
    jaspGraphsNg::vl_tooltip("audit:Q", title = audit_label, format = ",.2f"),
    jaspGraphsNg::vl_tooltip("status:N", title = "Status")
  )
  if ("item_id" %in% names(df)) {
    tt <- c(list(jaspGraphsNg::vl_tooltip("item_id:N", title = "ID")), tt)
  }

  col_enc <- jaspGraphsNg::vl_n(
    "status",
    title  = "Status",
    sort   = st_order,
    scale  = jaspGraphsNg::vl_scale(domain = as.list(st_order), range = as.list(st_colors)),
    legend = jaspGraphsNg::vl_legend(title = "Status")
  )

  if (has_sel) {
    pts <- jaspGraphsNg::vl_chart(df) |>
      jaspGraphsNg::vl_mark_circle(size = 60, clip = TRUE) |>
      jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points()) |>
      jaspGraphsNg::vl_encode(
        x       = jaspGraphsNg::vl_q("book", title = book_label),
        y       = jaspGraphsNg::vl_q("audit", title = audit_label),
        color   = col_enc,
        opacity = jaspGraphsNg::vl_cond("jasp_select", 0.9, 0.25),
        tooltip = tt
      )
  } else {
    pts <- jaspGraphsNg::vl_chart(df) |>
      jaspGraphsNg::vl_mark_circle(size = 60, opacity = 0.85, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = jaspGraphsNg::vl_q("book", title = book_label),
        y       = jaspGraphsNg::vl_q("audit", title = audit_label),
        color   = col_enc,
        tooltip = tt
      )
  }

  layers <- list(diag_layer, pts)

  if (isTRUE(show_correlation) && length(bv) >= 2L && stats::sd(bv) > 0) {
    fit <- stats::lm(av ~ bv)
    co  <- stats::coef(fit)
    r_val <- if (stats::sd(av) > 0) suppressWarnings(stats::cor(bv, av)) else 0.0
    if (!is.finite(r_val)) r_val <- 0.0
    reg_df <- data.frame(x = c(lo, hi), y = as.numeric(co[1L] + co[2L] * c(lo, hi)))
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(reg_df) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 2, color = "#1D4ED8", clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("x", title = book_label),
        y = jaspGraphsNg::vl_q("y", title = audit_label)
      )
    ann_df <- data.frame(
      x   = lo + 0.05 * (hi - lo),
      y   = hi - 0.08 * (hi - lo),
      txt = sprintf("r = %.3f", r_val),
      stringsAsFactors = FALSE
    )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(ann_df) |>
      jaspGraphsNg::vl_mark_text(align = "left", fontSize = 13, fontWeight = "bold", clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x    = jaspGraphsNg::vl_q("x", title = book_label),
        y    = jaspGraphsNg::vl_q("y", title = audit_label),
        text = jaspGraphsNg::vl_text("txt")
      )
  }

  if (isTRUE(show_ids) && ("item_id" %in% names(df))) {
    mis_df <- df[df$status == "Misstated", , drop = FALSE]
    if (nrow(mis_df) > 0L) {
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(mis_df) |>
        jaspGraphsNg::vl_mark_text(align = "left", dx = 6, dy = -4, fontSize = 10, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x    = jaspGraphsNg::vl_q("book", title = book_label),
          y    = jaspGraphsNg::vl_q("audit", title = audit_label),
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

  if (is.null(extra_series) || length(extra_series) == 0L) {
    ok <- is.finite(bfs) & bfs > 0
    if (sum(ok) >= 2L) {
      bft <- switch(as.character(bf_type)[1L],
        "BF01"    = "BF01",
        "logBF10" = "LogBF10",
        "LogBF10" = "LogBF10",
        "BF10"
      )
      return(
        jaspGraphsNg::jg_bf_sequential(
          n                   = ns[ok],
          bf10                = bfs[ok],
          hypothesis          = hypothesis,
          bf_type             = bft,
          show_evidence_bands = TRUE
        )
      )
    }
  }

  series_map <- c(list(`User prior` = bfs), extra_series %||% list())
  order_vec  <- names(series_map)
  rows_list  <- list()
  is_log <- identical(bf_type, "logBF10") || identical(bf_type, "LogBF10")
  for (lbl in order_vec) {
    arr <- as.numeric(series_map[[lbl]])
    k_len <- min(length(ns), length(arr))
    if (k_len < 1L) next
    sub_n <- ns[seq_len(k_len)]
    sub_b <- arr[seq_len(k_len)]
    ok <- is.finite(sub_b) & sub_b > 0
    if (!any(ok)) next
    val <- if (identical(bf_type, "BF01")) {
      1.0 / sub_b[ok]
    } else if (is_log) {
      log(sub_b[ok])
    } else {
      sub_b[ok]
    }
    ok2 <- is.finite(val)
    if (any(ok2)) {
      rows_list[[length(rows_list) + 1L]] <- data.frame(
        n      = sub_n[ok][ok2],
        bf     = val[ok2],
        series = rep(lbl, sum(ok2)),
        stringsAsFactors = FALSE
      )
    }
  }
  df <- if (length(rows_list) > 0L) {
    do.call(rbind, rows_list)
  } else {
    data.frame(n = 1L, bf = if (is_log) 0.0 else 1.0, series = "User prior", stringsAsFactors = FALSE)
  }
  y_title <- .audit_bf_title(bf_type)
  y_scale <- if (is_log) jaspGraphsNg::vl_scale(type = "linear") else jaspGraphsNg::vl_scale(type = "log")

  line_layer <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("n", title = "Sample size (n)"),
      y     = jaspGraphsNg::vl_q("bf", title = y_title, scale = y_scale),
      color = jaspGraphsNg::vl_n(
        "series",
        title  = "Prior",
        sort   = order_vec,
        legend = jaspGraphsNg::vl_legend(title = "Prior")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("series:N", title = "Prior"),
        jaspGraphsNg::vl_tooltip("n:Q", title = "n"),
        jaspGraphsNg::vl_tooltip("bf:Q", title = y_title, format = ".3g")
      )
    )

  ref_val <- if (is_log) 0.0 else 1.0
  ref_layer <- jaspGraphsNg::vl_chart(data.frame(y = ref_val)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#64748B", clip = TRUE) |>
    jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("y", title = y_title, scale = y_scale))

  jaspGraphsNg::vl_layer(ref_layer, line_layer) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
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

  df_list <- list(data.frame(x = grid, y = po_y, type = "Posterior", stringsAsFactors = FALSE))
  order_vec <- "Posterior"
  if (has_prior) {
    pr_y <- extraDistr::dlst(grid, df = pr$nu, mu = pr$mu, sigma = pr$sigma)
    pr_y[!is.finite(pr_y)] <- 0.0
    df_list[[2L]] <- data.frame(x = grid, y = pr_y, type = "Prior", stringsAsFactors = FALSE)
    order_vec <- c("Posterior", "Prior")
  }
  df <- do.call(rbind, df_list)
  dash_range <- if (length(order_vec) == 1L) list(c(1, 0)) else list(c(1, 0), c(6, 4))
  col_range  <- if (length(order_vec) == 1L) as.list("#1D4ED8") else as.list(c("#1D4ED8", "#64748B"))

  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = "True population value"),
      y = jaspGraphsNg::vl_q("y", title = "Density"),
      color = jaspGraphsNg::vl_n(
        "type",
        title  = "Distribution",
        sort   = order_vec,
        scale  = jaspGraphsNg::vl_scale(domain = as.list(order_vec), range = col_range),
        legend = jaspGraphsNg::vl_legend(title = "Distribution")
      ),
      strokeDash = jaspGraphsNg::vl_n(
        "type",
        title  = "Distribution",
        sort   = order_vec,
        scale  = jaspGraphsNg::vl_scale(domain = as.list(order_vec), range = dash_range),
        legend = jaspGraphsNg::vl_legend(title = "Distribution")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("type:N", title = "Distribution"),
        jaspGraphsNg::vl_tooltip("x:Q", title = "Value", format = ",.2f"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Density", format = ".4g")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
}

# ---------------------------------------------------------------------------
# 11. Benford's Law Plots (Observed vs Expected & Dirichlet BF Robustness)
# ---------------------------------------------------------------------------

.plot_benford_observed_expected <- function(digits, obs_props, exp_props,
                                            lb = NULL, ub = NULL,
                                            deviation = NULL,
                                            reference_label = "Benford's law",
                                            digit_label = "Leading digit") {
  d_strs <- as.character(digits)
  has_dev <- !is.null(deviation) && any(isTRUE(deviation) | as.logical(deviation))
  bar_cat <- if (has_dev) ifelse(as.logical(deviation), "Deviation", "Expected") else rep("Expected", length(d_strs))

  df_bars <- data.frame(
    digit    = d_strs,
    observed = as.numeric(obs_props),
    expected = as.numeric(exp_props),
    category = bar_cat,
    stringsAsFactors = FALSE
  )
  df_obs <- data.frame(
    digit    = d_strs,
    observed = as.numeric(obs_props),
    expected = as.numeric(exp_props),
    category = rep("Observed", length(d_strs)),
    stringsAsFactors = FALSE
  )

  cat_order  <- if (has_dev) c("Expected", "Deviation", "Observed") else c("Expected", "Observed")
  cat_colors <- if (has_dev) c("#94A3B8", "#DC2626", "#2563EB") else c("#94A3B8", "#2563EB")

  col_enc <- jaspGraphsNg::vl_n(
    "category",
    title  = "Series",
    sort   = cat_order,
    scale  = jaspGraphsNg::vl_scale(domain = as.list(cat_order), range = as.list(cat_colors)),
    legend = jaspGraphsNg::vl_legend(title = "Series")
  )

  bars <- jaspGraphsNg::vl_chart(df_bars) |>
    jaspGraphsNg::vl_mark_bar(opacity = 0.65, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_o("digit", sort = d_strs, title = digit_label),
      y       = jaspGraphsNg::vl_q("expected", title = "Relative frequency"),
      color   = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("digit:O", title = digit_label),
        jaspGraphsNg::vl_tooltip("expected:Q", title = reference_label, format = ".4f"),
        jaspGraphsNg::vl_tooltip("observed:Q", title = "Observed", format = ".4f")
      )
    )

  obs_line <- jaspGraphsNg::vl_chart(df_obs) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_o("digit", sort = d_strs, title = digit_label),
      y     = jaspGraphsNg::vl_q("observed", title = "Relative frequency"),
      color = col_enc
    )

  obs_pts <- jaspGraphsNg::vl_chart(df_obs) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = if (length(digits) <= 15L) 60 else 25, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_o("digit", sort = d_strs, title = digit_label),
      y       = jaspGraphsNg::vl_q("observed", title = "Relative frequency"),
      color   = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("digit:O", title = digit_label),
        jaspGraphsNg::vl_tooltip("observed:Q", title = "Observed", format = ".4f"),
        jaspGraphsNg::vl_tooltip("expected:Q", title = reference_label, format = ".4f")
      )
    )

  layers <- list(bars)
  if (!is.null(lb) && !is.null(ub) && length(lb) == length(digits)) {
    ci_df <- data.frame(
      digit = d_strs,
      lb    = as.numeric(lb),
      ub    = as.numeric(ub),
      stringsAsFactors = FALSE
    )
    ci_df <- ci_df[is.finite(ci_df$lb) & is.finite(ci_df$ub), , drop = FALSE]
    if (nrow(ci_df) > 0L) {
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(ci_df) |>
        jaspGraphsNg::vl_mark_rule(strokeWidth = 1.4, color = "#1E293B", clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x  = jaspGraphsNg::vl_o("digit", sort = d_strs, title = digit_label),
          y  = jaspGraphsNg::vl_q("lb", title = "Relative frequency"),
          y2 = jaspGraphsNg::vl_field("ub")
        )
    }
  }
  layers[[length(layers) + 1L]] <- obs_line
  layers[[length(layers) + 1L]] <- obs_pts

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = if (length(digits) > 15L) 540L else 460L, height = 320L)
}

.plot_bf_robustness_concentration <- function(concentrations, bf10_vals,
                                              user_concentration,
                                              bf_type = "BF10") {
  is_log <- identical(bf_type, "logBF10") || identical(bf_type, "LogBF10")
  y_title <- .audit_bf_title(bf_type)

  cs <- as.numeric(concentrations)
  bs <- as.numeric(bf10_vals)
  ok <- is.finite(cs) & is.finite(bs) & bs > 0
  vals <- if (any(ok)) {
    if (identical(bf_type, "BF01")) 1.0 / bs[ok] else if (is_log) log(bs[ok]) else bs[ok]
  } else {
    numeric(0)
  }
  ok2 <- is.finite(vals)
  df <- if (any(ok2)) {
    data.frame(concentration = cs[ok][ok2], bf = vals[ok2])
  } else {
    data.frame(concentration = as.numeric(user_concentration), bf = if (is_log) 0.0 else 1.0)
  }

  y_scale <- if (is_log) jaspGraphsNg::vl_scale(type = "linear") else jaspGraphsNg::vl_scale(type = "log")

  ref_val <- if (is_log) 0.0 else 1.0
  ref_layer <- jaspGraphsNg::vl_chart(data.frame(y = ref_val)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#64748B", clip = TRUE) |>
    jaspGraphsNg::vl_encode(y = jaspGraphsNg::vl_q("y", title = y_title, scale = y_scale))

  curve <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2, color = "#1D4ED8", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("concentration", title = "Dirichlet concentration (\u03b1)"),
      y       = jaspGraphsNg::vl_q("bf", title = y_title, scale = y_scale),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("concentration:Q", title = "\u03b1", format = ".2f"),
        jaspGraphsNg::vl_tooltip("bf:Q", title = y_title, format = ".3g")
      )
    )

  idx_u <- which.min(abs(df$concentration - as.numeric(user_concentration)))
  u_df <- data.frame(
    concentration = as.numeric(user_concentration),
    bf            = df$bf[idx_u]
  )
  u_pt <- jaspGraphsNg::vl_chart(u_df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 90, color = "#DC2626", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("concentration", title = "Dirichlet concentration (\u03b1)"),
      y       = jaspGraphsNg::vl_q("bf", title = y_title, scale = y_scale),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("concentration:Q", title = "User \u03b1", format = ".2f"),
        jaspGraphsNg::vl_tooltip("bf:Q", title = y_title, format = ".3g")
      )
    )

  jaspGraphsNg::vl_layer(ref_layer, curve, u_pt) |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
}

# ---------------------------------------------------------------------------
# 12. Repeated Values / Number Bunching Plots
# ---------------------------------------------------------------------------

.plot_number_bunching_sim <- function(simulated, observed, x_label = "Average frequency") {
  sim <- as.numeric(simulated)
  sim <- sim[is.finite(sim)]
  if (length(sim) < 1L || (max(sim) - min(sim)) <= 1e-12) {
    df <- data.frame(
      bin_start = as.numeric(observed) - 0.5,
      bin_end   = as.numeric(observed) + 0.5,
      count     = as.numeric(length(sim))
    )
  } else {
    n_bins <- min(25L, max(8L, as.integer(sqrt(length(sim)))))
    be <- jaspGraphsNg::jg_histogram_bin_edges(
      sim,
      bin_width_type = "manual",
      manual_bins    = n_bins,
      use_pretty     = FALSE
    )
    h <- graphics::hist(sim, breaks = be$edges, plot = FALSE, right = TRUE, include.lowest = TRUE)
    df <- data.frame(
      bin_start = as.numeric(be$edges[-length(be$edges)]),
      bin_end   = as.numeric(be$edges[-1L]),
      count     = as.numeric(h$counts)
    )
  }

  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(opacity = 0.75, color = "#94A3B8", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("bin_start", bin = list(binned = TRUE), title = x_label),
      x2      = jaspGraphsNg::vl_field("bin_end"),
      y       = jaspGraphsNg::vl_q("count", title = "Simulated frequency"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("bin_start:Q", title = "From", format = ".4f"),
        jaspGraphsNg::vl_tooltip("bin_end:Q", title = "To", format = ".4f"),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Count", format = ",.0f")
      )
    )

  obs_rule <- jaspGraphsNg::vl_chart(data.frame(obs = as.numeric(observed))) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 2, color = "#2563EB", clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("obs", title = x_label))

  max_y <- max(1.0, max(df$count))
  lbl_df <- data.frame(
    obs = as.numeric(observed),
    y   = max_y * 0.92,
    txt = sprintf("Observed = %.3f", as.numeric(observed)),
    stringsAsFactors = FALSE
  )
  lbl <- jaspGraphsNg::vl_chart(lbl_df) |>
    jaspGraphsNg::vl_mark_text(align = "right", dx = -6, color = "#2563EB", fontWeight = "bold", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_q("obs", title = x_label),
      y    = jaspGraphsNg::vl_q("y", title = "Simulated frequency"),
      text = jaspGraphsNg::vl_text("txt")
    )

  jaspGraphsNg::vl_layer(bars, obs_rule, lbl) |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
}

.plot_number_bunching_values <- function(unique_values, unique_counts,
                                         value_label = "Value", no_heads = 0L) {
  vals <- as.numeric(unique_values)
  cnts <- as.integer(unique_counts)
  ok <- is.finite(vals) & is.finite(cnts)
  if (!any(ok)) return(NULL)
  vals <- vals[ok]
  cnts <- cnts[ok]

  df <- data.frame(x = vals, y = cnts)
  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(size = if (length(vals) > 80L) 3 else 6, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("x", title = value_label),
      y       = jaspGraphsNg::vl_q("y", title = "Frequency"),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x:Q", title = value_label, format = ".4g"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Frequency", format = ",.0f")
      )
    )

  layers <- list(bars)
  nh <- as.integer(no_heads)
  if (nh > 0L && length(vals) > 0L) {
    ord <- order(-cnts, vals)[seq_len(min(nh, length(vals)))]
    top_df <- data.frame(
      x   = vals[ord],
      y   = cnts[ord],
      lbl = format(vals[ord], trim = TRUE, digits = 6),
      stringsAsFactors = FALSE
    )
    layers[[2L]] <- jaspGraphsNg::vl_chart(top_df) |>
      jaspGraphsNg::vl_mark_text(dy = -8, fontSize = 11, fontWeight = "bold", clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x    = jaspGraphsNg::vl_q("x", title = value_label),
        y    = jaspGraphsNg::vl_q("y", title = "Frequency"),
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
  groups <- as.character(groups)
  parity <- as.numeric(parity)
  lo     <- as.numeric(lo)
  hi     <- as.numeric(hi)
  ok <- is.finite(parity)
  if (!any(ok)) return(NULL)
  groups <- groups[ok]
  parity <- parity[ok]
  lo     <- ifelse(is.finite(lo[ok]), lo[ok], parity)
  hi     <- ifelse(is.finite(hi[ok]), hi[ok], parity)

  x_title <- sprintf("Parity (%s ratio vs. %s)", metric_title, privileged)
  df <- data.frame(group = groups, parity = parity, lo = lo, hi = hi, stringsAsFactors = FALSE)

  ref1 <- jaspGraphsNg::vl_chart(data.frame(x = 1.0)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#64748B", clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", title = x_title))

  whisk <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y  = jaspGraphsNg::vl_n("group", sort = groups, title = NULL),
      x  = jaspGraphsNg::vl_q("lo", title = x_title),
      x2 = jaspGraphsNg::vl_field("hi")
    )

  pts <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 85, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y       = jaspGraphsNg::vl_n("group", sort = groups, title = NULL),
      x       = jaspGraphsNg::vl_q("parity", title = x_title),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("group:N", title = "Group"),
        jaspGraphsNg::vl_tooltip("parity:Q", title = "Parity", format = ".3f"),
        jaspGraphsNg::vl_tooltip("lo:Q", title = "Lower CI", format = ".3f"),
        jaspGraphsNg::vl_tooltip("hi:Q", title = "Upper CI", format = ".3f")
      )
    )

  layers <- list(ref1, whisk, pts)
  if (isTRUE(show_80_rule)) {
    ref80 <- jaspGraphsNg::vl_chart(data.frame(x = 0.8)) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(3, 3), color = "#DC2626", clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", title = x_title))
    layers[[length(layers) + 1L]] <- ref80
  }

  do.call(jaspGraphsNg::vl_layer, layers) |>
    jaspGraphsNg::vl_properties(width = 460L, height = max(180L, as.integer(42L * length(groups))))
}

.plot_fairness_posterior <- function(mf_bayes, privileged) {
  if (is.null(mf_bayes) || is.null(mf_bayes$odds.ratio)) return(NULL)
  unpriv <- as.character(mf_bayes$unprivileged)
  if (length(unpriv) < 1L) return(NULL)

  xmins <- numeric(0)
  xmaxs <- numeric(0)
  for (g in unpriv) {
    d <- mf_bayes$odds.ratio[[g]]$density
    if (!is.null(d)) {
      xmins <- c(xmins, d$xmin)
      xmaxs <- c(xmaxs, d$xmax)
    }
  }
  lo <- if (length(xmins) > 0L) min(xmins, na.rm = TRUE) else -2.0
  hi <- if (length(xmaxs) > 0L) max(xmaxs, na.rm = TRUE) else 2.0
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) {
    lo <- -2.0
    hi <- 2.0
  }
  grid <- seq(lo, hi, length.out = 240L)

  rows_list <- list()
  order_vec <- "Prior"
  d1 <- mf_bayes$odds.ratio[[unpriv[1L]]]$density
  if (!is.null(d1) && !is.null(d1$prior_x) && !is.null(d1$prior_y)) {
    py <- stats::approx(d1$prior_x, d1$prior_y, xout = grid, rule = 2)$y
    py[!is.finite(py)] <- 0.0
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
  df <- do.call(rbind, rows_list)
  x_title <- sprintf("Log odds ratio vs. %s", privileged)

  ref0 <- jaspGraphsNg::vl_chart(data.frame(x = 0.0)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(4, 4), color = "#64748B", clip = TRUE) |>
    jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", title = x_title))

  lines_layer <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("x", title = x_title),
      y     = jaspGraphsNg::vl_q("y", title = "Density"),
      color = jaspGraphsNg::vl_n(
        "series",
        title  = "Distribution",
        sort   = order_vec,
        legend = jaspGraphsNg::vl_legend(title = "Distribution")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("series:N", title = "Distribution"),
        jaspGraphsNg::vl_tooltip("x:Q", title = "Log OR", format = ".3f"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Density", format = ".3f")
      )
    )

  jaspGraphsNg::vl_layer(ref0, lines_layer) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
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
    x     = unname(pos_x[edges$src]),
    y     = unname(pos_y[edges$src]),
    x2    = unname(pos_x[edges$dst]),
    y2    = unname(pos_y[edges$dst]),
    mx    = 0.5 * (unname(pos_x[edges$src]) + unname(pos_x[edges$dst])),
    my    = 0.5 * (unname(pos_y[edges$src]) + unname(pos_y[edges$dst])),
    lbl   = edges$lbl,
    state = ifelse(active_edges, "Selected", "Ignored"),
    stringsAsFactors = FALSE
  )
  n_df <- data.frame(
    id    = nodes$id,
    x     = nodes$x,
    y     = nodes$y,
    label = nodes$label,
    state = ifelse(nodes$id %in% active_nodes, "Selected", "Ignored"),
    stringsAsFactors = FALSE
  )

  state_order  <- c("Selected", "Ignored")
  state_colors <- c("#1D4ED8", "#CBD5E1")
  col_enc <- jaspGraphsNg::vl_n(
    "state",
    title  = "Path",
    sort   = state_order,
    scale  = jaspGraphsNg::vl_scale(domain = as.list(state_order), range = as.list(state_colors)),
    legend = jaspGraphsNg::vl_legend(title = "Path")
  )
  x_sc <- jaspGraphsNg::vl_scale(domain = c(0, 10.2))
  y_sc <- jaspGraphsNg::vl_scale(domain = c(0, 10.0))

  segs <- jaspGraphsNg::vl_chart(e_df) |>
    jaspGraphsNg::vl_mark_rule(strokeWidth = 2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("x", axis = NULL, scale = x_sc),
      y     = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
      x2    = jaspGraphsNg::vl_field("x2"),
      y2    = jaspGraphsNg::vl_field("y2"),
      color = col_enc
    )

  e_lbl <- jaspGraphsNg::vl_chart(e_df) |>
    jaspGraphsNg::vl_mark_text(fontSize = 9, dy = -6, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_q("mx", axis = NULL, scale = x_sc),
      y    = jaspGraphsNg::vl_q("my", axis = NULL, scale = y_sc),
      text = jaspGraphsNg::vl_text("lbl")
    )

  boxes <- jaspGraphsNg::vl_chart(n_df) |>
    jaspGraphsNg::vl_mark_point(shape = "square", filled = TRUE, size = 480, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x       = jaspGraphsNg::vl_q("x", axis = NULL, scale = x_sc),
      y       = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
      color   = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("label:N", title = "Step"),
        jaspGraphsNg::vl_tooltip("state:N", title = "Path")
      )
    )

  n_lbl <- jaspGraphsNg::vl_chart(n_df) |>
    jaspGraphsNg::vl_mark_text(fontSize = 10, dy = 18, fontWeight = "bold", clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x    = jaspGraphsNg::vl_q("x", axis = NULL, scale = x_sc),
      y    = jaspGraphsNg::vl_q("y", axis = NULL, scale = y_sc),
      text = jaspGraphsNg::vl_text("label")
    )

  jaspGraphsNg::vl_layer(segs, e_lbl, boxes, n_lbl) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = 620L, height = 440L)
}
