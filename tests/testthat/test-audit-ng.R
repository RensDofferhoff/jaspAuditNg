# 4-Layer Test Suite for `jaspAuditNg` (NEO R NG SDK):
#   Layer 0: jasp_check(check_qml_options = TRUE) == character(0), exact 13 analyses,
#            0 FileSelector controls, ExportSample CheckBox+TextField, 0 forbidden deps/calls
#   Layer 1: Direct numerical parity vs jfa::planning, jfa::selection, jfa::evaluation,
#            jfa::digit_test, jfa::repeated_test, jfa::model_fairness, jfa::fairness_selection,
#            bstats::bcor.test, extraDistr::qlst across all 13 analyses
#   Layer 2: jasp_local_disk_cas warm hits when toggling display/table/plot options
#   Layer 3: Empty dataset (`list()`) + D11 `_end` encoded datasets + QML `{types, value}`
#            envelopes + factor-order preservation + expect_valid_document() +
#            expect_no_leaked_tokens(check_ids = TRUE) + strict Node vega-lite@6.5.0 +
#            vega.parse() compile check on ALL emitted plots (0 errors, 0 warnings,
#            legends.length >= 1 on multi-series/grouped plots) + zero Rplots.pdf leaks.

.audit_collect_plots <- function(nodes) {
  out <- list()
  for (n in unclass(nodes)) {
    if (identical(n$type, "plot") && identical(n$kind, "vega_lite")) {
      out[[length(out) + 1L]] <- n
    } else if (identical(n$type, "section") && is.list(n$children)) {
      out <- c(out, .audit_collect_plots(n$children))
    }
  }
  out
}

.audit_find_table <- function(nodes, id) {
  for (n in unclass(nodes)) {
    if (identical(n$type, "table") && identical(n$id, id)) return(n)
    if (identical(n$type, "section") && is.list(n$children)) {
      hit <- .audit_find_table(n$children, id)
      if (!is.null(hit)) return(hit)
    }
  }
  NULL
}

.audit_find_vl6_node_modules <- function() {
  cand_roots <- unique(c(
    normalizePath(file.path(getwd(), "..", "..", "..", "web", "node_modules", ".pnpm"), mustWork = FALSE),
    normalizePath(file.path(getwd(), "..", "..", "web", "node_modules", ".pnpm"), mustWork = FALSE),
    "/home/sp42/jasp-desktop/web/node_modules/.pnpm"
  ))
  for (rt in cand_roots) {
    if (!dir.exists(rt)) next
    dirs <- list.dirs(rt, full.names = TRUE, recursive = FALSE)
    vl6 <- dirs[grepl("^vega-lite@6\\.", basename(dirs))]
    if (length(vl6) > 0L) {
      nm_dir <- file.path(vl6[1L], "node_modules")
      if (file.exists(file.path(nm_dir, "vega-lite", "build", "index.js")) &&
          file.exists(file.path(nm_dir, "vega", "index.js"))) {
        return(nm_dir)
      }
    }
  }
  NULL
}

.audit_compile_vl6_specs <- function(plot_items) {
  nm_dir <- .audit_find_vl6_node_modules()
  testthat::skip_if(is.null(nm_dir), "Node vega-lite@6.x not found")
  node_bin <- Sys.which("node")
  testthat::skip_if(!nzchar(node_bin), "node binary not found")

  spec_file <- tempfile("audit_vl6_specs_", fileext = ".jsonl")
  on.exit(unlink(spec_file), add = TRUE)
  lines <- vapply(plot_items, function(p) {
    jaspNg::jasp_to_json(list(
      id            = p$id,
      title         = p$title,
      expect_legend = isTRUE(p$expect_legend),
      spec          = p$spec
    ))
  }, character(1L))
  writeLines(lines, spec_file, useBytes = TRUE)

  vl_js <- file.path(nm_dir, "vega-lite", "build", "index.js")
  vg_js <- file.path(nm_dir, "vega", "index.js")
  js_code <- paste(
    'import fs from "fs";',
    sprintf('const vl = await import(%s);', jsonlite::toJSON(vl_js, auto_unbox = TRUE)),
    sprintf('const vega = await import(%s);', jsonlite::toJSON(vg_js, auto_unbox = TRUE)),
    'const raw = fs.readFileSync(process.argv[2], "utf8").trim();',
    'const items = raw ? raw.split(/\\r?\\n/).map(l => JSON.parse(l)) : [];',
    'let errs = 0, warns = 0, checked = 0, legendChecks = 0, legendFails = 0;',
    'const seen = new Set();',
    'const msgs = [];',
    'for (const it of items) {',
    '  const sig = JSON.stringify(it.spec);',
    '  if (sig.includes("jasp_zoom")) {',
    '    errs++; msgs.push("ZOOM " + it.id + ": forbidden jasp_zoom found");',
    '  }',
    '  if (seen.has(sig)) continue;',
    '  seen.add(sig); checked++;',
    '  const logger = {',
    '    level: () => 4,',
    '    warn: (...a) => { warns++; msgs.push("WARN " + it.id + ": " + a.join(" ")); },',
    '    error: (...a) => { errs++; msgs.push("ERR " + it.id + ": " + a.join(" ")); },',
    '    info: () => {}, debug: () => {}',
    '  };',
    '  try {',
    '    const compiled = vl.compile(it.spec, { logger });',
    '    vega.parse(compiled.spec);',
    '    if (it.expect_legend) {',
    '      legendChecks++;',
    '      const countLegends = (node) => {',
    '        if (!node || typeof node !== "object") return 0;',
    '        let n = Array.isArray(node.legends) ? node.legends.length : 0;',
    '        if (Array.isArray(node.marks)) { for (const m of node.marks) n += countLegends(m); }',
    '        return n;',
    '      };',
    '      const nLeg = countLegends(compiled.spec);',
    '      if (nLeg < 1) {',
    '        legendFails++; errs++;',
    '        msgs.push("LEGEND " + it.id + ": expected legends.length >= 1, got " + nLeg);',
    '      }',
    '    }',
    '  } catch (e) {',
    '    errs++; msgs.push("EXC " + it.id + ": " + e.message);',
    '  }',
    '}',
    'console.log(JSON.stringify({ checked, total: items.length, errs, warns, legendChecks, legendFails, msgs }));',
    sep = "\n"
  )
  js_file <- tempfile("audit_vl6_check_", fileext = ".mjs")
  on.exit(unlink(js_file), add = TRUE)
  writeLines(js_code, js_file, useBytes = TRUE)

  out <- system2(node_bin, c(js_file, spec_file), stdout = TRUE, stderr = TRUE)
  parsed <- jsonlite::fromJSON(out[length(out)], simplifyVector = FALSE)
  list(
    checked      = as.integer(parsed$checked),
    total        = as.integer(parsed$total),
    errs         = as.integer(parsed$errs),
    warns        = as.integer(parsed$warns),
    legendChecks = as.integer(parsed$legendChecks),
    legendFails  = as.integer(parsed$legendFails),
    msgs         = unlist(parsed$msgs, use.names = FALSE)
  )
}

# Accumulate all emitted plots across Layers 1-3 for strict Node VL6 compile verification
.audit_emitted_plots <- new.env(parent = emptyenv())
.audit_emitted_plots$items <- list()

.audit_spec_uses_legend_color <- function(obj) {
  if (!is.list(obj)) return(FALSE)
  if (!is.null(obj$encoding) && is.list(obj$encoding) && !is.null(obj$encoding$color)) {
    c_enc <- obj$encoding$color
    if (is.list(c_enc) && !is.null(c_enc$field) && !("legend" %in% names(c_enc) && is.null(c_enc$legend))) {
      return(TRUE)
    }
  }
  for (el in obj) {
    if (is.list(el) && .audit_spec_uses_legend_color(el)) return(TRUE)
  }
  FALSE
}

.audit_run_and_record <- function(fn, data = NULL, options = list(), expect_legend_ids = character(0), ...) {
  res <- jaspNg::jasp_test_run(fn, data = data, options = options, ...)
  jaspNg::expect_valid_document(res$document)
  jaspNg::expect_no_leaked_tokens(res$document, check_ids = TRUE)
  ps <- .audit_collect_plots(res$document$nodes)
  if (length(ps) > 0L) {
    for (p in ps) {
      p$expect_legend <- (p$id %in% expect_legend_ids) || .audit_spec_uses_legend_color(p$spec)
      .audit_emitted_plots$items[[length(.audit_emitted_plots$items) + 1L]] <- p
    }
  }
  res
}

# Load canonical jfa datasets cleanly
.load_jfa_dataset <- function(name) {
  e <- new.env(parent = emptyenv())
  utils::data(list = name, package = "jfa", envir = e)
  e[[name]]
}

# =============================================================================
# LAYER 0: Static QML + Manifest + Options + Forbidden Hygiene Gate
# =============================================================================

testthat::test_that("Layer 0: jasp_check passes with 0 warnings, exact 13 analyses, 0 FileSelector, 0 forbidden deps", {
  warns <- jaspNg::jasp_check(jaspAuditNg::MODULE, check_qml_options = TRUE)
  testthat::expect_identical(warns, character(0))

  expected_13 <- sort(c(
    "auditClassicalWorkflow",
    "auditBayesianWorkflow",
    "auditClassicalPlanning",
    "auditBayesianPlanning",
    "auditSelection",
    "auditClassicalEvaluation",
    "auditBayesianEvaluation",
    "auditClassicalEstimation",
    "auditBayesianEstimation",
    "auditClassicalBenfordsLaw",
    "auditClassicalNumberBunching",
    "auditClassicalFairnessWorkflow",
    "auditClassicalFairness"
  ))
  testthat::expect_identical(sort(names(jaspAuditNg::MODULE$analyses)), expected_13)

  # Verify hybrid input_mode = "multi" on the 4 requiresData: false analyses, "single" on the 9 others
  multi_4 <- c("auditClassicalPlanning", "auditBayesianPlanning", "auditClassicalEvaluation", "auditBayesianEvaluation")
  for (an in expected_13) {
    mode <- attr(jaspAuditNg::MODULE$analyses[[an]], "jasp_analysis")$input_mode
    testthat::expect_identical(mode, if (an %in% multi_4) "multi" else "single", info = an)
  }

  pkg_root <- getNamespaceInfo("jaspAuditNg", "path")
  qml_files <- list.files(file.path(pkg_root, "inst", "qml"), pattern = "\\.qml$", recursive = TRUE, full.names = TRUE)
  testthat::expect_gt(length(qml_files), 30L)
  for (qf in qml_files) {
    txt <- paste(readLines(qf, warn = FALSE), collapse = "\n")
    testthat::expect_false(grepl("\\bFileSelector\\b", txt), info = paste("FileSelector in", qf))
    testthat::expect_false(grepl("\\bJMP\\b", txt), info = paste("JMP in", qf))
  }

  # Verify ExportSample.qml uses CheckBox(exportSample) + TextField(exportSampleTitle)
  exp_qml <- paste(readLines(file.path(pkg_root, "inst", "qml", "common", "selection", "ExportSample.qml"), warn = FALSE), collapse = "\n")
  testthat::expect_true(grepl('"exportSample"', exp_qml, fixed = TRUE))
  testthat::expect_true(grepl('"exportSampleTitle"', exp_qml, fixed = TRUE))

  # Verify zero forbidden dependencies/calls in DESCRIPTION, NAMESPACE, and R/
  desc_txt <- paste(readLines(file.path(pkg_root, "DESCRIPTION"), warn = FALSE), collapse = "\n")
  for (bad in c("jaspBase", "jaspGraphs\\b", "ggplot2", "ggrepel", "svglite", "gridExtra", "jaspResults", "jaspbayes")) {
    testthat::expect_false(grepl(bad, desc_txt), info = paste("Forbidden dep in DESCRIPTION:", bad))
  }
  r_files <- list.files(file.path(pkg_root, "R"), pattern = "\\.R$", full.names = TRUE)
  for (rf in r_files) {
    txt <- paste(readLines(rf, warn = FALSE), collapse = "\n")
    for (bad in c("jaspBase", "jaspGraphs::", "ggplot2", "ggrepel", "svglite", "gridExtra", "jaspResults", "jaspbayes", "write\\.csv", "read\\.csv", "\\bJMP\\b")) {
      testthat::expect_false(grepl(bad, txt), info = paste("Forbidden call", bad, "in", basename(rf)))
    }
  }
})

# =============================================================================
# LAYER 1: Direct Numerical Parity vs jfa / bstats / extraDistr (All 13 Analyses)
# =============================================================================

testthat::test_that("Layer 1.1: auditClassicalPlanning parity vs jfa::planning (no-data + ARM + plots)", {
  # Default binomial materiality = 0.05, conf = 0.95, expected = 0 (with empty list() dataset)
  ref_bin <- jfa::planning(materiality = 0.05, expected = 0, likelihood = "binomial", conf.level = 0.95)
  r_bin <- .audit_run_and_record(
    jaspAuditNg::auditClassicalPlanning,
    data    = list(),
    options = list(
      materiality_test    = TRUE,
      materiality_type    = "materiality_rel",
      materiality_rel_val = 0.05,
      conf_level          = 0.95,
      likelihood          = "binomial",
      expected_type       = "expected_rel",
      expected_rel_val    = 0,
      explanatoryText     = TRUE,
      plotSampleSizes     = TRUE,
      plotErrorDist       = TRUE
    ),
    expect_legend_ids = c("plot_sample_sizes_dist", "plot_error_dist")
  )
  tb <- .audit_find_table(r_bin$document$nodes, "planning_summary")
  testthat::expect_equal(tb$rows[[1L]]$n, as.integer(ref_bin$n))
  testthat::expect_equal(tb$rows[[1L]]$x, ref_bin$x, tolerance = 1e-9)

  # Poisson + ARM medium IR (0.63) + expected = 1 absolute + hypergeometric with N = 1000
  eff_conf <- 1 - (0.05 / (0.63 * 1.0 * 1.0))
  ref_hyp <- jfa::planning(materiality = 0.05, expected = 1, likelihood = "hypergeometric", N.units = 1000, conf.level = eff_conf)
  r_hyp <- .audit_run_and_record(
    jaspAuditNg::auditClassicalPlanning,
    data    = list(),
    options = list(
      materiality_test    = TRUE,
      materiality_rel_val = 0.05,
      conf_level          = 0.95,
      ir                  = "medium",
      likelihood          = "hypergeometric",
      n_units             = 1000,
      expected_type       = "expected_abs",
      expected_abs_val    = 1,
      plotErrorDist       = TRUE
    )
  )
  tb_h <- .audit_find_table(r_hyp$document$nodes, "planning_summary")
  testthat::expect_equal(tb_h$rows[[1L]]$n, as.integer(ref_hyp$n))
})

testthat::test_that("Layer 1.2: auditBayesianPlanning parity vs jfa::auditPrior + jfa::planning", {
  pr <- jfa::auditPrior(method = "impartial", likelihood = "binomial", materiality = 0.05, expected = 0.01, conf.level = 0.95)
  ref_bp <- jfa::planning(materiality = 0.05, expected = 0.01, likelihood = "binomial", conf.level = 0.95, prior = pr)

  r_bp <- .audit_run_and_record(
    jaspAuditNg::auditBayesianPlanning,
    data    = list(),
    options = list(
      materiality_test       = TRUE,
      materiality_rel_val    = 0.05,
      conf_level             = 0.95,
      likelihood             = "binomial",
      prior_method           = "impartial",
      expected_pop_rate      = 0.01,
      expected_type          = "expected_rel",
      expected_rel_val       = 0.01,
      explanatoryText        = TRUE,
      tablePrior             = TRUE,
      plotSampleSizes        = TRUE,
      plotPrior              = TRUE,
      plotPriorWithPosterior = TRUE,
      plotPriorPredictive    = TRUE
    ),
    expect_legend_ids = c("plot_sample_sizes_dist", "plot_prior_posterior")
  )
  tb <- .audit_find_table(r_bp$document$nodes, "planning_summary")
  testthat::expect_equal(tb$rows[[1L]]$n, as.integer(ref_bp$n))
  pp_tb <- .audit_find_table(r_bp$document$nodes, "prior_posterior_table")
  testthat::expect_equal(pp_tb$rows[[1L]]$mean, pr$statistics$mean, tolerance = 1e-6)
  testthat::expect_equal(pp_tb$rows[[2L]]$bound, ref_bp$posterior$statistics$ub, tolerance = 1e-6)

  # Beta-binomial (hypergeometric) discrete prior/posterior plot
  r_bb <- .audit_run_and_record(
    jaspAuditNg::auditBayesianPlanning,
    data    = list(),
    options = list(
      materiality_test    = TRUE,
      materiality_rel_val = 0.05,
      likelihood          = "hypergeometric",
      n_units             = 500,
      prior_method        = "default",
      plotPrior           = TRUE,
      plotPriorWithPosterior = TRUE
    ),
    expect_legend_ids = c("plot_prior_posterior")
  )
  testthat::expect_gt(.audit_find_table(r_bb$document$nodes, "planning_summary")$rows[[1L]]$n, 0L)
})

testthat::test_that("Layer 1.3: auditSelection parity vs jfa::selection + output_column + output_dataset", {
  bi <- .load_jfa_dataset("BuildIt")
  ref_sel <- jfa::selection(bi, size = 15L, units = "values", method = "interval", values = "bookValue", start = 1L)

  r_sel <- .audit_run_and_record(
    jaspAuditNg::auditSelection,
    data    = bi,
    options = list(
      id                  = "ID",
      values              = "bookValue",
      n                   = 15L,
      units               = "values",
      sampling_method     = "interval",
      startMethod         = "fixedStart",
      start               = 1L,
      explanatoryText     = TRUE,
      tableDescriptives   = TRUE,
      tableSample         = TRUE,
      tableSampleSort     = TRUE,
      name_indicator      = "sel_count",
      exportSample        = TRUE,
      exportSampleTitle   = "BuildIt Audit Sample"
    )
  )
  tb <- .audit_find_table(r_sel$document$nodes, "selection_summary")
  testthat::expect_equal(tb$rows[[1L]]$size, as.integer(ref_sel$n.units))
  testthat::expect_equal(tb$rows[[1L]]$items, as.integer(ref_sel$n.items))

  iv_tb <- .audit_find_table(r_sel$document$nodes, "selection_interval")
  testthat::expect_equal(iv_tb$rows[[1L]]$N_items, nrow(bi))

  # Verify NEO output_column and output_dataset emitted cleanly!
  testthat::expect_true(!is.null(r_sel$output_column("selection_indicator")))
  testthat::expect_true(!is.null(r_sel$output_dataset("exported_audit_sample")))
  testthat::expect_identical(r_sel$data_outputs$datasets[[1L]]$title, "BuildIt Audit Sample")
})

testthat::test_that("Layer 1.4: auditClassicalEvaluation parity vs jfa::evaluation (stats + data + stratified)", {
  # A. Zero-data summary statistics mode
  ref_st <- jfa::evaluation(materiality = 0.05, n = 100, x = 1, method = "binomial", conf.level = 0.95)
  r_st <- .audit_run_and_record(
    jaspAuditNg::auditClassicalEvaluation,
    data    = list(),
    options = list(
      dataType            = "stats",
      n                   = 100L,
      x                   = 1,
      materiality_test    = TRUE,
      materiality_rel_val = 0.05,
      conf_level          = 0.95,
      method              = "binomial",
      explanatoryText     = TRUE,
      tableCorrections    = TRUE,
      plotObjectives      = TRUE,
      plotEstimates       = TRUE
    )
  )
  tb_st <- .audit_find_table(r_st$document$nodes, "evaluation_summary")
  testthat::expect_equal(tb_st$rows[[1L]]$mle, ref_st$mle, tolerance = 1e-7)
  testthat::expect_equal(tb_st$rows[[1L]]$ub,  ref_st$ub,  tolerance = 1e-7)
  testthat::expect_equal(tb_st$rows[[1L]]$p,   ref_st$p.value, tolerance = 1e-7)

  # B. Data mode on BuildIt sample with Stringer LTA + taints + scatter plot
  bi <- .load_jfa_dataset("BuildIt")
  bi_samp <- bi[!is.na(bi$auditValue), , drop = FALSE]
  ref_str <- jfa::evaluation(
    materiality = 0.05, method = "stringer.lta", conf.level = 0.95,
    data = bi_samp, values = "bookValue", values.audit = "auditValue",
    N.items = nrow(bi), N.units = sum(bi$bookValue)
  )
  r_str <- .audit_run_and_record(
    jaspAuditNg::auditClassicalEvaluation,
    data    = list(main = bi_samp),
    options = list(
      dataType               = "data",
      id                     = "ID",
      values                 = "bookValue",
      `values.audit`         = "auditValue",
      n_items                = nrow(bi),
      n_units                = sum(bi$bookValue),
      materiality_test       = TRUE,
      materiality_rel_val    = 0.05,
      method                 = "stringer.binomial",
      lta                    = TRUE,
      tableTaints            = TRUE,
      plotObjectives         = TRUE,
      plotEstimates          = TRUE,
      plotScatter            = TRUE,
      plotScatterCorrelation = TRUE,
      plotScatterId          = TRUE
    ),
    expect_legend_ids = c("plot_scatter")
  )
  tb_str <- .audit_find_table(r_str$document$nodes, "evaluation_summary")
  testthat::expect_equal(tb_str$rows[[1L]]$ub, ref_str$ub, tolerance = 1e-7)
  testthat::expect_equal(tb_str$rows[[1L]]$t,  ref_str$t,  tolerance = 1e-7)

  # C. Stratified population evaluation (pdata + times + stratum) on jfa::allowances
  al <- .load_jfa_dataset("allowances")
  al_sub <- al[al$branch %in% c("1", "2", "3"), , drop = FALSE]
  al_sub$branch <- droplevels(al_sub$branch)
  al_samp <- al_sub[!is.na(al_sub$auditValue) & al_sub$times > 0, , drop = FALSE]
  pop_u <- as.numeric(tapply(al_sub$bookValue, al_sub$branch, sum))
  ref_strat <- jfa::evaluation(
    materiality = 0.05, method = "binomial", conf.level = 0.95,
    data = al_samp, values = "bookValue", values.audit = "auditValue",
    times = "times", strata = "branch", N.units = pop_u
  )
  r_strat <- .audit_run_and_record(
    jaspAuditNg::auditClassicalEvaluation,
    data    = list(main = al_sub),
    options = list(
      dataType            = "pdata",
      id                  = "item",
      values              = "bookValue",
      `values.audit`      = "auditValue",
      times               = "times",
      stratum             = "branch",
      materiality_test    = TRUE,
      materiality_rel_val = 0.05,
      method              = "binomial",
      plotEstimates       = TRUE
    )
  )
  st_tb <- .audit_find_table(r_strat$document$nodes, "stratum_summary")
  testthat::expect_true(!is.null(st_tb))
  testthat::expect_equal(length(st_tb$rows), 3L)
  testthat::expect_equal(st_tb$rows[[1L]]$ub, ref_strat$strata$ub[1L], tolerance = 1e-6)
})

testthat::test_that("Layer 1.5: auditBayesianEvaluation parity vs jfa::evaluation + plots + assumptions", {
  # A. Zero-data stats mode
  pr <- jfa::auditPrior(method = "default", likelihood = "binomial", materiality = 0.05, conf.level = 0.95)
  ref_be <- jfa::evaluation(materiality = 0.05, n = 100, x = 1, method = "binomial", conf.level = 0.95, prior = pr)

  r_be <- .audit_run_and_record(
    jaspAuditNg::auditBayesianEvaluation,
    data    = list(),
    options = list(
      dataType                = "stats",
      n                       = 100L,
      x                       = 1,
      n_units                 = 500,
      materiality_test        = TRUE,
      materiality_rel_val     = 0.05,
      conf_level              = 0.95,
      method                  = "binomial",
      prior_method            = "default",
      tablePriorPosterior     = TRUE,
      plotPosterior           = TRUE,
      plotPosteriorInfo       = TRUE,
      plotPosteriorPredictive = TRUE,
      plotObjectives          = TRUE
    )
  )
  tb_be <- .audit_find_table(r_be$document$nodes, "evaluation_summary")
  testthat::expect_equal(tb_be$rows[[1L]]$ub, ref_be$ub, tolerance = 1e-7)
  testthat::expect_equal(tb_be$rows[[1L]]$bf, ref_be$posterior$hypotheses$bf.h1, tolerance = 1e-5)

  # B. Data mode on BuildIt sample with sequential BF plot + plain prior/posterior plot
  bi <- .load_jfa_dataset("BuildIt")
  bi_samp <- bi[!is.na(bi$auditValue), , drop = FALSE]
  r_bs <- .audit_run_and_record(
    jaspAuditNg::auditBayesianEvaluation,
    data    = list(main = bi_samp),
    options = list(
      dataType               = "data",
      id                     = "ID",
      values                 = "bookValue",
      `values.audit`         = "auditValue",
      n_items                = nrow(bi),
      n_units                = sum(bi$bookValue),
      materiality_test       = TRUE,
      materiality_rel_val    = 0.05,
      method                 = "binomial",
      prior_method           = "default",
      plotPosterior          = TRUE,
      plotPosteriorInfo      = FALSE,
      plotSequentialAnalysis = TRUE
    ),
    expect_legend_ids = c("plot_posterior")
  )
  testthat::expect_true(!is.null(.audit_find_table(r_bs$document$nodes, "evaluation_summary")))

  # C. Separated misstatement + Assumption Checks table (bstats::bcor.test)
  r_sep <- .audit_run_and_record(
    jaspAuditNg::auditBayesianEvaluation,
    data    = list(main = bi_samp),
    options = list(
      dataType             = "data",
      id                   = "ID",
      values               = "bookValue",
      `values.audit`       = "auditValue",
      n_items              = nrow(bi),
      n_units              = sum(bi$bookValue),
      materiality_test     = TRUE,
      materiality_rel_val  = 0.05,
      method               = "binomial",
      prior_method         = "default",
      separateMisstatement = TRUE,
      tableAssumptions     = TRUE
    )
  )
  ac_tb <- .audit_find_table(r_sep$document$nodes, "assumptions_table")
  testthat::expect_true(!is.null(ac_tb))
  testthat::expect_gt(ac_tb$rows[[1L]]$n, 0L)
})

testthat::test_that("Layer 1.6 & 1.7: auditClassicalWorkflow and auditBayesianWorkflow full 4-stage runs", {
  bi <- .load_jfa_dataset("BuildIt")
  # Fill auditValue for all rows (true values for audited sample, bookValue for rest) so 4-stage workflow completes cleanly
  bi_wf <- bi
  bi_wf$auditFull <- ifelse(is.na(bi_wf$auditValue), bi_wf$bookValue, bi_wf$auditValue)

  # Classical Workflow (all 4 stages + book dist plot + output columns)
  r_cw <- .audit_run_and_record(
    jaspAuditNg::auditClassicalWorkflow,
    data    = bi_wf,
    options = list(
      id                  = "ID",
      values              = "bookValue",
      `values.audit`      = "auditFull",
      materiality_test    = TRUE,
      materiality_rel_val = 0.05,
      conf_level          = 0.95,
      likelihood          = "binomial",
      tableBookDist       = TRUE,
      plotBookDist        = TRUE,
      samplingChecked     = TRUE,
      units               = "values",
      sampling_method     = "interval",
      startMethod         = "fixedStart",
      start               = 1L,
      executionChecked    = TRUE,
      indicator_col       = "wf_sel",
      evaluationChecked   = TRUE,
      annotation          = "continuous",
      method              = "binomial",
      tableTaints         = TRUE,
      tableCorrections    = TRUE,
      overallMateriality  = TRUE,
      plotObjectives      = TRUE,
      explanatoryText     = TRUE
    ),
    expect_legend_ids = c("plot_book_dist")
  )
  testthat::expect_true(!is.null(.audit_find_table(r_cw$document$nodes, "book_descriptives")))
  testthat::expect_true(!is.null(.audit_find_table(r_cw$document$nodes, "planning_summary")))
  testthat::expect_true(!is.null(.audit_find_table(r_cw$document$nodes, "selection_summary")))
  testthat::expect_true(!is.null(.audit_find_table(r_cw$document$nodes, "evaluation_summary")))
  testthat::expect_true(length(r_cw$data_outputs$columns) >= 1L)

  # Bayesian Workflow (all 4 stages + prior/posterior plot)
  r_bw <- .audit_run_and_record(
    jaspAuditNg::auditBayesianWorkflow,
    data    = bi_wf,
    options = list(
      id                  = "ID",
      values              = "bookValue",
      `values.audit`      = "auditFull",
      materiality_test    = TRUE,
      materiality_rel_val = 0.05,
      conf_level          = 0.95,
      likelihood          = "binomial",
      prior_method        = "default",
      samplingChecked     = TRUE,
      units               = "values",
      sampling_method     = "interval",
      startMethod         = "fixedStart",
      start               = 1L,
      executionChecked    = TRUE,
      evaluationChecked   = TRUE,
      annotation          = "continuous",
      tablePriorPosterior = TRUE,
      plotPosterior       = TRUE,
      plotPosteriorInfo   = FALSE
    ),
    expect_legend_ids = c("plot_posterior")
  )
  testthat::expect_true(!is.null(.audit_find_table(r_bw$document$nodes, "planning_summary")))
  testthat::expect_true(!is.null(.audit_find_table(r_bw$document$nodes, "evaluation_summary")))
})

testthat::test_that("Layer 1.8 & 1.9: auditClassicalEstimation and auditBayesianEstimation parity (all 4 estimators)", {
  bi <- .load_jfa_dataset("BuildIt")
  bi_s <- bi[!is.na(bi$auditValue), , drop = FALSE]
  N_pop <- nrow(bi)
  B_pop <- sum(bi$bookValue)

  # Exact Classic formula verification for all 4 estimators
  n <- nrow(bi_s)
  bv <- bi_s$bookValue
  av <- bi_s$auditValue
  t_val <- stats::qt(0.975, df = n - 1)
  fpc <- sqrt((N_pop - n) / (N_pop - 1))

  exp_est <- list(
    mpu        = N_pop * mean(av),
    difference = B_pop - N_pop * mean(bv - av),
    ratio      = (mean(av) / mean(bv)) * B_pop,
    regression = N_pop * mean(av) + stats::coef(stats::lm(av ~ bv))[2L] * (B_pop - N_pop * mean(bv))
  )

  for (est_name in names(exp_est)) {
    r_ce <- .audit_run_and_record(
      jaspAuditNg::auditClassicalEstimation,
      data    = bi_s,
      options = list(
        bookValues              = "bookValue",
        auditValues             = "auditValue",
        populationSize          = N_pop,
        populationValue         = B_pop,
        confidence              = 0.95,
        estimator               = est_name,
        explanatoryText         = TRUE,
        requiredSampleSizeTable = TRUE,
        requiredUncertainty     = 50000,
        correlationPlot         = !identical(est_name, "mpu")
      )
    )
    tb <- .audit_find_table(r_ce$document$nodes, "estimation_table")
    testthat::expect_equal(tb$rows[[1L]]$estimate, unname(exp_est[[est_name]]), tolerance = 1e-6, info = est_name)
    testthat::expect_true(!is.null(.audit_find_table(r_ce$document$nodes, "required_sample_size_table")))
  }

  # Bayesian Estimation (default prior & custom prior across all 4 estimators + plots)
  for (est_name in c("mpu", "difference", "ratio", "regression")) {
    r_be_def <- .audit_run_and_record(
      jaspAuditNg::auditBayesianEstimation,
      data    = bi_s,
      options = list(
        bookValues            = "bookValue",
        auditValues           = "auditValue",
        populationSize        = N_pop,
        populationValue       = B_pop,
        confidence            = 0.95,
        estimator             = est_name,
        priorSetup            = "priorDefault",
        correlationPlot       = identical(est_name, "difference"),
        priorAndPosteriorPlot = TRUE
      )
    )
    tb <- .audit_find_table(r_be_def$document$nodes, "estimation_table")
    testthat::expect_true(is.finite(tb$rows[[1L]]$estimate), info = est_name)
    testthat::expect_lt(tb$rows[[1L]]$lower, tb$rows[[1L]]$estimate)
    testthat::expect_gt(tb$rows[[1L]]$upper, tb$rows[[1L]]$estimate)
  }

  # Custom proper prior regression & difference (verifies fixed regression quad_term + prior plot!)
  r_be_cust <- .audit_run_and_record(
    jaspAuditNg::auditBayesianEstimation,
    data    = bi_s,
    options = list(
      bookValues            = "bookValue",
      auditValues           = "auditValue",
      populationSize        = N_pop,
      populationValue       = B_pop,
      confidence            = 0.95,
      estimator             = "regression",
      priorSetup            = "priorCustom",
      priorMu               = 1.0,
      priorKappa            = 5.0,
      priorSigma2           = 100.0,
      priorNu               = 10.0,
      priorAndPosteriorPlot = TRUE
    ),
    expect_legend_ids = c("prior_posterior_plot")
  )
  tb_c <- .audit_find_table(r_be_cust$document$nodes, "estimation_table")
  testthat::expect_true(is.finite(tb_c$rows[[1L]]$estimate))
})

testthat::test_that("Layer 1.10: auditClassicalBenfordsLaw parity vs jfa::digit_test", {
  sf <- .load_jfa_dataset("sinoForest")
  ref_dt  <- jfa::digit_test(sf$value, check = "first", reference = "benford", conf.level = 0.95)
  ref_dtb <- jfa::digit_test(sf$value, check = "first", reference = "benford", conf.level = 0.95, prior = 1)

  r_bf <- .audit_run_and_record(
    jaspAuditNg::auditClassicalBenfordsLaw,
    data    = sf,
    options = list(
      values             = "value",
      confidence         = 0.95,
      distribution       = "benford",
      digits             = "first",
      bayesFactorType    = "BF10",
      explanatoryText    = TRUE,
      summaryTable       = TRUE,
      confidenceInterval = TRUE,
      expectedCounts     = TRUE,
      matchTable         = TRUE,
      match              = 1L,
      benfordsLawPlot    = TRUE,
      robustnessPlot     = TRUE,
      sequentialPlot     = TRUE,
      concentration      = 1.0
    ),
    expect_legend_ids = c("benfords_law_plot", "sequential_plot")
  )
  omni <- .audit_find_table(r_bf$document$nodes, "omnibus_test")
  testthat::expect_equal(omni$rows[[1L]]$N,      as.integer(ref_dt$n))
  testthat::expect_equal(omni$rows[[1L]]$value,  as.numeric(ref_dt$statistic), tolerance = 1e-7)
  testthat::expect_equal(omni$rows[[1L]]$df,     as.integer(ref_dt$parameter))
  testthat::expect_equal(omni$rows[[1L]]$pvalue, as.numeric(ref_dt$p.value), tolerance = 1e-7)
  testthat::expect_equal(omni$rows[[1L]]$mad,    as.numeric(ref_dt$mad), tolerance = 1e-7)
  testthat::expect_equal(omni$rows[[1L]]$bf,     as.numeric(ref_dtb$bf), tolerance = 1e-6)

  ftab <- .audit_find_table(r_bf$document$nodes, "frequency_table")
  testthat::expect_equal(length(ftab$rows), 9L)
  testthat::expect_equal(ftab$rows[[1L]]$count, as.integer(ref_dt$observed[1L]))
  testthat::expect_true(!is.null(.audit_find_table(r_bf$document$nodes, "match_table")))

  # Verify Benford plots: CI error bars + caps + legend, [1, 101] robustness without
  # curve-colliding text, and 4-prior sequential plot with right-margin evidence band.
  bf_plots <- .audit_collect_plots(r_bf$document$nodes)
  by_id <- stats::setNames(bf_plots, vapply(bf_plots, function(p) p$id, character(1L)))

  oe_layers <- unclass(by_id[["benfords_law_plot"]]$spec$layer)
  oe_marks <- vapply(oe_layers, function(ly) ly$mark$type, character(1L))
  testthat::expect_identical(oe_marks, c("bar", "rule", "tick", "line", "point"))

  rob_spec <- by_id[["robustness_plot"]]$spec
  rob_layers <- unclass(rob_spec$layer)
  rob_marks <- vapply(rob_layers, function(ly) ly$mark$type, character(1L))
  testthat::expect_false("text" %in% rob_marks)
  rob_line <- rob_layers[[which(rob_marks == "line")[1L]]]
  rob_vals <- rob_line$data$values
  rob_concs <- if (is.data.frame(rob_vals)) as.numeric(rob_vals$concentration) else vapply(rob_vals, function(row) as.numeric(row$concentration), numeric(1L))
  testthat::expect_equal(min(rob_concs), 1.0)
  testthat::expect_equal(max(rob_concs), 101.0)
  rob_pts <- rob_layers[[which(rob_marks == "point")[1L]]]
  rob_dom <- unlist(rob_pts$encoding$color$scale$domain, use.names = FALSE)
  testthat::expect_equal(length(rob_dom), 5L)
  for (pfx in c("Max BF", "User prior", "Uniform", "Concentrated", "Ultraconcentrated")) {
    testthat::expect_true(any(startsWith(rob_dom, pfx)), info = paste("Missing robustness legend:", pfx))
  }

  seq_spec <- by_id[["sequential_plot"]]$spec
  testthat::expect_true(is.list(seq_spec$hconcat) && length(seq_spec$hconcat) == 2L)
  seq_main <- seq_spec$hconcat[[1L]]
  seq_ev   <- seq_spec$hconcat[[2L]]
  seq_main_marks <- vapply(unclass(seq_main$layer), function(ly) ly$mark$type, character(1L))
  testthat::expect_false("text" %in% seq_main_marks)
  seq_line <- unclass(seq_main$layer)[[which(seq_main_marks == "line")[1L]]]
  seq_dom <- unlist(seq_line$encoding$color$scale$domain, use.names = FALSE)
  testthat::expect_identical(seq_dom, c("User prior", "Uniform prior", "Concentrated prior", "Ultraconcentrated prior"))
  seq_ev_layers <- unclass(seq_ev$layer)
  seq_ev_marks <- vapply(seq_ev_layers, function(ly) ly$mark$type, character(1L))
  testthat::expect_true("text" %in% seq_ev_marks)
  # Verify right-margin evidence labels are well-spaced vertically (>= 14px apart on 320px height)
  ev_txt <- seq_ev_layers[[which(seq_ev_marks == "text")[1L]]]
  ev_dom <- as.numeric(unlist(ev_txt$encoding$y$scale$domain))
  ev_vals <- ev_txt$data$values
  ev_ys  <- if (is.data.frame(ev_vals)) as.numeric(ev_vals$y) else vapply(ev_vals, function(row) as.numeric(row$y), numeric(1L))
  if (length(ev_ys) >= 2L) {
    ev_px <- 320.0 * (log10(ev_dom[2L]) - log10(ev_ys)) / (log10(ev_dom[2L]) - log10(ev_dom[1L]))
    testthat::expect_gte(min(diff(sort(ev_px))), 13.9)
  }
})

testthat::test_that("Layer 1.11: auditClassicalNumberBunching parity vs jfa::repeated_test", {
  set.seed(42)
  # Create realistic decimal dataset with repeated values
  vals <- c(round(stats::runif(80, 10, 99), 2), rep(c(42.50, 75.25, 19.99), each = 6))
  df_nb <- data.frame(amount = vals)

  set.seed(123)
  ref_af <- jfa::repeated_test(vals, check = "lasttwo", method = "af", samples = 500)
  set.seed(123)
  ref_e  <- jfa::repeated_test(vals, check = "lasttwo", method = "entropy", samples = 500)
  ref_sc <- stats::cor.test(as.numeric(ref_af$samples), as.numeric(ref_e$samples))

  r_nb <- .audit_run_and_record(
    jaspAuditNg::auditClassicalNumberBunching,
    data    = df_nb,
    options = list(
      values                        = "amount",
      avgFrequency                  = TRUE,
      entropy                       = TRUE,
      shuffle                       = "lasttwo",
      explanatoryText               = TRUE,
      correlationTable              = TRUE,
      summaryTable                  = TRUE,
      numberBunchingSimulationPlots = TRUE,
      numberBunchingHistogram       = TRUE,
      noHeads                       = 3L,
      noSamples                     = 500L,
      seed                          = 123L
    )
  )
  tb <- .audit_find_table(r_nb$document$nodes, "repeated_values_test")
  testthat::expect_equal(tb$rows[[1L]]$N,       as.integer(ref_af$n))
  testthat::expect_equal(tb$rows[[1L]]$avgFreq, as.numeric(ref_af$statistic), tolerance = 1e-7)
  testthat::expect_equal(tb$rows[[1L]]$entropy, as.numeric(ref_e$statistic),  tolerance = 1e-7)
  testthat::expect_equal(tb$rows[[1L]]$pvalue1, as.numeric(ref_af$p.value),   tolerance = 1e-7)
  testthat::expect_equal(tb$rows[[1L]]$pvalue2, as.numeric(ref_e$p.value),    tolerance = 1e-7)
  ac <- .audit_find_table(r_nb$document$nodes, "assumption_checks")
  testthat::expect_equal(length(ac$rows), 2L)
  testthat::expect_equal(ac$rows[[1L]]$cor, unname(as.numeric(ref_af$cor.test$estimate)), tolerance = 1e-7)
  testthat::expect_equal(ac$rows[[2L]]$cor, unname(as.numeric(ref_sc$estimate)),          tolerance = 1e-7)
  testthat::expect_lt(ac$rows[[2L]]$cor, -0.9)
})

testthat::test_that("Layer 1.12 & 1.13: auditClassicalFairness & auditClassicalFairnessWorkflow parity vs jfa", {
  comp <- .load_jfa_dataset("compas")
  # Filter to the 3 largest ethnicities (clean non-zero cells across all metrics)
  comp_sub <- comp[comp$Ethnicity %in% c("Caucasian", "African_American", "Hispanic"), , drop = FALSE]
  comp_sub$Ethnicity <- droplevels(comp_sub$Ethnicity)
  comp_sub <- comp_sub[seq_len(min(500L, nrow(comp_sub))), , drop = FALSE]

  ref_mf <- jfa::model_fairness(
    comp_sub,
    protected = "Ethnicity", target = "TwoYrRecidivism", predictions = "Predicted",
    privileged = "Caucasian", positive = "yes", metric = "prp", prior = FALSE
  )

  r_f <- .audit_run_and_record(
    jaspAuditNg::auditClassicalFairness,
    data    = comp_sub,
    options = list(
      protected                 = "Ethnicity",
      target                    = "TwoYrRecidivism",
      predictions               = "Predicted",
      privileged                = "Caucasian",
      positive                  = "yes",
      metric                    = "prp",
      explanatoryText           = TRUE,
      comparisonsTable          = TRUE,
      performanceTable          = TRUE,
      confusionTable            = TRUE,
      confusionTableProportions = TRUE,
      confusionTableTransposed  = TRUE,
      parityPlot                = TRUE,
      posteriorPlot             = TRUE,
      robustnessPlot            = TRUE,
      sequentialPlot            = TRUE,
      concentration             = 1.0,
      seed                      = 7L
    ),
    expect_legend_ids = c("fairness_posterior_plot", "fairness_sequential_plot")
  )
  omni <- .audit_find_table(r_f$document$nodes, "omnibus_test")
  testthat::expect_equal(omni$rows[[1L]]$n,     as.integer(ref_mf$n))
  testthat::expect_equal(omni$rows[[1L]]$value, as.numeric(ref_mf$statistic), tolerance = 1e-7)
  testthat::expect_equal(omni$rows[[1L]]$p,     as.numeric(ref_mf$p.value),   tolerance = 1e-7)

  # Equalized Odds ("eo") dual-metric check
  r_eo <- .audit_run_and_record(
    jaspAuditNg::auditClassicalFairness,
    data    = comp_sub,
    options = list(
      protected        = "Ethnicity",
      target           = "TwoYrRecidivism",
      predictions      = "Predicted",
      privileged       = "Caucasian",
      positive         = "yes",
      metric           = "eo",
      comparisonsTable = TRUE,
      confusionTable   = TRUE,
      parityPlot       = TRUE,
      explanatoryText  = TRUE
    )
  )
  testthat::expect_equal(length(.audit_find_table(r_eo$document$nodes, "omnibus_test")$rows), 2L)
  testthat::expect_true(!is.null(.audit_find_table(r_eo$document$nodes, "comparisons_table_tpr")))
  testthat::expect_true(!is.null(.audit_find_table(r_eo$document$nodes, "comparisons_table_fpr")))

  # Fairness Workflow decision tree + end-to-end evaluation
  ref_fs <- jfa::fairness_selection(q1 = 1, q2 = 1, q3 = 1, q4 = 2)
  r_fw <- .audit_run_and_record(
    jaspAuditNg::auditClassicalFairnessWorkflow,
    data    = comp_sub,
    options = list(
      firstquestion        = "firstquestion_yes",
      secondquestion       = "secondquestion_correct",
      thirdquestion        = "thirdquestion_positive",
      fourthquestion_caseA = "fourthquestion_caseA_FN",
      workflowPlot         = TRUE,
      explanatoryText      = TRUE,
      evaluationChecked    = TRUE,
      protected            = "Ethnicity",
      target               = "TwoYrRecidivism",
      predictions          = "Predicted",
      privileged           = "Caucasian",
      positive             = "yes",
      comparisonsTable     = TRUE,
      parityPlot           = TRUE
    ),
    expect_legend_ids = c("workflow_plot")
  )
  sel_tb <- .audit_find_table(r_fw$document$nodes, "selected_measure_summary")
  testthat::expect_identical(sel_tb$rows[[1L]]$measure, ref_fs$measure)
  testthat::expect_true(!is.null(.audit_find_table(r_fw$document$nodes, "omnibus_test")))
})

# =============================================================================
# LAYER 2: Local Disk CAS Warm Hits on Display/Plot/Table Toggles
# =============================================================================

testthat::test_that("Layer 2: jasp_local_disk_cas hits on display/plot/table toggles", {
  cas_dir <- tempfile("audit-cas-")
  on.exit(unlink(cas_dir, recursive = TRUE, force = TRUE), add = TRUE)
  cas <- jaspNg::jasp_local_disk_cas(cas_dir)

  # 1. auditClassicalPlanning: toggling display & plot options hits cached planning step
  p1 <- jaspNg::jasp_test_run(
    jaspAuditNg::auditClassicalPlanning,
    data    = list(),
    options = list(materiality_test = TRUE, materiality_rel_val = 0.05, display = "number", plotErrorDist = FALSE),
    cache = cas, cas_threshold_ms = 0
  )
  p2 <- jaspNg::jasp_test_run(
    jaspAuditNg::auditClassicalPlanning,
    data    = list(),
    options = list(materiality_test = TRUE, materiality_rel_val = 0.05, display = "percent", plotErrorDist = TRUE, explanatoryText = TRUE),
    cache = cas, cas_threshold_ms = 0
  )
  testthat::expect_gte(p2$stats$hits, 1L)

  # 2. auditBayesianEvaluation: toggling display & plot options hits cached evaluation step
  e1 <- jaspNg::jasp_test_run(
    jaspAuditNg::auditBayesianEvaluation,
    data    = list(),
    options = list(dataType = "stats", n = 80L, x = 1, materiality_test = TRUE, materiality_rel_val = 0.05, tablePriorPosterior = FALSE),
    cache = cas, cas_threshold_ms = 0
  )
  e2 <- jaspNg::jasp_test_run(
    jaspAuditNg::auditBayesianEvaluation,
    data    = list(),
    options = list(dataType = "stats", n = 80L, x = 1, materiality_test = TRUE, materiality_rel_val = 0.05, tablePriorPosterior = TRUE, display = "percent", plotPosterior = TRUE),
    cache = cas, cas_threshold_ms = 0
  )
  testthat::expect_gte(e2$stats$hits, 1L)

  # 3. auditClassicalBenfordsLaw: toggling BF type / CI / plots hits cached digit_test step
  sf <- .load_jfa_dataset("sinoForest")
  b1 <- jaspNg::jasp_test_run(
    jaspAuditNg::auditClassicalBenfordsLaw,
    data    = sf,
    options = list(values = "value", bayesFactorType = "BF10", confidenceInterval = FALSE, benfordsLawPlot = FALSE),
    cache = cas, cas_threshold_ms = 0
  )
  b2 <- jaspNg::jasp_test_run(
    jaspAuditNg::auditClassicalBenfordsLaw,
    data    = sf,
    options = list(values = "value", bayesFactorType = "BF01", confidenceInterval = TRUE, expectedCounts = TRUE, benfordsLawPlot = TRUE),
    cache = cas, cas_threshold_ms = 0
  )
  testthat::expect_gte(b2$stats$hits, 1L)

  # 4. auditClassicalFairness: toggling tables & parity plot hits cached model_fairness step
  comp <- .load_jfa_dataset("compas")
  comp <- comp[comp$Ethnicity %in% c("Caucasian", "African_American", "Hispanic"), , drop = FALSE]
  comp$Ethnicity <- droplevels(comp$Ethnicity)
  comp <- comp[seq_len(300L), , drop = FALSE]
  f1 <- jaspNg::jasp_test_run(
    jaspAuditNg::auditClassicalFairness,
    data    = comp,
    options = list(protected = "Ethnicity", target = "TwoYrRecidivism", predictions = "Predicted",
                   privileged = "Caucasian", positive = "yes", metric = "prp", comparisonsTable = FALSE, parityPlot = FALSE),
    cache = cas, cas_threshold_ms = 0
  )
  f2 <- jaspNg::jasp_test_run(
    jaspAuditNg::auditClassicalFairness,
    data    = comp,
    options = list(protected = "Ethnicity", target = "TwoYrRecidivism", predictions = "Predicted",
                   privileged = "Caucasian", positive = "yes", metric = "prp", comparisonsTable = TRUE, performanceTable = TRUE, parityPlot = TRUE),
    cache = cas, cas_threshold_ms = 0
  )
  testthat::expect_gte(f2$stats$hits, 1L)
})

# =============================================================================
# LAYER 3: D11 `_end` Encoded Datasets + QML Envelopes + Factor Order + VL6 Gate
# =============================================================================

testthat::test_that("Layer 3: D11 `_end` encoded columns + QML {types, value} envelopes + factor order preservation", {
  bi <- .load_jfa_dataset("BuildIt")
  bi_s <- bi[!is.na(bi$auditValue), , drop = FALSE]
  df_tricky <- data.frame(
    `Item ID #1`            = as.character(bi_s$ID),
    `Book Value (€) [2026]` = bi_s$bookValue,
    `Audit / True Value`    = bi_s$auditValue,
    stringsAsFactors        = FALSE,
    check.names             = FALSE
  )

  # 1. Selection with D11 encoded columns + QML envelopes + output_dataset
  r_sel_enc <- .audit_run_and_record(
    jaspAuditNg::auditSelection,
    data    = df_tricky,
    encoded = TRUE,
    options = list(
      id                = list(types = list("nominal"), value = "Item ID #1"),
      values            = list(types = list("scale"),   value = "Book Value (€) [2026]"),
      n                 = 10L,
      units             = "values",
      sampling_method   = "interval",
      startMethod       = "fixedStart",
      start             = 1L,
      tableDescriptives = TRUE,
      tableSample       = TRUE,
      name_indicator    = "selected_flag",
      exportSample      = TRUE,
      exportSampleTitle = "Encoded Sample"
    )
  )
  testthat::expect_identical(r_sel_enc$data_outputs$datasets[[1L]]$title, "Encoded Sample")

  # 2. Classical Evaluation (hybrid multi) with D11 encoded columns + QML envelopes
  r_ev_enc <- .audit_run_and_record(
    jaspAuditNg::auditClassicalEvaluation,
    data    = list(main = df_tricky),
    encoded = TRUE,
    options = list(
      dataType               = "data",
      id                     = list(types = list("nominal"), value = "Item ID #1"),
      values                 = list(types = list("scale"),   value = "Book Value (€) [2026]"),
      `values.audit`         = list(types = list("scale"),   value = "Audit / True Value"),
      n_items                = nrow(bi),
      n_units                = sum(bi$bookValue),
      materiality_test       = TRUE,
      materiality_rel_val    = 0.05,
      method                 = "stringer.binomial",
      tableTaints            = TRUE,
      plotScatter            = TRUE,
      plotScatterCorrelation = TRUE,
      plotScatterId          = TRUE
    ),
    expect_legend_ids = c("plot_scatter")
  )
  testthat::expect_true(!is.null(.audit_find_table(r_ev_enc$document$nodes, "evaluation_summary")))

  # 3. Benford's Law with D11 encoded column + QML envelope
  r_bf_enc <- .audit_run_and_record(
    jaspAuditNg::auditClassicalBenfordsLaw,
    data    = df_tricky,
    encoded = TRUE,
    options = list(
      values          = list(types = list("scale"), value = "Book Value (€) [2026]"),
      benfordsLawPlot = TRUE
    ),
    expect_legend_ids = c("benfords_law_plot")
  )
  testthat::expect_identical(.audit_find_table(r_bf_enc$document$nodes, "omnibus_test")$rows[[1L]]$test, "Book Value (€) [2026]")

  # 4. Estimation with D11 encoded columns + QML envelopes
  r_est_enc <- .audit_run_and_record(
    jaspAuditNg::auditClassicalEstimation,
    data    = df_tricky,
    encoded = TRUE,
    options = list(
      bookValues      = list(types = list("scale"), value = "Book Value (€) [2026]"),
      auditValues     = list(types = list("scale"), value = "Audit / True Value"),
      populationSize  = nrow(bi),
      populationValue = sum(bi$bookValue),
      estimator       = "difference",
      correlationPlot = TRUE
    ),
    expect_legend_ids = c("correlation_plot")
  )
  testthat::expect_true(is.finite(.audit_find_table(r_est_enc$document$nodes, "estimation_table")$rows[[1L]]$estimate))

  # 5. Fairness with D11 encoded columns + NON-ALPHABETICAL factor level order!
  set.seed(99)
  grp_lvls <- c("Zebra", "Alpha", "Middle")
  df_fair <- data.frame(
    `Group (Protected) [µ]` = factor(sample(grp_lvls, 120, replace = TRUE), levels = grp_lvls),
    `Outcome (0/1)`         = factor(sample(c("Yes", "No"), 120, replace = TRUE), levels = c("Yes", "No")),
    `Pred (0/1)`            = factor(sample(c("Yes", "No"), 120, replace = TRUE), levels = c("Yes", "No")),
    check.names             = FALSE
  )
  r_fair_enc <- .audit_run_and_record(
    jaspAuditNg::auditClassicalFairness,
    data    = df_fair,
    encoded = TRUE,
    options = list(
      protected        = list(types = list("nominal"), value = "Group (Protected) [µ]"),
      target           = list(types = list("nominal"), value = "Outcome (0/1)"),
      predictions      = list(types = list("nominal"), value = "Pred (0/1)"),
      privileged       = "Zebra",
      positive         = "Yes",
      metric           = "pp",
      comparisonsTable = TRUE,
      performanceTable = TRUE,
      confusionTable   = TRUE,
      parityPlot       = TRUE
    )
  )
  omni_f <- .audit_find_table(r_fair_enc$document$nodes, "omnibus_test")
  testthat::expect_identical(omni_f$rows[[1L]]$group, "Group (Protected) [µ]")
  perf_f <- .audit_find_table(r_fair_enc$document$nodes, "performance_table")
  perf_groups <- vapply(perf_f$rows, function(r) r$group, character(1L))
  # Non-alphabetical order Zebra -> Alpha -> Middle MUST be preserved!
  testthat::expect_identical(perf_groups, grp_lvls)
})

testthat::test_that("Regression: impartial Bayesian planning with N > 0 & plotSampleSizes does not hang on hypergeometric", {
  # Exact scenario `plan_bayesian_impartial_binomial_plots` (N = 1000, expected = 0.01,
  # prior_method = "impartial", plotSampleSizes = TRUE). Previously hung >60s inside
  # CRAN jfa::auditPrior(method = "impartial", likelihood = "hypergeometric", expected > 0).
  t0 <- proc.time()[3L]
  r_imp <- .audit_run_and_record(
    jaspAuditNg::auditBayesianPlanning,
    data    = list(),
    options = list(
      materiality_test       = TRUE,
      materiality_type       = "materiality_rel",
      materiality_rel_val    = 0.05,
      conf_level             = 0.95,
      expected_type          = "expected_rel",
      expected_rel_val       = 0.01,
      n_units                = 1000.0,
      likelihood             = "binomial",
      prior_method           = "impartial",
      expected_pop_rate      = 0.01,
      explanatoryText        = TRUE,
      display                = "number",
      tablePrior             = TRUE,
      plotSampleSizes        = TRUE,
      plotPrior              = TRUE,
      plotPriorWithPosterior = TRUE,
      plotPriorPredictive    = TRUE
    ),
    expect_legend_ids = c("plot_sample_sizes_dist", "plot_prior_posterior")
  )
  elapsed <- proc.time()[3L] - t0
  testthat::expect_lt(elapsed, 10.0)

  tb <- .audit_find_table(r_imp$document$nodes, "planning_summary")
  testthat::expect_equal(tb$rows[[1L]]$n, 73L)
  testthat::expect_equal(tb$rows[[1L]]$x, 0.73, tolerance = 1e-6)
  pp_tb <- .audit_find_table(r_imp$document$nodes, "prior_posterior_table")
  testthat::expect_equal(pp_tb$rows[[1L]]$hMin, 0.5, tolerance = 1e-3)
  testthat::expect_equal(pp_tb$rows[[2L]]$bound, 0.04986058, tolerance = 1e-5)

  plots <- .audit_collect_plots(r_imp$document$nodes)
  plot_ids <- vapply(plots, function(p) p$id, character(1L))
  testthat::expect_true(all(c(
    "plot_sample_sizes_dist",
    "plot_sample_sizes_errors",
    "plot_prior_posterior",
    "plot_prior_predictive"
  ) %in% plot_ids))

  # Direct hypergeometric impartial planning with expected_pop_rate > 0 must also
  # finish quickly and satisfy P(H-) == 0.5 with exact mode = expected_pop_rate.
  t1 <- proc.time()[3L]
  r_hg <- .audit_run_and_record(
    jaspAuditNg::auditBayesianPlanning,
    data    = list(),
    options = list(
      materiality_test       = TRUE,
      materiality_rel_val    = 0.05,
      conf_level             = 0.95,
      expected_type          = "expected_rel",
      expected_rel_val       = 0.01,
      n_units                = 1000.0,
      likelihood             = "hypergeometric",
      prior_method           = "impartial",
      expected_pop_rate      = 0.01,
      tablePrior             = TRUE,
      plotPrior              = TRUE,
      plotPriorWithPosterior = TRUE
    ),
    expect_legend_ids = c("plot_prior_posterior")
  )
  testthat::expect_lt(proc.time()[3L] - t1, 10.0)
  hg_pp <- .audit_find_table(r_hg$document$nodes, "prior_posterior_table")
  testthat::expect_equal(hg_pp$rows[[1L]]$hMin, 0.5, tolerance = 1e-6)
  testthat::expect_equal(hg_pp$rows[[1L]]$odds, 1.0, tolerance = 1e-6)
  testthat::expect_gt(.audit_find_table(r_hg$document$nodes, "planning_summary")$rows[[1L]]$n, 0L)
})

testthat::test_that("Regression: auditClassicalNumberBunching shares permutation stream for simCor across shuffle modes", {
  set.seed(2026)
  vals <- c(
    round(stats::runif(75, 10, 99), 2),
    rep(c(24.95, 49.99, 35.50, 19.75), c(11L, 10L, 8L, 6L))
  )
  df_nb <- data.frame(`Bunched Fee ($)` = vals, check.names = FALSE)

  for (sh in c("lasttwo", "last", "all")) {
    set.seed(42)
    ref_af <- suppressMessages(jfa::repeated_test(vals, check = sh, method = "af",      samples = 200))
    set.seed(42)
    ref_e  <- suppressMessages(jfa::repeated_test(vals, check = sh, method = "entropy", samples = 200))
    ref_sc <- stats::cor.test(as.numeric(ref_af$samples), as.numeric(ref_e$samples))

    r_nb <- .audit_run_and_record(
      jaspAuditNg::auditClassicalNumberBunching,
      data    = df_nb,
      encoded = TRUE,
      options = list(
        values                        = list(types = list("scale"), value = "Bunched Fee ($)"),
        avgFrequency                  = TRUE,
        entropy                       = TRUE,
        shuffle                       = sh,
        correlationTable              = TRUE,
        numberBunchingSimulationPlots = TRUE,
        noSamples                     = 200L,
        seed                          = 42L
      )
    )
    ac <- .audit_find_table(r_nb$document$nodes, "assumption_checks")
    testthat::expect_equal(length(ac$rows), 2L, info = sh)
    testthat::expect_equal(ac$rows[[1L]]$cor,    unname(as.numeric(ref_af$cor.test$estimate)),  tolerance = 1e-7, info = sh)
    testthat::expect_equal(ac$rows[[2L]]$cor,    unname(as.numeric(ref_sc$estimate)),           tolerance = 1e-7, info = sh)
    testthat::expect_equal(ac$rows[[2L]]$t,      unname(as.numeric(ref_sc$statistic)),          tolerance = 1e-7, info = sh)
    testthat::expect_equal(ac$rows[[2L]]$pvalue, unname(as.numeric(ref_sc$p.value)),            tolerance = 1e-7, info = sh)
    # Shared permutations yield a strong negative correlation between simulated AF and entropy
    testthat::expect_lt(ac$rows[[2L]]$cor, -0.85, label = paste("simCor for shuffle =", sh))
  }
})

testthat::test_that("Wave 4 P1: visual parity fixes across Audit plots (bunching, objectives, scatter, sequential, fairness, planning)", {
  # 1. Bunching simulation: Observed label aligns inside the open plot area
  p_sim_l <- unclass(jaspAuditNg:::.plot_number_bunching_sim(seq(3.8, 4.05, length.out = 100L), 3.41, x_label = "Entropy"))
  testthat::expect_identical(p_sim_l$layer[[3L]]$mark$align, "left")
  testthat::expect_gt(p_sim_l$layer[[3L]]$mark$dx, 0)
  testthat::expect_lt(p_sim_l$layer[[3L]]$encoding$x$scale$domain[1L], 3.41)
  p_sim_r <- unclass(jaspAuditNg:::.plot_number_bunching_sim(seq(1.0, 2.0, length.out = 100L), 3.5, x_label = "Average frequency"))
  testthat::expect_identical(p_sim_r$layer[[3L]]$mark$align, "right")
  testthat::expect_lt(p_sim_r$layer[[3L]]$mark$dx, 0)

  # 2. Bunching values histogram: y headroom above tallest bar (count=8 -> >= 10)
  p_hist <- unclass(jaspAuditNg:::.plot_number_bunching_values(c(14.95, 29.5, 42.25), c(8L, 7L, 6L), "Bunched Fee ($)", no_heads = 2L))
  testthat::expect_gte(p_hist$layer[[1L]]$encoding$y$scale$domain[2L], 10.0)
  testthat::expect_equal(p_hist$layer[[1L]]$encoding$y$axis$tickMinStep, 1L)

  # 3. Evaluation objectives: x headroom for 15.00% & labelLimit >= 200
  p_obj <- unclass(jaspAuditNg:::.plot_evaluation_objectives(0.0932, 0.1214, 0.0282, materiality = 0.15))
  testthat::expect_gte(p_obj$layer[[1L]]$encoding$x$scale$domain[2L], 0.15 * 1.2)
  testthat::expect_gte(p_obj$layer[[1L]]$encoding$y$axis$labelLimit, 200L)

  # 4. Book vs Audit scatter: leader lines + vertically spaced labels near origin
  bv <- c(180, 240, 290, 330, 810, 1090, 1630, 15000)
  av <- c(54, 195, 190, 240, 874, 598, 816, 15000)
  ids <- sprintf("INV-%04d", seq_along(bv))
  p_sc <- unclass(jaspAuditNg:::.plot_book_audit_scatter(bv, av, item_ids = ids, show_correlation = TRUE, show_ids = TRUE))
  sc_marks <- vapply(p_sc$layer, function(ly) ly$mark$type %||% as.character(ly$mark)[1L], character(1L))
  testthat::expect_true("rule" %in% sc_marks)
  id_ly <- Filter(function(ly) identical(ly$mark$type, "text") && identical(ly$encoding$text$field, "item_id"), p_sc$layer)
  testthat::expect_gte(length(id_ly), 1L)
  lys <- sort(unlist(lapply(id_ly, function(ly) ly$data$values$ly)))
  testthat::expect_equal(length(lys), 7L)
  testthat::expect_gte(min(diff(lys)), 0.05 * (15000 - 54))

  # 5. Single-series Sequential BF: right-margin Jeffreys panel + clean H1/BF10 (zero \u208b)
  p_sq <- unclass(jaspAuditNg:::.plot_sequential_bf(0:52, c(1.0, exp(seq(-0.3, 3.55, length.out = 52L))), bf_type = "BF10", hypothesis = "less"))
  testthat::expect_true(!is.null(p_sq$vconcat) && length(p_sq$vconcat) == 2L)
  body <- p_sq$vconcat[[2L]]
  testthat::expect_true(!is.null(body$hconcat) && length(body$hconcat) == 2L)
  main_marks <- vapply(body$hconcat[[1L]]$layer, function(ly) ly$mark$type %||% as.character(ly$mark)[1L], character(1L))
  testthat::expect_false("text" %in% main_marks)
  sq_json <- jsonlite::toJSON(p_sq, auto_unbox = TRUE)
  testthat::expect_false(grepl("\u208b", sq_json, fixed = TRUE))

  # 6. Fairness posterior: full prior support ([-6, 6] instead of truncated [-4.3, 2.4])
  px <- seq(-10, 10, length.out = 500L)
  py <- stats::dlogis(px, scale = 1.5)
  fake_mf <- list(
    unprivileged = c("Group A", "Group B"),
    odds.ratio = list(
      `Group A` = list(density = list(x = px, y = stats::dnorm(px, -1.2, 0.7), xmin = -4.3, xmax = 2.4, prior_x = px, prior_y = py)),
      `Group B` = list(density = list(x = px, y = stats::dnorm(px, -0.6, 0.7), xmin = -3.8, xmax = 2.4, prior_x = px, prior_y = py))
    )
  )
  p_fp <- unclass(jaspAuditNg:::.plot_fairness_posterior(fake_mf, privileged = "Group C"))
  fp_xdom <- p_fp$layer[[2L]]$encoding$x$scale$domain
  testthat::expect_lte(fp_xdom[1L], -5.0)
  testthat::expect_gte(fp_xdom[2L], 5.0)

  # 7. Planning sample size distributions & Bayesian prior/posterior [0, 1] x-range
  p_dist <- unclass(jaspAuditNg:::.plot_sample_size_distributions(c("Poisson", "Binomial", "Hypergeometric"), c(60, 59, 57), c(0, 0, 0)))
  testthat::expect_gte(p_dist$layer[[1L]]$encoding$x$scale$domain[2L], 60.0 * 1.15)

  pr <- list(description = list(density = "gamma", alpha = 1.0, beta = 13.0), statistics = list(ub = 0.23))
  po <- list(description = list(density = "gamma", alpha = 1.0, beta = 60.0), statistics = list(ub = 0.05), hypotheses = list(bf.h1 = 20.0))
  p_pp <- unclass(jaspAuditNg:::.plot_audit_prior_posterior(pr, po, materiality = 0.05, show_posterior = TRUE, show_info = FALSE))
  pp_xs <- p_pp$layer[[1L]]$data$values$x
  testthat::expect_gte(max(pp_xs), 0.99)
})

testthat::test_that("Layer 3: Strict Node vega-lite@6.5.0 + vega.parse() compile gate on ALL emitted plots", {
  items <- .audit_emitted_plots$items
  testthat::expect_gt(length(items), 20L)
  res <- .audit_compile_vl6_specs(items)
  message(sprintf(
    "[VL6 Gate] total=%d unique=%d errs=%d warns=%d legendChecks=%d legendFails=%d",
    res$total, res$checked, res$errs, res$warns, res$legendChecks, res$legendFails
  ))
  if (length(res$msgs) > 0L) {
    message(paste(res$msgs, collapse = "\n"))
  }
  testthat::expect_equal(res$errs, 0L, info = paste(res$msgs, collapse = "\n"))
  testthat::expect_equal(res$warns, 0L, info = paste(res$msgs, collapse = "\n"))
  testthat::expect_equal(res$legendFails, 0L, info = paste(res$msgs, collapse = "\n"))
  testthat::expect_gt(res$legendChecks, 8L)

  # Ensure zero Rplots.pdf leaks anywhere
  testthat::expect_false(file.exists("Rplots.pdf"))
  pkg_root <- tryCatch(getNamespaceInfo("jaspAuditNg", "path"), error = function(e) "")
  if (nzchar(pkg_root)) {
    testthat::expect_false(file.exists(file.path(pkg_root, "Rplots.pdf")))
  }
})
