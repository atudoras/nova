library(testthat)
library(NOVA)

# Helper: minimal long-format data frame mimicking process_mea_flexible output
make_raw_data <- function() {
  data.frame(
    Well       = rep(c("A1", "B1"), each = 4),
    Treatment  = rep(c("Control", "Drug"), each = 4),
    Genotype   = "WT",
    Timepoint  = "baseline",
    Variable   = rep(c("Mean Firing Rate (Hz)", "Burst Rate (Hz)"), 4),
    Value      = runif(8, 0, 5),
    stringsAsFactors = FALSE
  )
}

# Two plates that reuse well IDs. The combination heatmap keys its rows on the
# well, so this is where a Well-only key either merges two plates' wells or --
# when the plates disagree about the well's treatment -- fails outright.
make_two_plate_raw <- function(same_treatment = TRUE) {
  d <- expand.grid(Timepoint  = c("baseline", "1h"),
                   Well       = c("A1", "A2"),
                   Experiment = c("MEA001", "MEA002"),
                   Variable   = c("Mean Firing Rate (Hz)", "Burst Rate (Hz)",
                                  "Number of Spikes", "Synchrony Index"),
                   stringsAsFactors = FALSE)
  d$Treatment <- if (same_treatment) "Drug" else
    ifelse(d$Experiment == "MEA001", "Drug", "Control")
  d$Genotype <- "WT"
  d$Normalized_Value <- seq_len(nrow(d)) / 10
  d
}

test_that("combination heatmap keys rows on the well's plate-qualified identity", {
  # Regression: rows keyed on Well alone silently averaged MEA001_A1 with
  # MEA002_A1 into a single row.
  res <- create_mea_heatmaps_enhanced(
    data = make_two_plate_raw(), grouping_columns = c("Treatment", "Genotype"),
    split_by = "combination", save_plots = FALSE, verbose = FALSE)
  rn <- rownames(res$combination_result$data)
  expect_equal(length(rn), 4L)   # 2 plates x 2 wells, not 2 pooled wells
  expect_setequal(rn, c("MEA001_A1", "MEA001_A2", "MEA002_A1", "MEA002_A2"))
})

test_that("combination heatmap survives a well whose treatment differs by plate", {
  # Regression: this errored with "duplicate 'row.names' are not allowed",
  # because distinct(Well, Treatment, Genotype) produced two rows for A1.
  expect_no_error(
    res <- create_mea_heatmaps_enhanced(
      data = make_two_plate_raw(same_treatment = FALSE),
      grouping_columns = c("Treatment", "Genotype"),
      split_by = "combination", save_plots = FALSE, verbose = FALSE)
  )
  expect_equal(nrow(res$combination_result$annotation), 4L)
})

test_that("sample_id_columns actually keys the combination heatmap", {
  # It was documented as identifying samples while keying nothing. Dropping
  # Experiment must visibly pool the plates back together.
  res <- create_mea_heatmaps_enhanced(
    data = make_two_plate_raw(), grouping_columns = c("Treatment", "Genotype"),
    sample_id_columns = "Well",
    split_by = "combination", save_plots = FALSE, verbose = FALSE)
  expect_setequal(rownames(res$combination_result$data), c("A1", "A2"))
})

test_that("create_mea_heatmaps_enhanced accepts raw data frame with Value column", {
  df <- make_raw_data()
  expect_no_error(
    create_mea_heatmaps_enhanced(
      data         = df,
      value_column = "Value",
      verbose      = FALSE,
      save_plots   = FALSE
    )
  )
})

test_that("create_mea_heatmaps_enhanced use_raw=TRUE auto-switches value_column", {
  pr <- list(
    raw_data        = make_raw_data(),
    normalized_data = NULL,
    config_used     = NULL
  )
  expect_no_error(
    create_mea_heatmaps_enhanced(
      processing_result = pr,
      use_raw           = TRUE,
      verbose           = FALSE,
      save_plots        = FALSE
    )
  )
})

test_that("create_mea_heatmaps_enhanced title says 'Raw' not 'Normalized' when use_raw=TRUE", {
  pr <- list(
    raw_data        = make_raw_data(),
    normalized_data = NULL,
    config_used     = NULL
  )
  result <- create_mea_heatmaps_enhanced(
    processing_result = pr,
    use_raw           = TRUE,
    verbose           = FALSE,
    save_plots        = FALSE
  )
  expect_false(isTRUE(result$metadata$value_column == "Normalized_Value"))
})

test_that("create_mea_heatmaps_enhanced filter_treatments subsets data", {
  df <- data.frame(
    Well      = rep(c("A1","B1"), each = 2),
    Treatment = rep(c("PBS","KA"), each = 2),
    Genotype  = "WT",
    Timepoint = "baseline",
    Variable  = rep(c("Firing Rate","Burst Rate"), 2),
    Value     = runif(8),
    stringsAsFactors = FALSE
  )
  expect_no_error(
    create_mea_heatmaps_enhanced(
      data                = df,
      value_column        = "Value",
      filter_treatments   = "PBS",
      verbose             = FALSE,
      save_plots          = FALSE
    )
  )
})

test_that("create_mea_heatmaps_enhanced split_by returns one result per level", {
  df <- data.frame(
    Well      = rep(c("A1","A2","B1","B2"), each = 2),
    Treatment = rep(c("PBS","PBS","KA","KA"), each = 2),
    Genotype  = rep(c("WT","KO","WT","KO"), each = 2),
    Timepoint = "baseline",
    Variable  = rep(c("Firing Rate","Burst Rate"), 4),
    Value     = runif(8),
    stringsAsFactors = FALSE
  )
  result <- create_mea_heatmaps_enhanced(
    data         = df,
    value_column = "Value",
    split_by     = "Genotype",
    min_observations = 1,
    verbose      = FALSE,
    save_plots   = FALSE
  )
  expect_true("split_results" %in% names(result))
  expect_equal(length(result$split_results), 2)
  expect_true(all(c("WT","KO") %in% names(result$split_results)))
})

# Each split has 2 observations per variable, below the default
# min_observations = 3. Regression: the split recursion forwarded only some
# arguments, so a caller's min_observations never reached the splits and every
# split came back with no heatmaps.
make_small_split_data <- function() {
  data.frame(
    Well      = rep(c("A1","A2","B1","B2"), each = 2),
    Treatment = rep(c("PBS","PBS","KA","KA"), each = 2),
    Genotype  = rep(c("WT","KO","WT","KO"), each = 2),
    Timepoint = "baseline",
    Variable  = rep(c("Firing Rate","Burst Rate"), 4),
    Value     = c(1, 2, 3, 4, 5, 6, 7, 8),
    stringsAsFactors = FALSE
  )
}

test_that("split_by passes the caller's arguments to every split", {
  result <- suppressWarnings(create_mea_heatmaps_enhanced(
    data = make_small_split_data(), value_column = "Value", split_by = "Genotype",
    min_observations = 1, save_plots = FALSE, verbose = FALSE))
  for (lvl in c("WT", "KO")) {
    expect_s3_class(result$split_results[[lvl]]$treatment_heatmap$heatmap, "pheatmap")
  }
})

test_that("quality filtering that leaves nothing to plot says so", {
  w <- capture_warnings(
    result <- create_mea_heatmaps_enhanced(
      data = make_small_split_data(), value_column = "Value", split_by = "Genotype",
      save_plots = FALSE, verbose = FALSE))
  expect_true(any(grepl("2 observations, below min_observations = 3", w, fixed = TRUE)))
  expect_false(any(grepl("-Inf", w, fixed = TRUE)))
  expect_null(result$split_results$WT$treatment_heatmap)
  expect_false(is.null(result$split_results$WT$metadata))
})

# A metric that never varies across groups (no bursts anywhere) has no spread to
# divide by. Regression: that one column made apply_scaling() discard the whole
# z-scored matrix and return raw values under a "z_score scaling" title.
make_flat_metric_data <- function() {
  data.frame(
    Well      = sprintf("W%d", 1:9),
    Treatment = rep(c("Control", "DrugA", "DrugB"), each = 3),
    Genotype  = "WT",
    Timepoint = "baseline",
    Variable  = rep(c("Mean Firing Rate (Hz)", "Burst Rate (Hz)"), each = 9),
    Value     = c(1:9, rep(0, 9)),
    stringsAsFactors = FALSE
  )
}

test_that("one flat metric does not revert a z-score heatmap to raw values", {
  w <- capture_warnings(
    res <- create_mea_heatmaps_enhanced(data = make_flat_metric_data(),
                                        value_column = "Value",
                                        save_plots = FALSE, verbose = FALSE))
  m <- res$treatment_heatmap$scaled_data
  # Treatment means are 2, 5, 8: z-scores -1, 0, 1, whatever the flat column does.
  expect_equal(unname(m[, "Mean Firing Rate (Hz)"]), c(-1, 0, 1))
  expect_equal(unname(m[, "Burst Rate (Hz)"]), c(0, 0, 0))
  expect_true(any(grepl("Burst Rate (Hz)", w, fixed = TRUE)))
})

test_that("a single group z-scores to zero, never to its raw values", {
  w <- capture_warnings(
    res <- create_mea_heatmaps_enhanced(data = make_flat_metric_data(),
                                        value_column = "Value",
                                        save_plots = FALSE, verbose = FALSE))
  # Genotype has one level, so every column has one row and no spread.
  m <- res$genotype_heatmap$scaled_data
  expect_true(all(m == 0))
  expect_true(any(grepl("only one group", w, fixed = TRUE)))
})

test_that("a run with too few varying metrics to correlate still returns metadata", {
  # Regression: the correlation block's return() sat inside tryCatch(), so it
  # returned from the whole function and dropped the metadata.
  res <- suppressWarnings(create_mea_heatmaps_enhanced(
    data = make_flat_metric_data(), value_column = "Value",
    save_plots = FALSE, verbose = FALSE))
  expect_null(res$variable_correlation)
  expect_false(is.null(res$metadata))
})

make_flat_combo_data <- function() {
  d <- make_flat_metric_data()
  d$Genotype <- rep(c("WT", "KO", "WT"), 6)
  d
}

test_that("combination heatmap survives a metric that is flat in every well", {
  # Regression: scale() turned the flat column into NaN and clustering failed.
  w <- capture_warnings(
    res <- create_mea_heatmaps_enhanced(
      data = make_flat_combo_data(), value_column = "Value",
      split_by = "combination", save_plots = FALSE, verbose = FALSE))
  expect_s3_class(res$combination_result$heatmap, "pheatmap")
  expect_true(any(grepl("Burst Rate (Hz)", w, fixed = TRUE)))
})

test_that("combination heatmap with no usable values warns instead of failing", {
  d <- make_flat_combo_data()
  d$Value <- NA_real_
  expect_warning(
    res <- create_mea_heatmaps_enhanced(
      data = d, value_column = "Value",
      split_by = "combination", save_plots = FALSE, verbose = FALSE),
    "all variable columns are NA")
  expect_null(res$combination_result)
})

test_that("split_by = 'combination' creates a combination_result with pheatmap", {
  set.seed(42)
  df <- data.frame(
    Well      = rep(c("A1","A2","B1","B2"), each = 2),
    Treatment = rep(c("PBS","PBS","KA","KA"), each = 2),
    Genotype  = rep(c("WT","KO","WT","KO"), each = 2),
    Timepoint = "baseline",
    Variable  = rep(c("Firing Rate","Burst Rate"), 4),
    Value     = runif(8),
    stringsAsFactors = FALSE
  )
  result <- create_mea_heatmaps_enhanced(
    data         = df,
    value_column = "Value",
    split_by     = "combination",
    verbose      = FALSE,
    save_plots   = FALSE
  )
  expect_true("combination_result" %in% names(result))
  expect_s3_class(result$combination_result$heatmap, "pheatmap")
  expect_true(is.matrix(result$combination_result$data))
  expect_true(is.data.frame(result$combination_result$annotation))
})

# Two plates that reuse well IDs, three timepoints, four metrics. Metrics 1 and 2
# share a signal so the correlations are not all near zero.
make_correlation_data <- function() {
  set.seed(7)
  d <- expand.grid(Timepoint  = c("baseline", "1h", "2h"),
                   Well       = c("A1", "A2", "A3"),
                   Experiment = c("MEA001", "MEA002"),
                   stringsAsFactors = FALSE)
  d$Treatment <- ifelse(d$Well == "A1", "PBS", "KA")
  d$Genotype  <- "WT"
  shared <- rnorm(nrow(d))
  metrics <- list("Firing Rate" = shared + rnorm(nrow(d), sd = 0.5),
                  "Burst Rate"  = shared + rnorm(nrow(d), sd = 0.5),
                  "Synchrony"   = rnorm(nrow(d)),
                  "Spikes"      = rnorm(nrow(d)))
  do.call(rbind, lapply(names(metrics), function(v)
    cbind(d, Variable = v, Normalized_Value = metrics[[v]])))
}

test_that("variable correlation is the matrix a scaled PCA decomposes", {
  # Regression: row_number() in the sample ID gave every metric its own rows, so
  # no two metrics shared one, every r was NA and the heatmap was never drawn.
  d   <- make_correlation_data()
  pca <- pca_analysis_enhanced(normalized_data = d, verbose = FALSE)$pca_result
  r_pca <- pca$rotation %*% diag(pca$sdev^2) %*% t(pca$rotation)
  res <- suppressWarnings(create_mea_heatmaps_enhanced(
    data = d, save_plots = FALSE, verbose = FALSE))
  r <- res$variable_correlation$correlation_matrix
  expect_equal(dim(r), c(4L, 4L))
  expect_equal(r[rownames(r_pca), rownames(r_pca)], r_pca, ignore_attr = TRUE)
})

test_that("variable correlation title separates samples from independent wells", {
  res <- suppressWarnings(create_mea_heatmaps_enhanced(
    data = make_correlation_data(), save_plots = FALSE, verbose = FALSE))
  labels <- unlist(lapply(res$variable_correlation$heatmap$gtable$grobs,
                          function(g) g$label))
  expect_true("Variable Correlation - Pearson (18 samples from 6 wells)" %in% labels)
})

test_that("variable correlation draws metrics that are exactly proportional", {
  d <- make_correlation_data()
  d <- d[d$Variable == "Firing Rate", ]
  d2 <- transform(d, Variable = "Spikes", Normalized_Value = 10 * Normalized_Value)
  res <- suppressWarnings(create_mea_heatmaps_enhanced(
    data = rbind(d, d2), save_plots = FALSE, verbose = FALSE))
  expect_s3_class(res$variable_correlation$heatmap, "pheatmap")
  expect_equal(unname(res$variable_correlation$correlation_matrix), matrix(1, 2, 2))
})

test_that("a correlation heatmap that cannot be drawn says so", {
  # The two metrics never share a sample, so their r is undefined.
  d <- make_correlation_data()
  d <- d[(d$Variable == "Firing Rate" & d$Experiment == "MEA001") |
         (d$Variable == "Burst Rate"  & d$Experiment == "MEA002"), ]
  w <- capture_warnings(res <- create_mea_heatmaps_enhanced(
    data = d, create_individual_heatmaps = FALSE, create_combined_heatmap = FALSE,
    save_plots = FALSE, verbose = FALSE))
  expect_null(res$variable_correlation)
  expect_true(any(grepl("Variable correlation heatmap not drawn", w, fixed = TRUE)))
})
