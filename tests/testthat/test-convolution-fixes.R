# test-convolution-fixes.R
#
# Comprehensive tests for the convolution sampling and durations fixes

test_that("convolution preserves matrix dimensions (no 3x expansion)", {
  # Test case that previously caused 3x dimension expansion
  test_events <- data.frame(
    Onset = rep(c(2.0, 6.0, 10.0), 3),
    Run = rep(1:3, each = 3),
    Condition = rep(c("A", "B", "C"), 3),
    stringsAsFactors = FALSE
  )
  
  TRs_per_run <- 10
  n_runs <- 3
  expected_rows <- TRs_per_run * n_runs
  
  sframe <- fmrihrf::sampling_frame(rep(TRs_per_run, n_runs), TR = 2.0)
  emodel <- event_model(Onset ~ hrf(Condition), 
                        block = ~ Run, 
                        sampling_frame = sframe, 
                        data = test_events)
  
  dmat <- design_matrix(emodel)
  
  # Critical test: dimensions should match total TRs, not 3x
  expect_equal(nrow(dmat), expected_rows)
  
  # Should have 3 columns (one per condition)
  expect_equal(ncol(dmat), 3)
})

test_that("multi-run events are properly convolved (no zero columns)", {
  # Test case with events distributed across runs
  test_events <- data.frame(
    Onset = c(2.0, 6.0, 10.0,   # Run 1
              2.0, 6.0, 10.0,   # Run 2  
              2.0, 6.0, 10.0),  # Run 3
    Run = c(1, 1, 1, 2, 2, 2, 3, 3, 3),
    CondA = rep(c("old", "new", "old"), 3),
    CondB = c("X", "Y", "Y", "Y", "X", "Y", "Y", "X", "X"),
    stringsAsFactors = FALSE
  )
  
  sframe <- sampling_frame(rep(20, 3), TR = 1.5)
  emodel <- event_model(Onset ~ hrf(CondA, CondB, durations = 1.0), 
                        block = ~ Run, 
                        sampling_frame = sframe, 
                        data = test_events)
  
  dmat <- design_matrix(emodel)
  col_sums <- apply(dmat, 2, sum)
  
  # No column should have zero sum
  expect_true(all(col_sums > 0))
  
  # Check specific combinations exist
  expect_true("CondA_CondB_CondA.old_CondB.X" %in% colnames(dmat))
  expect_true("CondA_CondB_CondA.new_CondB.Y" %in% colnames(dmat))
})

test_that("durations from hrf() are properly propagated", {
  test_events <- data.frame(
    Onset = c(1.0, 5.0, 9.0),
    Run = rep(1, 3),
    Cond = c("A", "B", "A"),
    stringsAsFactors = FALSE
  )
  
  sframe <- sampling_frame(15, TR = 2.0)
  
  # Test 1: durations in hrf()
  emodel1 <- event_model(Onset ~ hrf(Cond, durations = 3.5), 
                         block = ~ Run, 
                         sampling_frame = sframe, 
                         data = test_events)
  
  event_term1 <- emodel1$terms[[1]]
  expect_equal(unique(event_term1$durations), 3.5)
  expect_equal(length(event_term1$durations), nrow(test_events))
  
  # Test 2: durations at model level
  emodel2 <- event_model(Onset ~ hrf(Cond), 
                         block = ~ Run, 
                         sampling_frame = sframe, 
                         data = test_events,
                         durations = 2.5)
  
  event_term2 <- emodel2$terms[[1]]
  expect_equal(unique(event_term2$durations), 2.5)
  
  # Test 3: hrf() durations override model-level
  emodel3 <- event_model(Onset ~ hrf(Cond, durations = 1.5), 
                         block = ~ Run, 
                         sampling_frame = sframe, 
                         data = test_events,
                         durations = 2.5)
  
  event_term3 <- emodel3$terms[[1]]
  expect_equal(unique(event_term3$durations), 1.5)
})

test_that("trialwise durations are properly propagated", {
  test_events <- data.frame(
    Onset = c(1.0, 4.0, 7.0, 10.0),
    Run = rep(1, 4),
    stringsAsFactors = FALSE
  )

  sframe <- sampling_frame(20, TR = 1.0)
  durations_vec <- c(0.5, 1.0, 2.0, 3.0)

  emodel <- event_model(Onset ~ trialwise(durations = durations_vec),
                        block = ~ Run,
                        sampling_frame = sframe,
                        data = test_events,
                        durations = 1.5)

  event_term <- emodel$terms[[1]]
  expect_equal(event_term$durations, durations_vec)
})

test_that("durations actually affect convolution output", {
  test_events <- data.frame(
    Onset = c(5.0, 15.0, 25.0),
    Run = rep(1, 3),
    Cond = c("A", "A", "A"),  # Same condition for comparison
    stringsAsFactors = FALSE
  )
  
  sframe <- sampling_frame(50, TR = 1.0)
  
  # Create models with different durations
  emodel_short <- event_model(Onset ~ hrf(Cond, durations = 0.5), 
                              block = ~ Run, 
                              sampling_frame = sframe, 
                              data = test_events)
  
  emodel_long <- event_model(Onset ~ hrf(Cond, durations = 5.0), 
                             block = ~ Run, 
                             sampling_frame = sframe, 
                             data = test_events)
  
  # Get design matrices
  dmat_short <- design_matrix(emodel_short)
  dmat_long <- design_matrix(emodel_long)
  
  # Column sums should be different
  sum_short <- sum(dmat_short)
  sum_long <- sum(dmat_long)
  
  expect_true(sum_long > sum_short * 2)
  
  # Peak values should also differ significantly
  peak_short <- max(dmat_short[,1])
  peak_long <- max(dmat_long[,1])
  
  expect_true(peak_long > peak_short * 2)
})

test_that("vector durations work correctly", {
  test_events <- data.frame(
    Onset = c(5.0, 15.0, 25.0, 35.0),
    Run = rep(1, 4),
    Cond = c("A", "B", "A", "B"),
    stringsAsFactors = FALSE
  )
  
  sframe <- sampling_frame(50, TR = 1.0)
  
  # Test with vector of durations - different duration for each event
  durations_vec <- c(0.5, 2.0, 5.0, 1.0)
  emodel <- event_model(Onset ~ hrf(Cond, durations = durations_vec), 
                        block = ~ Run, 
                        sampling_frame = sframe, 
                        data = test_events)
  
  event_term <- emodel$terms[[1]]
  expect_equal(event_term$durations, durations_vec)
  
  # Test that events with same condition but different durations are distinguishable
  dmat <- design_matrix(emodel)
  
  # Events 1 and 3 are both condition A but have different durations (0.5 vs 5.0)
  # Extract response around each event
  resp_event1 <- dmat[5:10, grep("Cond.A", colnames(dmat))]
  resp_event3 <- dmat[25:30, grep("Cond.A", colnames(dmat))]
  
  # The responses should be different due to different durations
  expect_false(all(abs(resp_event1 - resp_event3) < 0.01))
})

test_that("balanced factorial designs remain balanced after convolution", {
  # Create a perfectly balanced 3x3 factorial design
  conditions <- expand.grid(
    Factor1 = c("A", "B", "C"),
    Factor2 = c("X", "Y", "Z")
  )
  
  # Replicate twice per run across 3 runs = 54 events total
  # Create properly ordered events
  events_per_run <- rbind(conditions, conditions)  # 18 events per run
  test_events <- data.frame(
    Onset = rep(seq(2, 36, by = 2), 3),  # 18 onsets repeated for 3 runs
    Run = rep(1:3, each = 18),
    Factor1 = rep(events_per_run$Factor1, 3),
    Factor2 = rep(events_per_run$Factor2, 3),
    stringsAsFactors = FALSE
  )
  
  sframe <- sampling_frame(rep(100, 3), TR = 1.0)
  emodel <- event_model(Onset ~ hrf(Factor1, Factor2, durations = 1.0), 
                        block = ~ Run, 
                        sampling_frame = sframe, 
                        data = test_events)
  
  dmat <- design_matrix(emodel)
  col_sums <- apply(dmat, 2, sum)
  
  # All 9 combinations should be present
  expect_equal(ncol(dmat), 9)
  
  # Identical runs should produce identical convolved block slices
  expect_equal(as.matrix(dmat[1:100, ]), as.matrix(dmat[101:200, ]), tolerance = 1e-10)
  expect_equal(as.matrix(dmat[1:100, ]), as.matrix(dmat[201:300, ]), tolerance = 1e-10)
  
  # No zero columns
  expect_true(all(col_sums > 0))
})

test_that("events outside sampling window are handled correctly", {
  test_events <- data.frame(
    Onset = c(2.0, 10.0, 25.0),  # Last event is outside 20s window
    Run = rep(1, 3),
    Cond = c("A", "B", "C"),
    stringsAsFactors = FALSE
  )
  
  # Create a short sampling frame (10 TRs * 2s = 20s)
  sframe <- sampling_frame(10, TR = 2.0)

  # The out-of-window event (onset 25 s, window [0, 20) s) is flagged by the
  # construction-time bounds check (issue #5) but still handled gracefully.
  expect_warning(
    emodel <- event_model(Onset ~ hrf(Cond),
                          block = ~ Run,
                          sampling_frame = sframe,
                          data = test_events),
    "outside the sampling frame"
  )

  dmat <- design_matrix(emodel)
  col_sums <- apply(dmat, 2, sum)
  
  # Condition C (onset at 25s) should have minimal contribution
  # since it's outside the 20s window
  cond_C_col <- grep("Cond\\.C", colnames(dmat), value = TRUE)
  cond_A_col <- grep("Cond\\.A", colnames(dmat), value = TRUE)
  if (length(cond_C_col) > 0 && length(cond_A_col) > 0) {
    expect_true(col_sums[cond_C_col[1]] < col_sums[cond_A_col[1]])
  }
})

test_that("block-specific sampling preserves global event timing", {
  # Events with same relative timing in different runs
  test_events <- data.frame(
    Onset = rep(c(1.0, 3.0, 5.0), 3),
    Run = rep(1:3, each = 3),
    Stimulus = rep(c("face", "house", "face"), 3),
    stringsAsFactors = FALSE
  )
  
  sframe <- sampling_frame(rep(10, 3), TR = 1.0)
  emodel <- event_model(Onset ~ hrf(Stimulus, durations = 0.5), 
                        block = ~ Run, 
                        sampling_frame = sframe, 
                        data = test_events)
  
  dmat <- design_matrix(emodel)
  
  # Extract face and house regressors
  face_col <- grep("face", colnames(dmat), value = TRUE)
  house_col <- grep("house", colnames(dmat), value = TRUE)
  
  expect_length(face_col, 1)
  expect_length(house_col, 1)
  
  # Face events (2 per run) should have higher sum than house (1 per run)
  expect_true(sum(dmat[[face_col]]) > sum(dmat[[house_col]]))
  
  # Check that responses appear in correct blocks
  block1_rows <- 1:10
  block2_rows <- 11:20
  block3_rows <- 21:30
  
  # Each block should have signal for both conditions
  expect_true(sum(dmat[block1_rows, face_col]) > 0)
  expect_true(sum(dmat[block2_rows, face_col]) > 0)
  expect_true(sum(dmat[block3_rows, face_col]) > 0)
})

test_that("multi-block convolution matches row-bound single-block designs", {
  test_events <- data.frame(
    Onset = c(1.0, 4.0, 7.5,
              0.5, 3.0, 8.0,
              2.0, 6.0, 10.0),
    Run = c(1, 1, 1,
            2, 2, 2,
            3, 3, 3),
    Condition = c("face", "house", "face",
                  "house", "face", "scene",
                  "scene", "face", "house"),
    Duration = c(0.5, 1.0, 1.5,
                 2.0, 0.5, 1.0,
                 1.0, 0.5, 2.5),
    stringsAsFactors = FALSE
  )

  blocklens <- c(12, 9, 15)
  full_sframe <- sampling_frame(blocklens = blocklens, TR = 1.0)

  full_model <- event_model(Onset ~ hrf(Condition, durations = Duration),
                            block = ~ Run,
                            sampling_frame = full_sframe,
                            data = test_events)
  full_dmat <- as.matrix(design_matrix(full_model))

  align_columns <- function(mat, target_cols) {
    aligned <- matrix(0, nrow = nrow(mat), ncol = length(target_cols))
    colnames(aligned) <- target_cols
    aligned[, colnames(mat)] <- mat
    aligned
  }

  by_run <- lapply(seq_along(blocklens), function(run_id) {
    run_events <- subset(test_events, Run == run_id)
    run_sframe <- sampling_frame(blocklens = blocklens[run_id], TR = 1.0)
    run_model <- event_model(Onset ~ hrf(Condition, durations = Duration),
                             block = ~ Run,
                             sampling_frame = run_sframe,
                             data = run_events)
    run_dmat <- as.matrix(design_matrix(run_model))
    align_columns(run_dmat, colnames(full_dmat))
  })

  manual_dmat <- do.call(rbind, by_run)

  expect_identical(colnames(full_dmat), colnames(manual_dmat))
  expect_equal(full_dmat, manual_dmat, tolerance = 1e-10)
})

test_that("block boundary: event at end of run 1 has zero contribution to run 2 columns", {
  # Event near end of run 1; its HRF tail would extend into run 2 time window
  # (e.g., onset at 38s, HRF span ~32s → tail extends to ~70s; run 2 starts at 40s)
  # Block-wise convolution must NOT let this tail appear in run 2's design rows.
  sframe <- fmrihrf::sampling_frame(blocklens = c(40, 40), TR = 1)

  events <- data.frame(
    Onset    = c(38, 5),           # run 1: late event; run 2: early event (different cond)
    Run      = c(1L, 2L),
    Cond     = c("A", "B"),
    stringsAsFactors = FALSE
  )

  emodel <- event_model(
    Onset ~ hrf(Cond),
    block = ~ Run,
    sampling_frame = sframe,
    data = events
  )

  dmat <- design_matrix(emodel)

  # Run 2 rows are rows 41-80; condition A had an event only in run 1
  run2_rows <- 41:80
  cond_A_col <- grep("Cond\\.A", colnames(dmat), value = TRUE)
  expect_length(cond_A_col, 1)

  # All run 2 values for condition A must be exactly zero
  expect_equal(
    as.numeric(dmat[[cond_A_col]][run2_rows]),
    rep(0, 40),
    label = "Run 2 rows for condition A (event only in run 1) must be zero"
  )
})

test_that("block boundary: event at start of run 2 has zero contribution to run 1 columns", {
  # An event in run 2 is causal — HRF(t < onset) = 0 — so it cannot affect run 1.
  # Run 1 global times are all before run 2 begins, so run 1 rows must be zero.
  sframe <- fmrihrf::sampling_frame(blocklens = c(40, 40), TR = 1)

  events <- data.frame(
    Onset    = c(5, 2),            # run 1: early event (diff cond); run 2: early event
    Run      = c(1L, 2L),
    Cond     = c("A", "B"),
    stringsAsFactors = FALSE
  )

  emodel <- event_model(
    Onset ~ hrf(Cond),
    block = ~ Run,
    sampling_frame = sframe,
    data = events
  )

  dmat <- design_matrix(emodel)

  # Run 1 rows are rows 1-40; condition B had an event only in run 2
  run1_rows <- 1:40
  cond_B_col <- grep("Cond\\.B", colnames(dmat), value = TRUE)
  expect_length(cond_B_col, 1)

  # All run 1 values for condition B must be exactly zero (HRF causality + block isolation)
  expect_equal(
    as.numeric(dmat[[cond_B_col]][run1_rows]),
    rep(0, 40),
    label = "Run 1 rows for condition B (event only in run 2) must be zero"
  )
})

test_that("block boundary: design matrix row count equals sum of block lengths", {
  sframe <- fmrihrf::sampling_frame(blocklens = c(30, 45, 25), TR = 2)

  events <- data.frame(
    Onset = c(5, 10, 5, 20, 5),
    Run   = c(1L, 1L, 2L, 2L, 3L),
    Cond  = c("A", "B", "A", "B", "A"),
    stringsAsFactors = FALSE
  )

  emodel <- event_model(
    Onset ~ hrf(Cond),
    block = ~ Run,
    sampling_frame = sframe,
    data = events
  )

  dmat <- design_matrix(emodel)
  expect_equal(nrow(dmat), 30 + 45 + 25)
})

test_that("regression test: original problematic case", {
  skip_if_not(file.exists("events_testdat.txt"),
              message = "Original test data file not found")
  
  # Load the original problematic data
  events <- read.table("events_testdat.txt", header = TRUE, stringsAsFactors = FALSE)
  events$Input <- factor(events$Saliency)
  
  sframe <- sampling_frame(rep(169, 3), TR = 1.77)
  
  # This should now work without zero columns (except for out-of-window events)
  emodel <- event_model(Onset ~ hrf(Repetition, Input, durations = 3.5), 
                        block = ~ Run, 
                        sampling_frame = sframe, 
                        data = events)
  
  dmat <- design_matrix(emodel)
  
  # Check dimensions
  expect_equal(nrow(dmat), 507)
  expect_equal(ncol(dmat), 15)
  
  # Most columns should be non-zero
  col_sums <- apply(dmat, 2, sum)
  zero_cols <- sum(col_sums == 0)
  expect_lt(zero_cols / ncol(dmat), 0.2)
})

test_that("event_model honors sampling_frame(precision) and hrf(precision) (#26)", {
  cdf <- function(t) (pgamma(t, 6) - pgamma(t, 16) / 6) / (5 / 6)
  pdf <- function(t) (dgamma(t, 6) - dgamma(t, 16) / 6) / (5 / 6)
  ev <- data.frame(onset = c(8.8, 55, 101.2), cond = factor("A"), run = 1)
  d <- 15.4
  tt <- (0:79) * 2.2 + 1.1
  exact <- rowSums(outer(tt, ev$onset, function(t, s) cdf(t - s) - cdf(t - s - d)))
  H <- fmrihrf::as_hrf(pdf, name = "area1", span = 60)

  rel_err <- function(sf_p = 0.1, hrf_p = NULL, em_p = NULL) {
    sf <- fmrihrf::sampling_frame(80, TR = 2.2, start_time = 1.1, precision = sf_p)
    f <- if (is.null(hrf_p)) {
      onset ~ hrf(cond, basis = H)
    } else {
      onset ~ hrf(cond, basis = H, precision = hrf_p)
    }
    em <- if (is.null(em_p)) {
      event_model(f, data = ev, block = ~run, sampling_frame = sf, durations = d)
    } else {
      event_model(f, data = ev, block = ~run, sampling_frame = sf, durations = d,
                  precision = em_p)
    }
    list(
      err = max(abs(as.matrix(design_matrix(em))[, 1] - exact)) / max(exact),
      model = em
    )
  }

  res_default <- rel_err()
  expect_equal(res_default$model$model_spec$precision, 0.1)
  expect_lt(res_default$err, 1e-4)

  res_sf <- rel_err(sf_p = 0.001)
  expect_equal(res_sf$model$model_spec$precision, 0.001)
  expect_lt(res_sf$err, 1e-7)

  res_hrf <- rel_err(hrf_p = 0.001)
  expect_equal(res_hrf$model$model_spec$precision, 0.1)
  expect_lt(res_hrf$err, 1e-7)

  res_em <- rel_err(em_p = 0.001)
  expect_equal(res_em$model$model_spec$precision, 0.001)
  expect_lt(res_em$err, 1e-7)
})

test_that("precision precedence: hrf(precision) > event_model(precision) > sampling_frame(precision) (#26)", {
  ev <- data.frame(
    onset = c(8.8, 55, 101.2),
    cond1 = factor("A"),
    cond2 = factor("B"),
    run = 1
  )
  d <- 15.4
  sf_fine <- fmrihrf::sampling_frame(80, TR = 2.2, start_time = 1.1, precision = 0.01)
  sf_coarse <- fmrihrf::sampling_frame(80, TR = 2.2, start_time = 1.1, precision = 0.4)

  # event_model(precision=) overrides sampling_frame(precision=)
  em_override <- event_model(
    onset ~ hrf(cond1),
    data = ev, block = ~run, sampling_frame = sf_fine,
    durations = d, precision = 0.4
  )
  ref_04 <- fmrihrf::evaluate(
    fmrihrf::regressor(ev$onset, fmrihrf::HRF_SPMG1, duration = d),
    fmrihrf::samples(sf_fine, global = TRUE),
    precision = 0.4
  )
  expect_identical(as.numeric(design_matrix(em_override)[[1]]), as.numeric(ref_04))

  # Explicit hrf(precision = 0.3) overrides finer event_model(precision = 0.01)
  # while a sibling term without hrf(precision=) inherits 0.01, and
  # hrf(precision = NULL) also inherits the model precision.
  em_mixed <- event_model(
    onset ~ hrf(cond1, precision = 0.3) + hrf(cond2, precision = NULL),
    data = ev, block = ~run, sampling_frame = sf_coarse,
    durations = d, precision = 0.01
  )
  ref_03 <- fmrihrf::evaluate(
    fmrihrf::regressor(ev$onset, fmrihrf::HRF_SPMG1, duration = d),
    fmrihrf::samples(sf_coarse, global = TRUE),
    precision = 0.3
  )
  ref_001 <- fmrihrf::evaluate(
    fmrihrf::regressor(ev$onset, fmrihrf::HRF_SPMG1, duration = d),
    fmrihrf::samples(sf_coarse, global = TRUE),
    precision = 0.01
  )
  dm_mixed <- design_matrix(em_mixed)
  expect_identical(as.numeric(dm_mixed[[1]]), as.numeric(ref_03))
  expect_identical(as.numeric(dm_mixed[[2]]), as.numeric(ref_001))

  # Legacy hrf_fun path honors hrf(precision=) and sampling_frame(precision=)
  gen <- function(df) rep(list(fmrihrf::HRF_SPMG1), nrow(df))
  em_fun <- event_model(
    onset ~ hrf(cond1, hrf_fun = gen, precision = 0.01),
    data = ev, block = ~run, sampling_frame = sf_coarse,
    durations = d
  )
  expect_equal(as.numeric(design_matrix(em_fun)[[1]]), as.numeric(ref_001), tolerance = 1e-12)

  # Invalid precision values are rejected cleanly
  expect_error(hrf(cond1, precision = 0), "precision")
  expect_error(hrf(cond1, precision = -0.1), "precision")
  expect_error(hrf(cond1, precision = NA_real_), "precision")
  expect_error(
    event_model(onset ~ hrf(cond1), data = ev, block = ~run,
                sampling_frame = sf_coarse, precision = 0),
    "precision"
  )
  expect_error(
    event_model(onset ~ hrf(cond1), data = ev, block = ~run,
                sampling_frame = sf_coarse, precision = c(0.1, 0.2)),
    "precision"
  )
})
