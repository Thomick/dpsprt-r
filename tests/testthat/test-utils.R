test_that("list_algorithms works", {
  # Capture output
  output <- capture.output(algorithms <- list_algorithms())
  
  # Check that it returns a list
  expect_true(is.list(algorithms))
  
  # Check that it has the right algorithm names
  expected_names <- c("ClassicalSPRT", "DPSPRT", "DPSPRTSubsampled", 
                     "DPSPRTTuned", "DPSPRTGaussian")
  expect_equal(names(algorithms), expected_names)
  
  # Check that output was produced
  expect_true(length(output) > 0)
  expect_true(any(grepl("Available DP-SPRT Algorithm Variants", output)))
})

test_that("run_sprt_on_batch works with ClassicalSPRT", {
  # Create algorithm
  test <- ClassicalSPRT$new(mu0 = 0.2, mu1 = 0.8, alpha = 0.05, beta = 0.05)
  
  # Generate data strongly favoring H1
  set.seed(123)
  data <- rbinom(100, 1, 0.9)
  
  # Run on batch
  result <- run_sprt_on_batch(test, data)
  
  # Check result structure
  expect_true(is.list(result))
  expect_true("decision" %in% names(result))
  expect_true("stopping_time" %in% names(result))
  expect_true("info" %in% names(result))
  
  # Should make a decision before processing all data
  expect_true(result$stopping_time < length(data))
  expect_equal(result$decision, 1)  # Should accept H1
})

test_that("run_sprt_on_batch works with DPSPRT", {
  # Create DP algorithm
  test <- DPSPRT$new(mu0 = 0.2, mu1 = 0.8, alpha = 0.05, beta = 0.05, 
                     epsilon = 1.0, random_seed = 123)
  
  # Generate data
  set.seed(456)
  data <- rbinom(50, 1, 0.9)
  
  # Run on batch
  result <- run_sprt_on_batch(test, data)
  
  # Check result structure
  expect_true(is.list(result))
  expect_true("decision" %in% names(result))
  expect_true("stopping_time" %in% names(result))
  expect_true("info" %in% names(result))
  
  # Info should be privacy-restricted for DP algorithms
  expect_false("sample_count" %in% names(result$info))
  expect_true("algorithm_type" %in% names(result$info))
  expect_equal(result$info$algorithm_type, "DP-SPRT-Laplace")
})

test_that("run_sprt_on_batch validates input", {
  test <- ClassicalSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05)
  
  # Invalid data
  expect_error(run_sprt_on_batch(test, c(0, 1, 2)))  # Contains 2
  expect_error(run_sprt_on_batch(test, c(0.5, 1)))   # Contains non-integer
})

test_that("quick_demo runs without error", {
  # Capture output to avoid printing during test
  expect_no_error({
    output <- capture.output(quick_demo())
  })
  
  # Check that some output was generated
  expect_true(length(output) > 0)
  expect_true(any(grepl("DP-SPRT R Package Quick Demo", output)))
})