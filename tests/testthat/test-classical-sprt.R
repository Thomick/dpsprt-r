test_that("ClassicalSPRT basic functionality", {
  # Create algorithm with test parameters
  test <- ClassicalSPRT$new(mu0 = 0.2, mu1 = 0.8, alpha = 0.05, beta = 0.05)
  
  # Test initial state
  expect_equal(test$get_sample_count(), 0)
  expect_false(test$has_stopped())
  expect_equal(test$get_decision(), 0)
  
  # Add test samples (biased towards H1)
  samples <- rep(1, 10)
  
  decision <- NULL
  for (i in seq_along(samples)) {
    result <- test$add_sample(samples[i])
    expect_equal(test$get_sample_count(), i)
    
    if (result$can_stop) {
      expect_true(result$decision %in% c(-1, 1))
      expect_true(test$has_stopped())
      decision <- result$decision
      break
    }
  }
  
  # Should accept H1 with high probability of success
  expect_equal(decision, 1)
})

test_that("ClassicalSPRT parameter validation", {
  # Invalid mu0
  expect_error(ClassicalSPRT$new(mu0 = -0.1, mu1 = 0.8, alpha = 0.05, beta = 0.05))
  expect_error(ClassicalSPRT$new(mu0 = 1.1, mu1 = 0.8, alpha = 0.05, beta = 0.05))
  
  # Invalid alpha
  expect_error(ClassicalSPRT$new(mu0 = 0.2, mu1 = 0.8, alpha = 0, beta = 0.05))
  expect_error(ClassicalSPRT$new(mu0 = 0.2, mu1 = 0.8, alpha = 1.1, beta = 0.05))
  
  # mu0 == mu1
  expect_error(ClassicalSPRT$new(mu0 = 0.5, mu1 = 0.5, alpha = 0.05, beta = 0.05))
})

test_that("ClassicalSPRT reset functionality", {
  test <- ClassicalSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05)
  
  # Add some samples
  test$add_sample(1)
  test$add_sample(0)
  
  expect_equal(test$get_sample_count(), 2)
  
  # Reset
  test$reset()
  
  expect_equal(test$get_sample_count(), 0)
  expect_false(test$has_stopped())
  expect_equal(test$get_decision(), 0)
})

test_that("ClassicalSPRT state tracking", {
  test <- ClassicalSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05)
  
  # Add a sample
  result <- test$add_sample(1)
  
  # Get state
  state <- test$get_state()
  
  expect_equal(state$sample_count, 1)
  expect_equal(state$cumulative_sum, 1)
  expect_equal(length(state$sample_history), 1)
  expect_equal(state$sample_history[1], 1)
  expect_equal(state$algorithm_type, "Classical-SPRT")
})