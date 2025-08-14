#' Utility Functions for DP-SPRT Package
#'
#' This file contains utility functions and package-level functions.

#' List all available algorithm variants
#'
#' @return A named list of algorithm descriptions
#' @export
#' @examples
#' list_algorithms()
list_algorithms <- function() {
  algorithms <- list(
    "ClassicalSPRT" = "Non-private Wald SPRT (baseline)",
    "DPSPRT" = "DP-SPRT with Laplace noise (pure \u03b5-DP)",
    "DPSPRTSubsampled" = "DP-SPRT with subsampling amplification",
    "DPSPRTTuned" = "DP-SPRT with tunable parameters c\u2081, c\u2082",
    "DPSPRTGaussian" = "DP-SPRT with Gaussian noise ((\u03b5,\u03b4)-DP)"
  )
  
  cat("Available DP-SPRT Algorithm Variants:\n")
  cat("=====================================\n")
  for (name in names(algorithms)) {
    cat(sprintf("%-20s: %s\n", name, algorithms[[name]]))
  }
  
  return(invisible(algorithms))
}

#' Run a quick demonstration of the library
#'
#' @return NULL (prints demonstration results)
#' @export
#' @examples
#' quick_demo()
quick_demo <- function() {
  cat("DP-SPRT R Package Quick Demo\n")
  cat("============================\n")
  
  # Create test instance
  test <- DPSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05, 
                     epsilon = 1.0, random_seed = 123)
  cat("Created DP-SPRT test: H\u2080(\u03bc=0.3) vs H\u2081(\u03bc=0.7), \u03b5=1.0\n")
  
  # Generate test data and process one sample at a time
  set.seed(42)
  cat("Processing data samples one at a time...\n")
  
  # Process samples until decision or max samples reached
  decision <- 0
  samples_processed <- 0
  max_samples <- 100
  
  for (i in 1:max_samples) {
    x <- rbinom(1, 1, 0.6)
    result <- test$add_sample(x)
    samples_processed <- i
    
    if (result$can_stop) {
      decision <- result$decision
      break
    }
  }
  
  if (decision == 1) {
    result_text <- "Accept H\u2081 (\u03bc=0.7)"
  } else if (decision == -1) {
    result_text <- "Accept H\u2080 (\u03bc=0.3)"
  } else {
    result_text <- "No decision"
  }
  
  cat(sprintf("Result: %s after %d samples\n", result_text, samples_processed))
  cat(sprintf("Privacy guarantee: \u03b5 = %.1f\n", test$epsilon))
  cat("\nFor more examples, see the package vignettes and documentation.\n")
}

#' Run SPRT algorithm on a batch of data for backward compatibility
#'
#' This function processes all data points in sequence and returns the result
#' in the same format as batch processing would.
#'
#' @param algorithm An initialized SPRT algorithm object
#' @param data Vector of Bernoulli observations (0s and 1s)
#' @return List with decision, stopping_time, and info
#' @export
#' @examples
#' # Create algorithm
#' test <- ClassicalSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05)
#' 
#' # Generate data
#' data <- rbinom(100, 1, 0.6)
#' 
#' # Run on batch
#' result <- run_sprt_on_batch(test, data)
#' cat("Decision:", result$decision, "after", result$stopping_time, "samples\n")
run_sprt_on_batch <- function(algorithm, data) {
  if (!is.numeric(data) || !all(data %in% c(0, 1))) {
    stop("Data must be a vector of 0s and 1s")
  }
  
  # Reset algorithm
  algorithm$reset()
  
  for (i in seq_along(data)) {
    result <- algorithm$add_sample(data[i])
    if (result$can_stop) {
      final_state <- algorithm$get_state()
      return(list(
        decision = result$decision,
        stopping_time = i,
        info = final_state
      ))
    }
  }
  
  # No decision reached
  final_state <- algorithm$get_state()
  return(list(
    decision = 0L,
    stopping_time = length(data),
    info = final_state
  ))
}