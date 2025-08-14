#' Simplified DP-SPRT Examples - Run until stopping
#' 
#' Demonstrates each algorithm running until it makes a decision

# Source all package files
if (!exists("ClassicalSPRT")) {
  source("../../R/constants.R")
  source("../../R/parameters.R")
  source("../../R/classical_sprt.R")
  source("../../R/dpsprt_laplace.R")
  source("../../R/dpsprt_gaussian.R")
  source("../../R/dpsprt_tuned.R")
  source("../../R/dpsprt_subsampled.R")
  source("../../R/utils.R")
}

if (!require(R6, quietly = TRUE)) {
  install.packages("R6", repos = "https://cloud.r-project.org")
  library(R6)
}

cat("=== DP-SPRT Simplified Examples ===\n\n")

# Helper function to run algorithm until stopping
run_until_stop <- function(algorithm, data_generator, max_samples = 10000) {
  for (i in 1:max_samples) {
    sample <- data_generator()
    result <- algorithm$add_sample(sample)
    if (result$can_stop) {
      decision_text <- ifelse(result$decision == 1, "Accept H₁", "Accept H₀")
      cat(sprintf("Result: %s after %d samples\n", decision_text, i))
      return(i)
    }
  }
  cat(sprintf("No decision after %d samples\n", max_samples))
  return(max_samples)
}

set.seed(123)

# 1. Classical SPRT
cat("1. Classical SPRT\n")
cat("-----------------\n")
classical <- ClassicalSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05)
run_until_stop(classical, function() rbinom(1, 1, 0.6))
cat("\n")

# 2. DP-SPRT (Laplace)
cat("2. DP-SPRT (Laplace)\n")
cat("--------------------\n")
dp_laplace <- DPSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05, 
                         epsilon = 1.0, random_seed = 456)
run_until_stop(dp_laplace, function() rbinom(1, 1, 0.6))
cat("\n")

# 3. DP-SPRT (Gaussian)
cat("3. DP-SPRT (Gaussian)\n")
cat("---------------------\n")
dp_gaussian <- DPSPRTGaussian$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05,
                                  epsilon = 1.0, delta = 1e-5, random_seed = 321)
run_until_stop(dp_gaussian, function() rbinom(1, 1, 0.6))
cat("\n")

# 4. DP-SPRT (Tuned)
cat("4. DP-SPRT (Tuned)\n")
cat("------------------\n")
dp_tuned <- DPSPRTTuned$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05,
                           epsilon = 1.0, c1 = 0.5, c2 = 0.5, random_seed = 789)
run_until_stop(dp_tuned, function() rbinom(1, 1, 0.6))
cat("\n")

# 5. DP-SPRT (Subsampled)
cat("5. DP-SPRT (Subsampled)\n")
cat("-----------------------\n")
dp_subsampled <- DPSPRTSubsampled$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05,
                                     epsilon = 1.0, random_seed = 654)
run_until_stop(dp_subsampled, function() rbinom(1, 1, 0.6))

cat("\n=== All algorithms completed ===\n")