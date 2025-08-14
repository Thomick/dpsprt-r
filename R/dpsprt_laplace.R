#' DP-SPRT with Laplace Noise
#'
#' Implementation of DP-SPRT with Laplace noise mechanism providing pure ε-differential privacy.
#'
#' @examples
#' # Create a DP-SPRT test with Laplace noise
#' test <- DPSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05, 
#'                    epsilon = 1.0, random_seed = 123)
#'
#' # Process data points one by one
#' set.seed(456)  # Different seed for data generation
#' for (i in 1:100) {
#'   x <- rbinom(1, 1, 0.6)  # Generate sample with true rate 0.6
#'   result <- test$add_sample(x)
#'   if (result$can_stop) {
#'     cat("Decision reached after", i, "samples:", result$decision, "\n")
#'     break
#'   }
#' }
#'
#' @export
DPSPRT <- R6::R6Class(
  "DPSPRT",
  public = list(
    #' @field mu0 Null hypothesis parameter
    mu0 = NULL,
    
    #' @field mu1 Alternative hypothesis parameter
    mu1 = NULL,
    
    #' @field alpha Type I error rate
    alpha = NULL,
    
    #' @field beta Type II error rate
    beta = NULL,
    
    #' @field epsilon Privacy parameter
    epsilon = NULL,
    
    #' @field random_seed Random seed for reproducible results
    random_seed = NULL,
    
    #' @description
    #' Initialize the DP-SPRT with Laplace noise
    #' @param mu0 Null hypothesis parameter
    #' @param mu1 Alternative hypothesis parameter
    #' @param alpha Type I error rate
    #' @param beta Type II error rate
    #' @param epsilon Privacy parameter (ε > 0)
    #' @param random_seed Random seed for reproducible noise generation
    initialize = function(mu0, mu1, alpha, beta, epsilon, random_seed = NULL) {
      validate_dpsprt_parameters(mu0, mu1, alpha, beta, epsilon)
      
      self$mu0 <- mu0
      self$mu1 <- mu1
      self$alpha <- alpha
      self$beta <- beta
      self$epsilon <- epsilon
      self$random_seed <- random_seed
      
      if (!is.null(random_seed)) {
        set.seed(random_seed)
        private$seed_state <- .Random.seed
      } else {
        warning("No random seed provided for DP algorithm. Results will not be reproducible.")
      }
      
      # Pre-compute KL divergences
      private$kl_h0_h1 <- kl_divergence(mu0, mu1)
      private$kl_h1_h0 <- kl_divergence(mu1, mu0)
      
      self$reset()
    },
    
    #' @description
    #' Reset the algorithm to initial state
    reset = function() {
      private$t <- 0L
      private$sum_x <- 0L
      private$decision <- 0L
      private$stopped <- FALSE
      private$noisy_means <- numeric(0)
      private$auxiliary_noise <- numeric(0)
      
      # Reset random seed if provided
      if (!is.null(self$random_seed)) {
        set.seed(self$random_seed)
        private$seed_state <- .Random.seed
      }
    },
    
    #' @description
    #' Add a new sample and return stopping decision
    #' @param x New Bernoulli observation (0 or 1)
    #' @return List with can_stop (logical) and decision (integer: -1, 0, 1)
    add_sample = function(x) {
      if (!is.numeric(x) || length(x) != 1 || !(x %in% c(0, 1))) {
        stop("Sample must be 0 or 1")
      }
      
      if (private$stopped) {
        return(list(can_stop = TRUE, decision = private$decision))
      }
      
      # Update state
      private$t <- private$t + 1L
      private$sum_x <- private$sum_x + as.integer(x)
      
      # Compute current empirical mean
      current_mean <- private$sum_x / private$t
      
      # Add Laplace noise for privacy (matching Python implementation)
      lap1_scale <- 4.0 / (private$t * self$epsilon)
      lap1 <- rlaplace(1, scale = lap1_scale)
      noisy_mean <- current_mean + lap1
      private$noisy_means <- c(private$noisy_means, noisy_mean)
      
      # Auxiliary noise
      lap2_scale <- 2.0 / (private$t * self$epsilon)
      lap2 <- rlaplace(1, scale = lap2_scale)
      private$auxiliary_noise <- c(private$auxiliary_noise, lap2)
      
      # Exponential family parameters
      theta0 <- theta_bernoulli(self$mu0)
      theta1 <- theta_bernoulli(self$mu1)
      
      # Parameters from original implementation
      s <- ZETA_S_PARAMETER
      zeta_s <- ZETA_S_VALUE
      n <- private$t
      
      # Compute KL divergences
      kl_mu0_mu1 <- kl_divergence(self$mu0, self$mu1)
      kl_mu1_mu0 <- kl_divergence(self$mu1, self$mu0)
      
      # Stopping conditions (matching Python implementation)
      tau0_rhs <- (kl_mu0_mu1 - log(1 / (max(0.5, (1 - 1/self$epsilon)) * self$beta)) / n) /
                  (theta1 - theta0) - lap2 - 6 * log(max(self$epsilon, 2) * (n^s) * zeta_s / self$beta) /
                  (n * self$epsilon)
      
      tau1_rhs <- (-kl_mu1_mu0 + log(1 / (max(0.5, (1 - 1/self$epsilon)) * self$alpha)) / n) /
                  (theta1 - theta0) + lap2 + 6 * log(max(self$epsilon, 2) * (n^s) * zeta_s / self$alpha) /
                  (n * self$epsilon)
      
      # Stopping conditions
      condition_0 <- (current_mean - self$mu0 + lap1) <= tau0_rhs
      condition_1 <- (current_mean - self$mu1 + lap1) >= tau1_rhs
      
      if (condition_1) {
        private$decision <- 1L  # Accept H₁
        private$stopped <- TRUE
        return(list(can_stop = TRUE, decision = private$decision))
      } else if (condition_0) {
        private$decision <- -1L  # Accept H₀
        private$stopped <- TRUE
        return(list(can_stop = TRUE, decision = private$decision))
      } else {
        return(list(can_stop = FALSE, decision = 0L))  # Continue sampling
      }
    },
    
    #' @description
    #' Get current algorithm state (privacy-restricted for DP algorithms)
    #' @return List with limited state information to prevent privacy leakage
    get_state = function() {
      list(
        stopped = private$stopped,
        decision = private$decision,
        algorithm_type = "DP-SPRT-Laplace",
        epsilon = self$epsilon
      )
    },
    
    #' @description
    #' Check if algorithm has stopped
    #' @return Logical indicating if algorithm has reached a decision
    has_stopped = function() {
      private$stopped
    },
    
    #' @description
    #' Get current decision
    #' @return Integer decision (-1, 0, 1)
    get_decision = function() {
      private$decision
    },
    
    #' @description
    #' Get sample count - PRIVACY WARNING: Not available for DP algorithms
    #' @return Error message to prevent privacy leakage
    get_sample_count = function() {
      stop("Sample count not available for DP algorithms to prevent privacy leakage. Only stopping status and decision are available.")
    }
  ),
  
  private = list(
    t = 0L,
    sum_x = 0L,
    decision = 0L,
    stopped = FALSE,
    noisy_means = NULL,
    auxiliary_noise = NULL,
    kl_h0_h1 = NULL,
    kl_h1_h0 = NULL,
    seed_state = NULL
  )
)