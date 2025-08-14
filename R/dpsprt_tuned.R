#' DP-SPRT with Tunable Parameters
#'
#' Implementation of DP-SPRT with tunable parameters c₁ and c₂ for optimization.
#'
#' @examples
#' # Create a tuned DP-SPRT test
#' test <- DPSPRTTuned$new(mu0 = 0.4, mu1 = 0.6, alpha = 0.05, beta = 0.05,
#'                        epsilon = 1.0, c1 = 1.2, c2 = 0.8, random_seed = 123)
#'
#' @export
DPSPRTTuned <- R6::R6Class(
  "DPSPRTTuned",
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
    
    #' @field c1 Threshold tuning parameter
    c1 = NULL,
    
    #' @field c2 Privacy term tuning parameter
    c2 = NULL,
    
    #' @field random_seed Random seed
    random_seed = NULL,
    
    #' @description
    #' Initialize the tuned DP-SPRT
    #' @param mu0 Null hypothesis parameter
    #' @param mu1 Alternative hypothesis parameter
    #' @param alpha Type I error rate
    #' @param beta Type II error rate
    #' @param epsilon Privacy parameter
    #' @param c1 Threshold tuning parameter (default 1.0)
    #' @param c2 Privacy term tuning parameter (default 1.0)
    #' @param random_seed Random seed for reproducible noise generation
    initialize = function(mu0, mu1, alpha, beta, epsilon, c1 = 1.0, c2 = 1.0, random_seed = NULL) {
      validate_tuned_dpsprt_parameters(mu0, mu1, alpha, beta, epsilon, c1, c2)
      
      self$mu0 <- mu0
      self$mu1 <- mu1
      self$alpha <- alpha
      self$beta <- beta
      self$epsilon <- epsilon
      self$c1 <- c1
      self$c2 <- c2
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
      
      # Add Laplace noise
      noise_scale <- 4.0 / (private$t * self$epsilon)
      mean_noise <- rlaplace(1, scale = noise_scale)
      noisy_mean <- current_mean + mean_noise
      private$noisy_means <- c(private$noisy_means, noisy_mean)
      
      # Generate auxiliary noise
      aux_noise_scale <- 2.0 / (private$t * self$epsilon)
      aux_noise <- rlaplace(1, scale = aux_noise_scale)
      private$auxiliary_noise <- c(private$auxiliary_noise, aux_noise)
      
      # Exponential family parameters
      theta0 <- theta_bernoulli(self$mu0)
      theta1 <- theta_bernoulli(self$mu1)
      s <- ZETA_S_PARAMETER
      zeta_s <- ZETA_S_VALUE
      n <- private$t
      
      # Tuned stopping conditions
      threshold_term_0 <- (kl_divergence(self$mu0, self$mu1) - 
                          self$c1 * log(1 / (max(0.5, (1 - 1/self$epsilon)) * self$beta)) / n) / 
                         (theta1 - theta0)
      privacy_term_0 <- self$c2 * 6 * log(max(self$epsilon, 2) * (n^s) * zeta_s / self$beta) / 
                        (n * self$epsilon)
      
      threshold_term_1 <- (-kl_divergence(self$mu1, self$mu0) + 
                          self$c1 * log(1 / (max(0.5, (1 - 1/self$epsilon)) * self$alpha)) / n) / 
                         (theta1 - theta0)
      privacy_term_1 <- self$c2 * 6 * log(max(self$epsilon, 2) * (n^s) * zeta_s / self$alpha) / 
                        (n * self$epsilon)
      
      # Stopping conditions
      condition_0 <- (noisy_mean - self$mu0) <= (threshold_term_0 - aux_noise - privacy_term_0)
      condition_1 <- (noisy_mean - self$mu1) >= (threshold_term_1 + aux_noise + privacy_term_1)
      
      if (condition_1) {
        private$decision <- 1L
        private$stopped <- TRUE
        return(list(can_stop = TRUE, decision = private$decision))
      } else if (condition_0) {
        private$decision <- -1L
        private$stopped <- TRUE
        return(list(can_stop = TRUE, decision = private$decision))
      } else {
        return(list(can_stop = FALSE, decision = 0L))
      }
    },
    
    #' @description
    #' Get current algorithm state (privacy-restricted)
    #' @return List with limited state information
    get_state = function() {
      list(
        stopped = private$stopped,
        decision = private$decision,
        algorithm_type = "DP-SPRT-Tuned",
        epsilon = self$epsilon,
        c1 = self$c1,
        c2 = self$c2
      )
    },
    
    #' @description
    #' Check if algorithm has stopped
    has_stopped = function() {
      private$stopped
    },
    
    #' @description
    #' Get current decision
    get_decision = function() {
      private$decision
    },
    
    #' @description
    #' Get sample count - PRIVACY WARNING: Not available for DP algorithms
    get_sample_count = function() {
      stop("Sample count not available for DP algorithms to prevent privacy leakage.")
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