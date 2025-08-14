#' DP-SPRT with Subsampling
#'
#' Implementation of DP-SPRT with subsampling mechanism for privacy amplification.
#'
#' @examples
#' # Create a subsampled DP-SPRT test
#' test <- DPSPRTSubsampled$new(mu0 = 0.4, mu1 = 0.6, alpha = 0.05, beta = 0.05,
#'                             epsilon = 2.0, random_seed = 123)
#'
#' @export
DPSPRTSubsampled <- R6::R6Class(
  "DPSPRTSubsampled",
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
    
    #' @field random_seed Random seed
    random_seed = NULL,
    
    #' @description
    #' Initialize the subsampled DP-SPRT
    #' @param mu0 Null hypothesis parameter
    #' @param mu1 Alternative hypothesis parameter
    #' @param alpha Type I error rate
    #' @param beta Type II error rate
    #' @param epsilon Privacy parameter
    #' @param random_seed Random seed for reproducible subsampling and noise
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
      private$t <- 0L  # Total samples seen
      private$t_subsample <- 0L  # Subsampled count
      private$sum_x_subsample <- 0L  # Sum of subsampled observations
      private$decision <- 0L
      private$stopped <- FALSE
      private$subsampling_decisions <- logical(0)  # Track which samples were kept
      private$noisy_means <- numeric(0)
      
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
      
      # Update total sample count
      private$t <- private$t + 1L
      
      # Compute subsampling rate (matching original implementation)
      subsample_prob <- min(1.0, sqrt(self$epsilon / 10))
      
      # Subsample decision
      keep_sample <- runif(1) < subsample_prob
      private$subsampling_decisions <- c(private$subsampling_decisions, keep_sample)
      
      if (keep_sample) {
        private$t_subsample <- private$t_subsample + 1L
        private$sum_x_subsample <- private$sum_x_subsample + as.integer(x)
        
        # Only check stopping condition if we have subsampled data
        if (private$t_subsample >= 2) {  # Need at least 2 samples for meaningful test
          
          # Compute empirical mean of subsampled data
          current_mean <- private$sum_x_subsample / private$t_subsample
          
          # Add Laplace noise adjusted for subsampling (matching paper specification)
          laplace_noise1 <- rlaplace(1, scale = 4 / self$epsilon)  # Y_n ~ Lap(4/ε)
          laplace_noise2 <- rlaplace(1, scale = 2 / self$epsilon)   # Z ~ Lap(2/ε)
          
          noisy_mean <- current_mean + subsample_prob * laplace_noise1 / private$t
          aux_noise <- subsample_prob * laplace_noise2 / private$t
          private$noisy_means <- c(private$noisy_means, noisy_mean)
          
          # Same stopping conditions as standard DP-SPRT but with subsampling adjustment
          theta0 <- theta_bernoulli(self$mu0)
          theta1 <- theta_bernoulli(self$mu1)
          s <- ZETA_S_PARAMETER
          zeta_s <- ZETA_S_VALUE
          n <- private$t
          
          # Stopping conditions with subsampling adjustment (matching paper specification)
          threshold_term_0 <- (kl_divergence(self$mu0, self$mu1) - 
                              log(1 / (max(0.5, (1 - 1/self$epsilon)) * self$beta)) / n) / 
                             (theta1 - theta0)
          privacy_term_0 <- subsample_prob * 6 * log(max(self$epsilon, 2) * (n^s) * zeta_s / self$beta) / 
                            (n * self$epsilon)
          
          threshold_term_1 <- (-kl_divergence(self$mu1, self$mu0) + 
                              log(1 / (max(0.5, (1 - 1/self$epsilon)) * self$alpha)) / n) / 
                             (theta1 - theta0)
          privacy_term_1 <- subsample_prob * 6 * log(max(self$epsilon, 2) * (n^s) * zeta_s / self$alpha) / 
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
          }
        }
      }
      
      return(list(can_stop = FALSE, decision = 0L))  # Continue sampling
    },
    
    #' @description
    #' Get current algorithm state (privacy-restricted)
    #' @return List with limited state information
    get_state = function() {
      list(
        stopped = private$stopped,
        decision = private$decision,
        algorithm_type = "DP-SPRT-Subsampled",
        epsilon = self$epsilon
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
    },
    
    #' @description
    #' Get subsampling information - PRIVACY RESTRICTED
    get_subsampling_info = function() {
      stop("Subsampling details not available for DP algorithms to prevent privacy leakage.")
    }
  ),
  
  private = list(
    t = 0L,  # Total samples seen
    t_subsample = 0L,  # Subsampled count
    sum_x_subsample = 0L,  # Sum of subsampled observations
    decision = 0L,
    stopped = FALSE,
    subsampling_decisions = NULL,  # Track which samples were kept
    noisy_means = NULL,
    kl_h0_h1 = NULL,
    kl_h1_h0 = NULL,
    seed_state = NULL
  )
)