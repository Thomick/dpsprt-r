#' Classical Sequential Probability Ratio Test
#'
#' Implementation of the Classical Sequential Probability Ratio Test (Wald's SPRT).
#' This provides the non-private baseline algorithm with incremental interface.
#'
#' @examples
#' # Create a Classical SPRT test
#' test <- ClassicalSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05)
#'
#' # Process data points one by one
#' set.seed(123)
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
ClassicalSPRT <- R6::R6Class(
  "ClassicalSPRT",
  public = list(
    #' @field mu0 Null hypothesis parameter
    mu0 = NULL,
    
    #' @field mu1 Alternative hypothesis parameter
    mu1 = NULL,
    
    #' @field alpha Type I error rate
    alpha = NULL,
    
    #' @field beta Type II error rate
    beta = NULL,
    
    #' @description
    #' Initialize the Classical SPRT
    #' @param mu0 Probability of success under null hypothesis H₀
    #' @param mu1 Probability of success under alternative hypothesis H₁
    #' @param alpha Type I error rate (P(reject H₀ | H₀ true))
    #' @param beta Type II error rate (P(accept H₀ | H₁ true))
    initialize = function(mu0, mu1, alpha, beta) {
      validate_sprt_parameters(mu0, mu1, alpha, beta)
      
      self$mu0 <- mu0
      self$mu1 <- mu1
      self$alpha <- alpha
      self$beta <- beta
      
      # Clip probabilities for numerical stability
      private$p0 <- pmax(pmin(mu0, 1 - NUMERICAL_EPSILON), NUMERICAL_EPSILON)
      private$p1 <- pmax(pmin(mu1, 1 - NUMERICAL_EPSILON), NUMERICAL_EPSILON)
      
      # Pre-compute decision boundaries
      private$upper_threshold <- log(1 / alpha)
      private$lower_threshold <- log(beta)
      
      # Pre-compute log ratios for efficiency
      private$log_ratio_success <- log(private$p1 / private$p0)
      private$log_ratio_failure <- log((1 - private$p1) / (1 - private$p0))
      
      self$reset()
    },
    
    #' @description
    #' Reset the algorithm to initial state
    reset = function() {
      private$t <- 0L
      private$sum_x <- 0L
      private$llr <- 0.0
      private$decision <- 0L
      private$stopped <- FALSE
      private$llr_trajectory <- numeric(0)
      private$sample_history <- integer(0)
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
      private$sample_history <- c(private$sample_history, as.integer(x))
      
      # Update log-likelihood ratio
      if (x == 1) {
        private$llr <- private$llr + private$log_ratio_success
      } else {
        private$llr <- private$llr + private$log_ratio_failure
      }
      
      private$llr_trajectory <- c(private$llr_trajectory, private$llr)
      
      # Check stopping conditions
      if (private$llr >= private$upper_threshold) {
        private$decision <- 1L  # Accept H₁
        private$stopped <- TRUE
        return(list(can_stop = TRUE, decision = private$decision))
      } else if (private$llr <= private$lower_threshold) {
        private$decision <- -1L  # Accept H₀
        private$stopped <- TRUE
        return(list(can_stop = TRUE, decision = private$decision))
      } else {
        return(list(can_stop = FALSE, decision = 0L))  # Continue sampling
      }
    },
    
    #' @description
    #' Get current algorithm state
    #' @return List with algorithm state information
    get_state = function() {
      list(
        sample_count = private$t,
        cumulative_sum = private$sum_x,
        current_llr = private$llr,
        decision = private$decision,
        stopped = private$stopped,
        llr_trajectory = private$llr_trajectory,
        sample_history = private$sample_history,
        upper_threshold = private$upper_threshold,
        lower_threshold = private$lower_threshold,
        algorithm_type = "Classical-SPRT"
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
    #' Get current sample count
    #' @return Integer sample count
    get_sample_count = function() {
      private$t
    }
  ),
  
  private = list(
    t = 0L,
    sum_x = 0L,
    llr = 0.0,
    decision = 0L,
    stopped = FALSE,
    llr_trajectory = NULL,
    sample_history = NULL,
    
    p0 = NULL,
    p1 = NULL,
    upper_threshold = NULL,
    lower_threshold = NULL,
    log_ratio_success = NULL,
    log_ratio_failure = NULL
  )
)