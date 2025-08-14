#' Parameter Validation Functions
#'
#' This file contains functions for validating parameters across all SPRT algorithms.

#' Validate basic SPRT parameters
#'
#' @param mu0 Null hypothesis parameter
#' @param mu1 Alternative hypothesis parameter
#' @param alpha Type I error rate
#' @param beta Type II error rate
#' @return TRUE if parameters are valid, otherwise throws error
#' @keywords internal
validate_sprt_parameters <- function(mu0, mu1, alpha, beta) {
  if (!is.numeric(mu0) || length(mu0) != 1 || mu0 <= 0 || mu0 >= 1) {
    stop("mu0 must be a single numeric value in (0, 1)")
  }
  
  if (!is.numeric(mu1) || length(mu1) != 1 || mu1 <= 0 || mu1 >= 1) {
    stop("mu1 must be a single numeric value in (0, 1)")
  }
  
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a single numeric value in (0, 1)")
  }
  
  if (!is.numeric(beta) || length(beta) != 1 || beta <= 0 || beta >= 1) {
    stop("beta must be a single numeric value in (0, 1)")
  }
  
  if (abs(mu0 - mu1) < NUMERICAL_EPSILON) {
    stop("mu0 and mu1 must be sufficiently different")
  }
  
  if (alpha + beta >= 1) {
    warning("alpha + beta >= 1 may lead to poor performance")
  }
  
  TRUE
}

#' Validate DP-SPRT parameters
#'
#' @param mu0 Null hypothesis parameter
#' @param mu1 Alternative hypothesis parameter
#' @param alpha Type I error rate
#' @param beta Type II error rate
#' @param epsilon Privacy parameter
#' @return TRUE if parameters are valid, otherwise throws error
#' @keywords internal
validate_dpsprt_parameters <- function(mu0, mu1, alpha, beta, epsilon) {
  validate_sprt_parameters(mu0, mu1, alpha, beta)
  
  if (!is.numeric(epsilon) || length(epsilon) != 1 || epsilon <= 0) {
    stop("epsilon must be a positive numeric value")
  }
  
  if (epsilon > 10) {
    warning("Large epsilon values (> 10) provide weak privacy protection")
  }
  
  if (epsilon < 0.1) {
    warning("Very small epsilon values (< 0.1) may require many samples")
  }
  
  TRUE
}

#' Validate Gaussian DP-SPRT parameters
#'
#' @param mu0 Null hypothesis parameter
#' @param mu1 Alternative hypothesis parameter
#' @param alpha Type I error rate
#' @param beta Type II error rate
#' @param epsilon Privacy parameter
#' @param delta Privacy parameter
#' @return TRUE if parameters are valid, otherwise throws error
#' @keywords internal
validate_gaussian_dpsprt_parameters <- function(mu0, mu1, alpha, beta, epsilon, delta) {
  validate_dpsprt_parameters(mu0, mu1, alpha, beta, epsilon)
  
  if (!is.numeric(delta) || length(delta) != 1 || delta <= 0 || delta >= 1) {
    stop("delta must be a numeric value in (0, 1)")
  }
  
  if (delta > 1e-3) {
    warning("Large delta values (> 1e-3) provide weaker privacy guarantees")
  }
  
  TRUE
}

#' Validate tuned DP-SPRT parameters
#'
#' @param mu0 Null hypothesis parameter
#' @param mu1 Alternative hypothesis parameter
#' @param alpha Type I error rate
#' @param beta Type II error rate
#' @param epsilon Privacy parameter
#' @param c1 Threshold tuning parameter
#' @param c2 Privacy term tuning parameter
#' @return TRUE if parameters are valid, otherwise throws error
#' @keywords internal
validate_tuned_dpsprt_parameters <- function(mu0, mu1, alpha, beta, epsilon, c1, c2) {
  validate_dpsprt_parameters(mu0, mu1, alpha, beta, epsilon)
  
  if (!is.numeric(c1) || length(c1) != 1 || c1 <= 0) {
    stop("c1 must be a positive numeric value")
  }
  
  if (!is.numeric(c2) || length(c2) != 1 || c2 <= 0) {
    stop("c2 must be a positive numeric value")
  }
  
  if (c1 > 2 || c2 > 2) {
    warning("Large tuning parameters (c1, c2 > 2) may affect privacy guarantees")
  }
  
  TRUE
}