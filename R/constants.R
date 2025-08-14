#' Mathematical Constants for DP-SPRT Algorithms
#'
#' This file contains mathematical constants used across all DP-SPRT algorithms.
#' These values match the Python implementation for consistency.

# Numerical stability constant
NUMERICAL_EPSILON <- 1e-10

# Riemann zeta function parameters
ZETA_S_PARAMETER <- 1.1340
ZETA_S_VALUE <- 1.2021  # ζ(s) where s = ZETA_S_PARAMETER

#' Compute KL divergence between two Bernoulli distributions
#'
#' @param p First Bernoulli parameter
#' @param q Second Bernoulli parameter
#' @return KL divergence D_KL(p||q)
#' @keywords internal
kl_divergence <- function(p, q) {
  p <- pmax(pmin(p, 1 - NUMERICAL_EPSILON), NUMERICAL_EPSILON)
  q <- pmax(pmin(q, 1 - NUMERICAL_EPSILON), NUMERICAL_EPSILON)
  
  p * log(p / q) + (1 - p) * log((1 - p) / (1 - q))
}

#' Compute exponential family parameter theta for Bernoulli distribution
#'
#' @param mu Bernoulli parameter
#' @return Natural parameter theta = log(mu/(1-mu))
#' @keywords internal
theta_bernoulli <- function(mu) {
  p <- pmax(pmin(mu, 1 - NUMERICAL_EPSILON), NUMERICAL_EPSILON)
  log(p / (1 - p))
}

#' Generate Laplace random variables
#'
#' @param n Number of samples
#' @param location Location parameter (default 0)
#' @param scale Scale parameter
#' @return Vector of Laplace random variables
#' @keywords internal
rlaplace <- function(n, location = 0, scale = 1) {
  u <- runif(n, -0.5, 0.5)
  location - scale * sign(u) * log(1 - 2 * abs(u))
}