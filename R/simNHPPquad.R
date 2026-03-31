#' Simulate points from a point process with a quadratic log intensity
#'
#' @param coef Simulation coefficients: intereceot, linear and quadratic.
#' Default: c(0, 1, -5)
#' @param N Number of points to simulate
#' @param max Upper limit of points simulated (default 1)
#' @param min Lower limit of points simulated (default 1)
#' @details
#' Code adapted from https://avramaral.github.io/PP_inference/
#'
#' @returns Vector of simulated points
#' @examples
#' simNHPPquad(coef=c(0, 2, -20), N=5, max = 1, min = 0)
#' @export
#'

simNHPPquad <- function (coef, N, max = 1, min = 0) {
  max.x <- -coef[2]/(2*coef[3])
  if(max.x>1 | max.x<0) {
    max.x <- ifelse(coef[2] + coef[3] > 0, 1, 0)
  }
  max.llam <- coef[1] + coef[2]*max.x + coef[3]*max.x^2

  pp <- NULL
  while(length(pp)<N) {
    pts <- runif(2*N, min = min, max = max)
    # Accept or reject
    llam <- coef[1] + coef[2]*pts + coef[3]*pts^2
    p.accept <- exp(llam-max.llam)
    pts.accept <- pts[runif(length(pts)) <= p.accept]
    pp <- c(pp, pts.accept)
  }
  pp[1:N]
}
