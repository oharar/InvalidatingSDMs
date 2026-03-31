#' Estimate coefficients from simulate PO and PA data
#'
#' @param sigma Overdispersion. Either NULL (default), or positive number of
#' length 1 or 2
#' @param coefs Simulation coefficients: intereceot, linear and quadratic.
#' Default: c(0, 1, -5)
#' @param which which stats to retuen: "reg" and/or "cor". Default: both
#' @param nData Number of data points to simulate. Default c(Background = 1e4, PO = 5e2, PA = 1e3)
#' @param modelfn Function (FitGLM, FitMaxEnt, FitRF, FitGAM). Default FitGLM
#' @param nsim Number of simulations
#' @details
#' The coefs will be one or both of beta and the correlation.
#'
#' @returns matrix of Coefs, from GetRegCoef()
#' @examples
#' \dontrun{GetPOdata(sigma=1)}
#' @export
#'

SimValidationStats <- function(sigma=NULL, coefs = c(0, 1, -5), which=c("reg", "cor"),
                               nData=c(Background = 1e4, PO = 5e2, PA = 1e3),
                                     modelfn = FitGLM, nsim=2) {
  simdat <- SimNewData(species=NULL, sigma=sigma, nsim=nsim, coefs=coefs,
                         nData=c(Background = 1e4, PO = 5e3, PA = 1e5))
  if(nsim==1) {
    Coefs <- GetValidCoefs(1, data=simdat, which="reg", modelfn = modelfn)
  } else {
    Coefs <-  sapply(1:nsim, GetValidCoefs, data=simdat, which="reg", modelfn = modelfn)
  }
  Coefs <-  sapply(1:nsim, GetValidCoefs, data=simdat, which="reg", modelfn = modelfn)
  if(!is.vector(Coefs)) Coefs <- t(Coefs)
  Coefs
}
