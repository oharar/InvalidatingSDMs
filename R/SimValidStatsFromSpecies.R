#' Estimate coefficients from simulate PO and PA data based on a species
#'
#' @param species Name of species (e.g. "swi32")
#' @param sigma Overdispersion. Either NULL (default), or positive number of
#' length 1 or 2
#' @param which which stats to retuen: "reg" and/or "cor". Default: both
#' @param modelfn Function (FitGLM, FitMaxEnt, FitRF, FitGAM). Default FitGLM
#' @param nsim Number of simulations
#' @details
#' The coefs will be one or both of beta and the correlation.
#'
#' @returns matrix of Coefs, from GetRegCoef()
#' @examples
#' \dontrun{GetPOdata("can02")}
#' @export
#'

SimValidStatsFromSpecies <- function(species, sigma=NULL, which=c("reg", "cor"),
                                     modelfn = FitGLM, nsim) {

  dat <- GetData(species, scale = TRUE)
  dat$PO <- dat$PO[,!names(dat$PO)%in%dat$EnvNames[2:length(dat$EnvNames)]]
  dat$PA <- dat$PA[,!names(dat$PA)%in%dat$EnvNames[2:length(dat$EnvNames)]]
  dat$EnvNames <- dat$EnvNames[1]
  coef <- c(log(sum(dat$PA$PresAbsNum)/sum(1-dat$PA$PresAbsNum)),1 , -5)
  etaPA <- cbind(1, dat$PA[,dat$EnvNames[1]], dat$PA[,dat$EnvNames[1]]^2)%*%coef
  probPA <- exp(etaPA)/(1+exp(etaPA))

  SimPO <- replicate(nsim, rnorm(sum(dat$PO$occ), coef[2]/2, sd=sqrt(-coef[3]/2)))
  dat$PO[,dat$EnvNames] <- runif(nrow(dat$PO), min(dat$PO[dat$EnvNames]), max(dat$PO[dat$EnvNames]))


  dat$SimPO <- data.frame(occ = rep(1:ncol(SimPO), each=nrow(SimPO)), tmp = c(SimPO))
  names(dat$SimPO)[names(dat$SimPO)=="tmp"] <- dat$EnvNames
  dat$SimPO$x <- dat$SimPO$y <- 0
  dat$SimPA <- replicate(nsim, rbinom(nrow(dat$PA), 1, probPA))

    Coefs <-  sapply(1:nsim, GetValidCoefs, dat=dat, which=which, modelfn = modelfn)
    if(!is.vector(Coefs)) Coefs <- t(Coefs)
    Coefs
}
