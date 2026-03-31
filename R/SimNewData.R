#' Simulate both PO and PA data
#'
#' @param species Name of species, to use for data. Default NULL.
#' Probably best not to use at the moment.
#' @param sigma Overdispersion. Either NULL (default), or positive number of length 1 or 2.
#' If length 2, PO is first, then PA
#' @param nsim Number of simulations. Default: 1
#' @param coefs vector of coefficients, for intercept, linear and quadratic terms.
#' @param nData nymber of backgroundm PO and PA points to simulate. Default:
#' c(Background = 1e4, PO = 5e2, PA = 1e3))
#' @returns   A PA/PO data object
#' @details
#'    This currently only really works with species = NULL, where one covariate is used,
#'    and the quadratic term has to be negative.
#'
#'
#' @examples
#' \dontrun{SimNewData(species=NULL, sigma=NULL, nsim=3, coefs=c(0,0,1,-0.1))}
#' @export
#' @importFrom stats formula update glm runif
#'

SimNewData <- function(sigma=NULL, species=NULL, nsim=1, coefs=c(0,5,-10),
                       nData=c(Background = 1e4, PO = 5e2, PA = 1e3)) {
  if(is.null(nData) & is.null(species)) stop("One of nData or species must be specified")
  if(is.null(species) & length(coefs)!=3) stop("as species is NULL, coefs should be of length 3")
  if(!is.null(species)) warning("The code will do something, but it will probably be wrong.")
  if(!is.null(sigma)) {
    if(any(sigma<0)) stop("Sigma must be NULL or non-negative")
    if(length(sigma)==1) sigma <- rep(sigma,2)
  }


  if(is.null(species)) {
    dat <- list(PO = data.frame(
      occ = rep(0, nData["Background"]),
      x = runif(nData["Background"]),
      y = runif(nData["Background"]),
      Dummy = runif(nData["Background"])
    ),
    PA = data.frame(
      PresAbs = factor(rep(0, nData["PA"]), levels=c("0", "1")),
      x = runif(nData["PA"]),
      y = runif(nData["PA"]),
      Dummy = runif(nData["PA"])
    ),
    EnvNames = "Dummy",
    species = "dummy"
    )

  } else {
    dat <- GetData(species, scale = TRUE)
    dat$PO <- dat$PO[,!names(dat$PO)%in%dat$EnvNames[2:length(dat$EnvNames)]]
    dat$PA <- dat$PA[,!names(dat$PA)%in%dat$EnvNames[2:length(dat$EnvNames)]]
    dat$PO[,dat$EnvNames] <- runif(nrow(dat$PO), min(dat$PO[,dat$EnvNames]), max(dat$PO[,dat$EnvNames]))
    dat$EnvNames <- dat$EnvNames[1]
    if(is.null(nPO)) nPO <- nrow(dat$PO)
  }

  dat$SimPO <- data.frame(occ = rep(1:nsim, each=nData["PO"]),
                          x = rnorm(nsim*nData["PO"]),
                          y = rnorm(nsim*nData["PO"]),
                          tmp = simNHPPquad(coefs, N=nsim*nData["PO"], max = 1, min = 0))
  names(dat$SimPO)[names(dat$SimPO)=="tmp"] <- dat$EnvNames

  etaPA <- cbind(1, dat$PA[,dat$EnvNames[1]], dat$PA[,dat$EnvNames[1]]^2)%*%coefs
  probPA <- 1- exp(-exp(etaPA)) # exp(etaPA)/(1+exp(etaPA))
  dat$SimPA <- replicate(nsim, rbinom(nrow(dat$PA), 1, probPA))

  # Add sigma
  if(!is.null(sigma)) {
    if(sigma[1] > 0) {
      dat$PO$Dummy <- rnorm(length(dat$PO$Dummy), dat$PO$Dummy, sigma[1])
      dat$SimPO$Dummy <- rnorm(length(dat$SimPO$Dummy), dat$SimPO$Dummy, sigma[1])
    }
    if(sigma[2] > 0) dat$PA$Dummy <- rnorm(length(dat$PA$Dummy), dat$PA$Dummy, sigma[2])
  }

  dat
}
