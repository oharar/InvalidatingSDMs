#' Simulate new data (PA and PO) from a model
#'
#' @description
#' SimDataFromModel() simulates data from a model
#'
#' SimDataFromWeights() is an internal function that simulates data from
#' (log-)weights (calculated from the model, of course)
#'
#' @param mod model that predict(mod, newdata = ..., type = "link") will work on
#' @param newdata Data to simulate on. Defualts to NULL, in which case it simulates on current data
#' @param N should the simulation model be fitted to the PA data? Default TRUE, if not fit to PO data
#' @param sigma Overdispersion. Either NULL (default), or positive number of length 1 or 2
#' @param lnWt: log of weights
#' @param PA: Should PA or PO data be simulated? Default: FALSE, i.e. PO
#' @param ... Additional arguments. None used.
#' @returns data in same format as from GetData().
#' @details
#' If sigma is NULL htere is no overdispersion in the simulated data.
#' If it is of length 1, this value is used for both PA and PO data.
#' If it is length 2, the first is used for PO, second for PA.
#'
#' Hopefully you won't need to use SimDataFromWeights()
#' @examples
#' \dontrun{SimulateDataForSpecies("can02")}
#'

SimDataFromModel <- function(mod, newdata, N, sigma=NULL) {
  if(!is.null(sigma)) {
    if(length(sigma)==1) sigma <- rep(sigma,2)
  }

  if("PA"%in%names(newdata)) {
    eta <- predict(mod, newdata = newdata$PA, type = "link")
    res <- list(PA = newdata$PA)
  } else {
    res <- list(PA = newdata)
    eta <- predict(mod, newdata = newdata, type = "link")
  }
  res$PA$PresAbsNum <- SimDataFromWeights(lnWt=eta, PA=TRUE, sigma=sigma[2])

  if("PO"%in%names(newdata)) {
    etaO <- predict(mod, newdata = newdata$PO, type = "link")
    res$PO <- newdata$PO
  } else {
    res$PA <- newdata
    etaO <- predict(mod, newdata = newdata, type = "link")
  }
  res$PO$occ <- SimDataFromWeights(lnWt=etaO, PA=FALSE, N=N, sigma=sigma[1])

  res
}

#' @rdname SimDataFromModel
SimDataFromWeights <- function(lnWt, PA=FALSE, N=5, sigma=NULL) {
  if(!is.null(sigma)) {
    if(sigma>0) lnWt <- rnorm(length(lnWt), lnWt, sigma)
  }
  if(PA) {
    pr <- 1/(1+exp(-lnWt))
    res <- rbinom(length(lnWt), 1, pr)
  } else {
    Wt <- pmin(1e5,exp(lnWt - mean(lnWt))) # adjust for infinite weights
    SimPO <- sample.int(n=length(Wt), size=N, prob=Wt/sum(Wt), replace=FALSE)
    res  <- as.numeric((1:length(Wt))%in%SimPO)
  }
  res
}
