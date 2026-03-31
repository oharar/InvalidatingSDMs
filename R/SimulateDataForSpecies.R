#' Simulate new data (PA and PO) from model fitted to real data.
#' @param species Name of species (e.g. "swi32")
#' @param sigma Overdispersion. Either NULL (default), or positive number of length 1 or 2
#' @param newdata Data to simulate on. Defualts to NULL, in which case it simulates on current data
#' @param PA should the simulation model be fitted to the PA data? Default TRUE, if not fit to PO data
#' @param nsim Number of simulations. Default: 1
#' @param ... Additional arguments. None used.
#' @returns data in same format as from GetData().
#' @details
#' If sigma is NULL htere is no overdispersion in the simulated data.
#' If it is of length 1, this value is used for both PA and PO data.
#' If it is length 2, the first is used for PO, second for PA.
#' @examples
#' \dontrun{SimulateDataForSpecies("can02")}
#' @export
#' @importFrom stats formula glm binomial
#'

SimulateDataForSpecies <- function(species, sigma=NULL, newdata=NULL, PA=TRUE,
                                   nsim=1, ...) {

  # Get PA data to fit a model to
  data <- GetData(sp=species, scale=TRUE)
  N <- sum(data$PO$occ)
  if(is.null(newdata)) newdata <- data

  # fit model with linear features to data. If PO, uses (almost) infinite weights.
  YY <- ifelse(PA, "PresAbs ~", "occ ~")
  f <- formula(paste(YY, paste(data$EnvNames, collapse = " + ")))

  if(!PA) {
    Wt <- 1+ (data$PO$occ * 99)
    truemod <- glm(f, data=data$PO, family=binomial("logit"), weights=Wt)
  } else {
    truemod <- glm(f, data=data$PA, family=binomial("logit"))
  }

  # Simulate data
  # if no new data, simulate on original PA and PO data
  res <- SimDataFromModel(mod=truemod, newdata=newdata, N=N, sigma=sigma, nsim=nsim)
  res$EnvNames <- data$EnvNames
  res$species <- species

  res
}
