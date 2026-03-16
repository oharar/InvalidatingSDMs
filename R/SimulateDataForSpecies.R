#' Simulate new data (PA and PO) from model fitted to real data.
#' @param species Name of species (e.g. "swi32")
#' @param sigma Overdispersion. Either NULL (default), or positive number of length 1 or 2
#' @param newdata Data to simulate on. Defualts to NULL, in which case it simulates on current data
#' @param PA should the simulation model be fitted to the PA data? Default TRUE, if not fit to PO data
#' @param ... Additional arguments. None used.
#' @returns data in same format as from GetData().
#' @details
#' If sigma is NULL htere is no overdispersion in the simulated data.
#' If it is of length 1, this value is used for both PA and PO data.
#' If it is length 2, the first is used for PO, second for PA.
#' @examples
#' \dontrun{SimulateDataForSpecies("can02")}
#'

SimulateDataForSpecies <- function(species, sigma=NULL, newdata=NULL, PA=TRUE, ...) {
  region <- toupper(gsub("[0-9]*", "", species))

  require(maxnet)
  if(!is.null(sigma)) {
    if(any(sigma<0)) stop("Sigma must be NULL or non-negative")
    if(length(sigma)==1) sigma <- rep(sigma,2)
  }
  # Get PA data to fit a model to
  Data <- GetData(sp=species, scale=FALSE)
  N <- sum(Data$PO$occ)
  if(is.null(newdata)) newdata <- Data

  # fit model with linear features to data. If PO, uses (almost) infinite weights.
  YY <- ifelse(PA, "PresAbs ~", "occ ~")
  f <- formula(paste(YY, paste(Data$EnvNames, collapse = " + ")))

  if(!PA) {
    Wt <- 1+ (Data$PO$occ * 99)
    truemod <- glm(f, data=Data$PO, family=binomial("logit"), weights=Wt)
  } else {
    Wt <- rep(1, nrow(Data$PA))
    truemod <- glm(f, data=Data$PA, family=binomial("logit"), weights=Wt)
  }

  # Simulate data
  # if no new data, simulate on original PA and PO data
  res <- SimDataFromModel(mod=truemod, newdata=newdata, N=N, sigma=sigma)
  res$EnvNames <- Data$EnvNames
  res$species <- species

  res
}
