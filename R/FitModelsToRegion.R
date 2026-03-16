#' Get data and fit models for all species in a region
#' @param region region in disdat
#' @param remove Variables in data to remove as they are not environmental.
#' Default: c("siteid", "spid", "x", "y", "occ", "group")
#' @param model model to fit. Defualts to GLM
#' @param classes Classes for modelfit, e.g. "lqpth" for MaxEnt, "lqi" for GLM. Default "l"
#' @param verbose logical, message update how far it's got? Defaults to FALSE
#' @param sim Should the data be simulated? Defaults to FALSE
#' @param POthreshold Minimum number of PO points for analysis. Default: 20
#' @param link link function for validation model. Default: logit.
#' @param ... Additional arguments. None used.
#' @returns List of FitModelsToSpecies() output
#' @details
#' Takes ages
#' @examples
#' \dontrun{FitModelsToRegion("SWI")}
#'

FitModelsToRegion <- function(region, remove=c("siteid", "spid", "x", "y", "occ", "group"),
                       model="glm", classes="l", verbose=FALSE, POthreshold = 20,
                       link="logit", ...) {
  require(disdat)
  require(maxnet)
  require(future.apply)
  bgEnv <- disBg(region)
  EnvNames <- names(bgEnv)[!(names(bgEnv)%in%remove)]
  Spp <- table(disPo(region)$spid)
  SpNames <- names(Spp)[Spp>=POthreshold]

  #  sp <- SpNames[38]
  #  Coefs <- future_sapply(SpNames, FitMaxEntToSp,
  Coefs <- future_sapply(SpNames, FitModelsToSpecies, model=model,
                         classes=classes, verbose=verbose,
                         future.seed=TRUE, link=link, simplify=FALSE, ...)
  Coefs
}
