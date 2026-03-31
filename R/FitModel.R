#' Wrapper for various models
#'
#' @description
#' A wrapper for the different model fitting functions
#'
#' @param modelfn Function (FitGLM, FitMaxEnt, FitRF, FitGAM). Default FitGLM
#' @param dat Data frame of data to be used
#' @param classes What functions of the predictors should be fitted?
#' Character vector, default "l"
#' @param EnvNames Vector of names of environmental variables
#' @param RespName Name of response vector. Defaults to "occ"
#' @param PA Logical, should the data be assumed to be PA? Defaults to FALSE
#' @returns An object of the class of the model function.
#' @details
#'  This just calls the modelfn
#'
#' @examples
#' \dontrun{FitModel(modelfn="FitGLM", dat=Data$PO, EnvNames=Data$EnvNames,
#' RespName="occ", PA=FALSE)}
#' @export
#'
FitModel <- function(modelfn=FitGLM, dat, classes="l", EnvNames, RespName="occ", PA=FALSE) {
  if(!(modelfn%in%c("FitGLM", "FitMaxEnt", "FitRF", "FitGAM")))
    stop("modelfn should be one of FitGLM, FitMaxEnt, FitRF or FitGAM")
  EnvNamesNotInData <- EnvNames[!sapply(EnvNames, function(EN, dtn) EN%in%dtn, dtn=names(dat))]
  if(length(EnvNamesNotInData)>0) {
    stop(paste0("Variables ", paste(EnvNamesNotInData, collapse=", "), " not in dat"))
  }

  mod <- modelfn(dat=dat, classes=classes, EnvNames=EnvNames, RespName=RespName, PA=PA)
  mod
}
