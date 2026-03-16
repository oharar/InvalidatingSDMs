#' Get data and fit models for one species.
#' @param sp species
#' @param model Which model to fit. Currently either "maxent" or "glm". Default: glm
#' @param classes Classes for modelfit, e.g. "lqpth" for MaxEnt, "lqi" for GLM
#' @param verbose logical, message update how far it's got? Defaults to FALSE
#' @param sim Should the data be simulated? Defaults to FALSE
#' @param future.seed Needed for parallelisation and repeatability. Default: TRUE
#' @param link link function for validation model. Default: logit.
#' @param onlySumm Should just the summaries be returned? Default: FALSE
#' @param ... Additional arguments. None used.
#' @returns If onlySumm is false, returns the fitted model. Otherwise just some summaries.
#' @details
#' If sim=TRUE, it simulates data with SimStatsFromData()
#' @examples
#' \dontrun{FitModelsToSpecies("can02")}
#'

FitModelsToSpecies <- function(sp, model="glm", classes="l", verbose=FALSE, sim=FALSE,
                   future.seed=TRUE, link="logit", onlySumm = FALSE, ...) {
  if(sim) {
    Data <- SimStatsFromData(sp, ...)
  } else {
    Data <- GetData(sp, ...)
  }
  FM <- FitAModel(Data, model=model, classes=classes, verbose=verbose, ...)
  #  FM <- FitAModel(Data, classes=classes, verbose=verbose, pred=TRUE, valid = TRUE)

  if(onlySumm) {
    res <- c(corModels = ifelse(is.null(FM$pred), NA, cor(FM$pred[,"PO"], FM$pred[,"PA"])),
             AUC = ifelse(is.null(FM$valid), NA, FM$valid["AUC", "PO"]),
             TSS = ifelse(is.null(FM$pred), NA, FM$valid["TSS", "PO"]),
             beta = ifelse(is.null(FM$coefficients), NA, FM$coefficients["POPred"]))
    return(res)
  } else {
    return(FM)
  }
}
