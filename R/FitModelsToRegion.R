#' Get data and fit models for all species in a region
#' @param region region in disdat
#' @param remove Variables in data to remove as they are not environmental.
#' Default: c("siteid", "spid", "x", "y", "occ", "group")
#' @param modelfn Function (FitGLM, FitMaxEnt, FitRF, FitGAM). Default FitGLM
#' @param classes Classes for modelfit, e.g. "lqpth" for MaxEnt, "lqi" for GLM. Default "l"
#' @param verbose logical, message update how far it's got? Defaults to FALSE
#' @param threshold Minimum number of PO and PA points for analysis (same threshold
#' for both). Default: 20
#' @param link link function for validation model. Default: logit.
#' @param save should the output be saved to its own file? Default FALSE
#' @param path file path to data/tmp Default to "".
#' @param ... Additional arguments. None used.
#' @returns List of FitModelsToSpecies() output
#' @details
#' Takes ages
#' if save=TRUE, the output is saved to paste0(path, "data/tmp/", modelfn, sp, ".rda")).
#' @examples
#' \dontrun{FitModelsToRegion("SWI")}
#' @export
#'

FitModelsToRegion <- function(region, remove=c("siteid", "spid", "x", "y", "occ", "group"),
                              modelfn=FitGLM, classes="l", verbose=FALSE, threshold = NULL,
                              link="logit", save=FALSE, path="", ...) {
  if(save) {
    fpath <- paste0(path, "data/tmp/")
    if(!dir.exists(fpath)) stop(paste0("no directory", fpath))
  }
  bgEnv <- disdat::disBg(region)
  EnvNames <- names(bgEnv)[!(names(bgEnv)%in%remove)]
  PO <- disdat::disPo(region)

  if(region%in%c("NSW", "AWT")) {
    PA <- sapply(unique(PO$group), function(grp, reg) disdat::disPa(reg, group = grp),
                 reg=region,simplify=FALSE)
    PA <- unlist(lapply(PA, function(df, rem) {
      colSums(df[,!names(df)%in%rem])
    }, rem=remove))
    names(PA) <- gsub(".*\\.", "", names(PA))
  } else {
    PA <- disdat::disPa(region)
  }

  SppPO <- table(PO$spid)
  SppPA <- names(PA)[!names(PA)%in%remove]
  if(!is.null(threshold)) {
    SpNames <- names(SppPO)[SppPO>=threshold & SppPA>=threshold]
  } else {
    SpNames <- names(SppPO)
  }


  #  sp <- SpNames[38]
  #  Coefs <- future_sapply(SpNames, FitMaxEntToSp,
  if(save) {
    Coefs <- future.apply::future_sapply(SpNames, function(sp, ...) {
      res <- FitModelsToSpecies(sp, ...)
      save(res, file=paste0(path, "data/tmp/", res$model[1], sp, ".rda"))
      res
    }, modelfn=modelfn,classes=classes, verbose=verbose, future.seed=TRUE,
    link=link, simplify=FALSE, ...)
  } else {
    Coefs <- future.apply::future_sapply(SpNames, FitModelsToSpecies, modelfn=modelfn,
                                         classes=classes, verbose=verbose,
                                         future.seed=TRUE, link=link, simplify=FALSE, ...)
  }
  Coefs
}
