#' Fit a GAM
#'
#' @param dat Data frame of data to be used
#' @param EnvNames Vector of names of environmental variables
#' @param RespName Name of response vector. Defaults to "occ"
#' @param PA Logical, should the data be assumed to be PA? Defaults to FALSE
#' @param ... Not used, but allows FitModel() to work safely
#' @returns   A gam object: ?mgcv::gam for details.
#' @details
#'  This fits a default GAM, so probably needs more work.
#'  If there are less than 10 values for a numeric variables, it fits a linear effect
#'  for that variable. 10 is arbitrary, but hopefully works.
#'
#' @examples
#' \dontrun{POmod <- FitGAM(dat=Data$PO, EnvNames=Data$EnvNames, RespName="occ", PA=FALSE)}
#' @export
#' @importFrom stats formula update
#'

FitGAM <- function(dat, EnvNames, RespName="occ", PA=FALSE, ...) {
  EnvNamesNotInData <- EnvNames[!sapply(EnvNames, function(EN, dtn) EN%in%dtn, dtn=names(dat))]
  if(length(EnvNamesNotInData)>0) {
    stop(paste0("Variables ", paste(EnvNamesNotInData, collapse=", "), " not in dat"))
  }

  dat$presfact <- dat[,RespName]!=0
  IsFactor <- sapply(dat[,EnvNames], function(x) (is.factor(x)|length(unique(x))<10))
  form <- formula(paste0("presfact ~ s(", paste0(EnvNames[!IsFactor], collapse =") + s("), ")"))
  if(any(IsFactor))   form <- update(form, paste0(". ~ . + ", paste0(EnvNames[IsFactor], collapse =" + ")))

  wt <- if(PA) {
    wt <- rep(1, nrow(dat))
  } else {
    wt <- 1 + dat$occ*99
  }

  mod <- mgcv::gam(form, data=dat, family="binomial", weights = wt, ...)

  mod
}
