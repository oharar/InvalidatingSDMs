#' Fit a GLM
#'
#' @param dat Data frame of data to be used
#' @param EnvNames Vector of names of environmental variables
#' @param RespName Name of response vector. Defaults to "occ"
#' @param PA Logicla, should the data bse assumeed to be PA? Defaults to FALSE
#' @param classes What model should be fitted? Character vector, default "lqi"
#' @returns   A glm object
#'  @details
#'  The model wil fit up to a second-order Taylor series, i.e. linear ("l"),
#'  quadratic ("q") and first order interactions ("i"). These are specified in
#'  the classes argument, for compatability with MaxNet.
#'
#' @examples
#' \dontrun{POmod <- FitGLM(dat=Data$PO, EnvNames=Data$EnvNames, RespName="occ", PA=FALSE, classes="l")}
#'

FitGLM <- function(dat, EnvNames, RespName="occ", PA=FALSE, classes="lqi") {

  EnvNamesNotInData <- EnvNames[!sapply(EnvNames, function(EN, dtn) EN%in%dtn, dtn=names(dat))]
  if(length(EnvNamesNotInData)>0) {
    stop(paste0("Variables ", paste(EnvNamesNotInData, collapse=", "), " not in dat"))
  }

  dat$presfact <- dat[,RespName]!=0
  form <- formula(paste0("presfact ~ ", paste0(EnvNames, collapse =" + ")))
  if(grepl("q", classes)) {
    EnvNamesNotF <- EnvNames[!sapply(dat[,EnvNames], is.factor)]
    form <- update(form, paste0(". ~ . + I(", paste0(EnvNamesNotF, collapse ="^2) + I("), "^2)"))
  }
  if(grepl("i", classes)) {
    form <- update(form, paste0(". ~ . + (", paste0(EnvNames, collapse =" + "), ")^2"))
  }

  wt <- if(PA) {
    wt <- 1
  } else {
    wt <- 1 + dat$occ*99
  }

  mod <- glm(form, data=dat, weights=wt, family="binomial")

  mod
}
