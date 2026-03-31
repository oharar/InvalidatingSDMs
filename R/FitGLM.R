#' Fit a GLM
#'
#' @param dat Data frame of data to be used
#' @param EnvNames Vector of names of environmental variables
#' @param RespName Name of response vector. Defaults to "occ"
#' @param PA Logical, should the data bse assumed to be PA? Defaults to FALSE
#' @param classes What model should be fitted? Character vector, default "lqi"
#' @param link Link function: default "logit"
#' @param ... Not used, but allows FitModel() to work safely
#' @returns   A glm object
#' @details
#'  The model will fit up to a second-order Taylor series, i.e. linear ("l"),
#'  quadratic ("q") and first order interactions ("i"). These are specified in
#'  the classes argument, for compatability with MaxNet.
#'
#'  If there is only one covariate, there are no interactions.
#'
#' @examples
#' \dontrun{FitGLM(dat=Data$PO, EnvNames=Data$EnvNames, RespName="occ",
#'      classes="l")}
#' @export
#' @importFrom stats formula update glm
#'

FitGLM <- function(dat, EnvNames, RespName="occ", PA=FALSE, classes="lqi",
                   link="logit", ...) {
  EnvNamesNotInData <- EnvNames[!sapply(EnvNames, function(EN, dtn) EN%in%dtn, dtn=names(dat))]
  if(length(EnvNamesNotInData)>0) {
    stop(paste0("Variables ", paste(EnvNamesNotInData, collapse=", "), " not in dat"))
  }

  dat$presfact <- dat[,RespName]!=0
  form <- formula(paste0("presfact ~ ", paste0(EnvNames, collapse =" + ")))
  if(grepl("q", classes)) {
    if(length(EnvNames)==1) {
      EnvNamesNotF <- EnvNames[!is.factor(dat[,EnvNames])]
    } else {
      EnvNamesNotF <- EnvNames[!sapply(dat[,EnvNames], is.factor)]
    }
    if(length(EnvNamesNotF) >0) {
      form <- update(form, paste0(". ~ . + I(", paste0(EnvNamesNotF, collapse ="^2) + I("), "^2)"))
    }
  }
  if(grepl("i", classes) & length(EnvNames)>1) {
    form <- update(form, paste0(". ~ . + (", paste0(EnvNames, collapse =" + "), ")^2"))
  }

  wt <- if(PA) {
    wt <- rep(1, nrow(dat))
  } else {
    wt <- 1 + dat[,RespName]*99
  }

  mod <- glm(form, data=dat, weights=wt, family="binomial")

  mod
}
