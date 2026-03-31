#' Fit a MaxEnt model
#'
#' @param dat Data frame of data to be used
#' @param EnvNames Vector of names of environmental variables
#' @param RespName Name of response vector. Defaults to "occ"
#' @param PA Logical, should the data bse assumeed to be PA? Defaults to FALSE
#' @param classes What model should be fitted? Character vector, default "l",
#'     but any elements from "lqpth" can be used.
#' @param ... Not used, but allows FitModel() to work safely
#' @returns   A maxnet object: see ?maxnet for details. Or NULL if the model fit fails.
#' @details
#'  The function will try to fit the full model, but will delete terms (starting
#'  with h) if it fails.
#'
#' @examples
#' \dontrun{FitMaxEnt(trydata, RespName = "occ", EnvNames =names(trydata)[!names(trydata)=="occ"],
#'          classes="lqpth")}
#' @export
#'

FitMaxEnt <- function(dat, EnvNames, RespName="occ", PA=FALSE, classes="l", ...) {
  EnvNamesNotInData <- EnvNames[!sapply(EnvNames, function(EN, dtn) EN%in%dtn, dtn=names(dat))]
  if(length(EnvNamesNotInData)>0) {
    stop(paste0("Variables ", paste(EnvNamesNotInData, collapse=", "), " not in dat"))
  }

  wt <- ifelse(PA, 1, 100)
  TryClasses <- sapply(nchar(classes):1, function(wh, str) substr(str, 1, wh),
                       str=classes)

  for(cl in TryClasses) {
    mod <- tryCatch(maxnet::maxnet(p=dat[,RespName, drop=TRUE],
                                   data=dat[,EnvNames, drop=TRUE], wt=wt,
                           f=maxnet::maxnet.formula(p=dat[,RespName, drop=TRUE],
                                                    data=dat[,EnvNames, drop=TRUE],
                                            classes=cl)),
                    error = function(msg){ return(NULL) })
    if(is.null(mod)) {
      warning(paste0("Model not converged with ", cl,
                     " classes. Trying without ", substr(cl, nchar(cl), nchar(cl))))
    } else {
      break
    }
  }
  mod
}
