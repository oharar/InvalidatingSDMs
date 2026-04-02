#' Fit a random forest model
#'
#' @description
#' `FitRF()` fits a random forest model
#'
#' `predict.RFpred()` predicts new data on the logit scale
#'
#' @param dat Data frame of data to be used
#' @param EnvNames Vector of names of environmental variables
#' @param RespName Name of response vector. Defaults to "occ"
#' @param PA Logical, should the data bse assumeed to be PA? Defaults to FALSE
#' @param object RFpred object
#' @param newdata Data frame of new data
#' @param type type of prediction. Default is "prob", alternative in "link",
#' which will return the centred log odds
#' @param ... Other arguments passed to predict.randomForest() or FitRF()
#' @returns   An object of class randomforest and RFpred. The latter is needed
#'  to allow prediction on the logit scale.
#' @details
#'  This fits a default random forest. The predict function is needed for internal
#'  compatability.
#'
#'The ... in FitRF() is currently only there to allow FitModel() to call is and
#'pass unused arguments through.
#'
#' @examples
#' \dontrun{FitRF(dat=Data$PO, EnvNames=Data$EnvNames, RespName="occ", PA=FALSE)}
#' @export
#'
FitRF <- function(dat, EnvNames, RespName="occ", PA=FALSE, ...) {
  EnvNamesNotInData <- EnvNames[!sapply(EnvNames, function(EN, dtn) EN%in%dtn, dtn=names(dat))]
  if(length(EnvNamesNotInData)>0) {
    stop(paste0("Variables ", paste(EnvNamesNotInData, collapse=", "), " not in dat"))
  }

  RF <- randomForest::randomForest(x = dat[,EnvNames], y = factor(dat[,RespName], levels=c(0,1)))
  class(RF) <- c("RFpred", class(RF))
  RF
}

# Predict from random forest. Need this to get linear scale.
#' @rdname FitRF
#' @export predict.RFpred
#' @export
predict.RFpred <- function(object, newdata, type="prob", ...) {
  res <- randomForest:::predict.randomForest(object, newdata=newdata, type="prob", ...)[,"1"]
  if(type=="link") {
    res <- log(res/(1-res))
    res <- res - mean(res[is.finite(res)])
  }
  res
}
