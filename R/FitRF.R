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
#' @returns   An object of class randomforest and RFpred. The latter is needed
#'  to allow prediction on the logit scale.
#' @details
#'  This fits a default random forest. The predict function is needed for internal
#'  compatability.
#'
#' @examples
#' \dontrun{FitRF(dat=Data$PO, EnvNames=Data$EnvNames, RespName="occ", PA=FALSE)}
#'
FitRF <- function(dat, EnvNames, RespName="occ", PA=FALSE) {
  require(randomForest)
  EnvNamesNotInData <- EnvNames[!sapply(EnvNames, function(EN, dtn) EN%in%dtn, dtn=names(dat))]
  if(length(EnvNamesNotInData)>0) {
    stop(paste0("Variables ", paste(EnvNamesNotInData, collapse=", "), " not in dat"))
  }

  wt <- if(PA) {
    wt <- 1
  } else {
    wt <- 1 + dat$occ*99
  }

  RF <- randomForest::randomForest(x = PO[,EnvNames], y = factor(PO[,RespName], levels=c(0,1)), weights= wt)
  class(RF) <- c("RFpred", class(RF))
  RF
}

# Predict from random forest. Need this to get linear scale.
#' @rdname FitRF
predict.RFpred <- function(object, newdata, ...) {
  res <- randomForest:::predict.randomForest(object, newdata=newdata, type="prob", ...)
  res <- log(res[,"1"]/(1-res[,"1"]))
  res <- res - mean(res)
  res
}
