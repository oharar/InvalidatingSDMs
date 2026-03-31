#' Calculate goodness of fit statistics
#'
#' @param pred Predicted
#' @param pres Classes for modelfit, e.g. "lqpth" for MaxEnt, "lqi" for GLM
#' @param thresh Which model to fit. Currently either "maxent" or "glm". Default: maxent
#' @returns A vector of Sensitivity, Specificity, TSS and AUC
#' @examples
#' CalcFitStats(pres=seq(0,1, length=30), pred=rep(c(0,1),each=15), thresh=0.1)
#' @export
#'


CalcFitStats <- function(pres, pred, thresh=NULL) {
  if(is.null(thresh)) thresh <- mean(pred)
  PredOne <- pred > thresh

  #  ConfMat <- table(pres, PredOne)
  Sens <- sum(PredOne*pres)/sum(PredOne + 1e-6)
  Spec <- sum((1-PredOne)*(1-pres))/sum(1-PredOne + 1e-6)
  TSS <- Sens + Spec - 1
  AUC <- Metrics::auc(pres, pred)
  c(Sensitivity = Sens, Specificity = Spec, TSS=TSS, AUC=AUC)
}

