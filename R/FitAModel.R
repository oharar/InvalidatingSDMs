#' Fit a model (MaxEnt, GLM etc) to a species data set in disdat, and produce validation statistics and predictions.
#'
#' @param Data Data in format from GetData()
#' @param model Which model to fit. Currently either "maxent" or "glm". Default: glm
#' @param classes Classes for modelfit, e.g. "lqpth" for MaxEnt, "lqi" for GLM
#' @param verbose logical, message update how far it's got? Defaults to FALSE
#' @param link link function for validation model. Default: logit.
#' @param valid Should validation statistics be returned? Default: FALSE
#' @param pred Should predictions be returned (on linear scale)? Default: FALSE
#' @param prob Should prediction probabilities be returned? Default: FALSE.
#' @param savemodels Should the models objects be returned? Default: FALSE.
#' @param ... Additional arguments. None used.
#' @returns A list with elements alpha (intercept from PO model), coefficients
#' (parameters from validation model) and confint (confidence interval for
#' parameters from validation model). Plus, optionally pred (data frame of
#' predictions on PA data), pred.prob (data frame of predicted probabilities on
#' PA data), valid (validation statistics), and POmod, validmod and PAmod (model
#' objects)
#' @details
#' The function fits a model (e.g. MaxEnt) to the PO data, and makes predictions
#' on the PA data. It then uses these predictions as a predictor on the PA data,
#' using a logistic regression. In theory this should give a model with a slope of 1.
#'
#' In addition, original model type is also fitted to the PA data. This allows
#' us to compare the model fits: how well does the PO model do compared to the
#' optimal model?
#' @examples
#' \dontrun{GetPOdata("can02")}
#'

FitAModel <- function(Data, model= "glm", classes="l", verbose=FALSE, link="logit",
                      valid=FALSE, pred=FALSE, prob = FALSE,
                      savemodels = FALSE, ...) {
  if(!model%in%c("maxent", "glm")) stop("Model should be maxent or glm")
  if(!"PO"%in%names(Data)) stop("Data should have PO")
  if(!"PA"%in%names(Data)) stop("Data should have PA")
  if(!"EnvNames"%in%names(Data)) stop("Data should have EnvNames")
  model <- tolower(model) # otherwise I'll be worrying about glm or GLM.

  if(verbose) message("Starting ", Data$species, " now")

  #  Fit model
  if(model == "maxent") {
    POmod <- FitMaxEnt(dat=Data$PO, EnvNames=Data$EnvNames, RespName="occ",
                       PA=FALSE, classes=classes)
    alpha = POmod$alpha
  }
  if(model == "glm") {
    POmod <- FitGLM(dat=Data$PO, EnvNames=Data$EnvNames, RespName="occ",
                    PA=FALSE, classes=classes)
    alpha = coef(POmod)["(Intercept)"]
  }

  if(verbose) message("PO model for ", Data$species, " done")

  # Validate on PA data
  if(is.null(POmod)) {
    PAmod <- NULL
    res <- NULL
  } else {
    Data$PA$POPred <-  predict(POmod, Data$PA, type="link")
    Data$PA$POPred <-  Data$PA$POPred - mean(Data$PA$POPred)
    validmod <- glm(PresAbs~POPred, data=Data$PA, family=binomial(link))

    # Fit  model to PA data as PA
    if(model == "maxent") {
      PAmod <- FitMaxEnt(dat=Data$PA, EnvNames=Data$EnvNames, RespName="PresAbsNum",
                         PA=TRUE, classes=classes)
    }
    if(model == "glm") {
      PAmod <- FitGLM(dat=Data$PA, EnvNames=Data$EnvNames, RespName="PresAbsNum",
                      PA=TRUE, classes=classes)
    }
    res <- list(alpha = alpha,
                coefficients = coef(validmod),
                confint = confint(validmod))

  }

  if(verbose) message("Validation for ", Data$species, " done")
  # Combine predictions
  if(pred | valid) {
    if(!is.null(PAmod)) {
      Predicted <- data.frame(PO = Data$PA$POPred,
                              valid = predict(validmod, newdata=Data$PA, type = "link"),
                              PA = predict(PAmod, newdata=Data$PA[,Data$EnvNames], type = "link")

      )
      Predicted <- apply(Predicted, 2, scale, scale=FALSE) # Mean centre
      if(valid) {
        Valid <- apply(Predicted, 2, function(pred, pres)  {
          CalcFitStats(pres=pres, pred=pred, thresh=NULL)
        }, pres=Data$PA$PresAbsNum)
      }

    } else {
      Predicted <- NULL
      Valid <- NA
    }

    # Return probabilities
    if(prob) {
      if(!is.null(PAmod)) {
        Predicted.prob <- data.frame(PO = predict(POmod, Data$PA, type="logistic"),
                                     valid = predict(validmod, newdata=Data$PA, type = "response"),
                                     PA = predict(PAmod, newdata=Data$PA[,Data$EnvNames], type = "logistic")
        )
      } else {
        Predicted.prob <- NULL
      }

    }
  }
  # Calculate validation Statistics

  if(pred) {
    res$pred <- Predicted
    if(prob) res$pred.prob <- Predicted.prob
  }
  if(valid) res$valid <- Valid
  if(savemodels) {
    res$POmodel <- POmod
    res$validmod <- validmod
    res$PAmodel <- PAmod
  }
  res
}
