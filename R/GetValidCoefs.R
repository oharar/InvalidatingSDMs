#' Get regression coefficient and/or correlation from comparing PO to PA model fits
#'
#' @param ns Name of species (e.g. "swi32")
#' @param data Data object, e.g. from GetData() or SimDataFromModel()
#' @param which which stats to retuen: "reg" and/or "cor". Default: both
#' @param modelfn Function (FitGLM, FitMaxEnt, FitRF, FitGAM). Default FitGLM
#' @param ... other arguments passed to modelfn()
#' @returns Vector of length 1 or two with reg and/or cor.
#' @details
#'
#' If the
#'
#' @examples
#' \dontrun{GetValidCoefs(1, simD, which=c("reg", "cor"))}
#' @export
#' @importFrom stats coef predict glm binomial
#'

# Function to get regression coefficient from simulation.
GetValidCoefs <- function(ns, data, which=c("reg", "cor"),
                          modelfn = FitGLM, ...) {
  if(!"reg"%in%which & !"cor"%in%which) stop("At least one of reg and cor must be in which")

  if(exists("SimPO", data)) {
    spo <- cbind(occ=data$SimPO$occ[data$SimPO$occ==ns],
                 x=rnorm(sum(data$SimPO$occ==ns)),
                 y=rnorm(sum(data$SimPO$occ==ns)),
                 Dummy=data$SimPO$Dummy[data$SimPO$occ==ns])

    data$PO <- rbind(data$PO[data$PO$occ ==0,], spo)
    data$PO$occ[data$PO$occ>0] <- 1
  }
  if(exists("SimPA", data)) data$PA$PresAbs <- factor(data$SimPA[,ns], levels=c("0", "1"))
  if(!exists("occ", data$PO)) stop("No occ in PO or SimPO")
  if(!exists("PresAbs", data$PA)) stop("No PresAbs in PA or SimPA")

  POmod <- modelfn(dat=data$PO, EnvNames=data$EnvNames, RespName="occ",
                   PA=FALSE, class="lq")
  data$PA$POPred <-  predict(POmod, data$PA, type="link")
  data$PA$POPred <-  data$PA$POPred - mean(data$PA$POPred)


  res <- list(sim=ns)
  if("reg"%in%which) {
    validmod <- glm(PresAbs~POPred, data=data$PA, family=binomial("logit"))
    beta <- as.vector(coef(validmod)["POPred"])
  } else { beta <- NULL}
  if("cor"%in%which) {
    PAmod <- modelfn(dat=data$PA, EnvNames=data$EnvNames, RespName="PresAbs",
                     PA=TRUE, ...)
    data$PA$PAPred <-  predict(PAmod, data$PA, type="link")
    cor <- cor(data$PA$POPred, data$PA$PAPred)
  } else { cor <- NULL}
  res <- c(beta, cor)
  res
}
