#' Calculate CV statistics for a species, using spatial or non-spatial cross-validation
#'
#' @param sp Name of species
#' @param k number of folds. Default to 5
#' @param size Size of spatial blocks. Default: 5e4
#' @param classes classes of models "lqpth"
#' @param Sizes Vector of default sizes
#' @param spatial Logical, should a spatial CV be used? Default: FALSE
#' @returns Mean CV statistics (yeah, more details needed)
#' @examples
#' \dontrun{CalcCVStatistic <- function(sp="can12", k=5, size=5e4, classes="lqpth",
#' Sizes=NULL, spatial=FALSE)}
#' @export
#'


CalcCVStatistic <- function(sp, k=5, size=5e4, classes="lqpth", Sizes=NULL, spatial=FALSE,
                            removenames = c("siteid", "spid", "x", "y", "occ", "group", "geometry")) {
  require(blockCV)

  Data <- GetData(sp=sp, scale=TRUE, sf=TRUE)
  if(!is.null(Sizes)) {
    region <- toupper(gsub("[0-9]*", "", sp))
    size <- Sizes[region]
  }
  if(is.null(data))  POdat <- GetPOdata(sp=sp, scale=TRUE, sf=TRUE)

  if(spatial) {
    dat.CV <- cv_spatial(x = POdat,column = "occ",
                         k = k, # number of folds
                         size = size, # size of the blocks in metres
                         selection = "random", iteration = 50, biomod2 = FALSE,
                         progress = FALSE, report = FALSE,plot = FALSE)

  } else {
    # dat.CV$folds_list
    dat.CV <- list(folds_list = MakeCV(x = POdat, k = k))
  }

  stats <- lapply(dat.CV$folds_list, function(block, alldat, removenames) {
    #    block <- dat.CV$folds_list[[1]]; alldat <- POdat
    traindat <- alldat[block[[1]],, drop=TRUE]
    testdat <- alldat[block[[2]],, drop=TRUE]
    EnvNames <- names(traindat)[!names(traindat)%in%removenames]
    #  Fit MaxEnt model
    MaxNet.mod <- FitMaxEnt(dat=traindat, EnvNames=EnvNames, RespName="occ",
                            PA=FALSE, classes=classes)
    if(is.null(MaxNet.mod)) {
      Valid <- c(Sensitivity=NA, Specificity=NA, TSS=NA, AUC=NA)
    } else {
      testdat$test.pred <- predict(MaxNet.mod, testdat, type="link")
      Valid <- CalcFitStats(pres=testdat$occ, pred=testdat$test.pred, thresh=NULL)
    }
    Valid
  }, alldat=POdat, removenames=removenames)

  #  stats
  Mean <- c(
    AUC = mean(unlist(lapply(stats, function(x) x["AUC"]))),
    TSS = mean(unlist(lapply(stats, function(x) x["TSS"])))
  )
  Mean
}
