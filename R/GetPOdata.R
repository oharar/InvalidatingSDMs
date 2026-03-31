#' Get presence only data from disdat package
#'
#' @param sp species name (must be valid in disdat)
#' @param removenames vector of variable names to remove from list of environmental variables. Default: c("siteid", "spid", "x", "y", "occ", "group", "geometry"),
#' @param scale Logical, should the numerical covaraicne be scaled? Defaults to TRUE
#' @param sf logical, should an sf object be returned? Defaults to FALSE
#' @param otherSpBG Should other species be used as background points? Defaults to FALSE
#' @returns data frame or sf object with "occ, a 0/1 integer: 0=background, 1=presence,
#  and columns of the environmental covariates, converted to factors when appropriate.
#' @examples
#' \dontrun{GetPOdata("can02")}
#' @export
#' @importFrom stats sd
#'

GetPOdata <- function(sp, removenames = c("siteid", "spid", "x", "y", "occ", "group", "geometry"),
                      scale=TRUE, sf=FALSE, otherSpBG=FALSE) {
  region <- toupper(gsub("[0-9]*", "", sp))

  if(otherSpBG) {
    bgEnv <- disdat::disPo(region)[disdat::disPo(region)$spid!=sp,]
    bgEnv$SiteLoc <- paste0(bgEnv$x, bgEnv$y)
    Use <- sapply(unique(bgEnv$SiteLoc),
                  function(site, dat) which(dat$SiteLoc==site)[1], dat=bgEnv)
    bgEnv <- bgEnv[Use,]
    bgEnv$occ <- 0 # otherwise everything is a presence...
    bgEnv$SiteLoc <- NULL # remove to make consistent
  } else {
    bgEnv <- disdat::disBg(region)
  }
  EnvNames <- names(bgEnv)[!(names(bgEnv)%in%removenames)]
  Pres <- disdat::disPo(region)[disdat::disPo(region)$spid==sp,c("occ", "x", "y", EnvNames)]

  dat <- rbind(Pres, bgEnv[,c("occ", "x", "y", EnvNames)])
  dat <- ConvertFactors(dat, region)

  if(sf) {
    dat <- sf::st_as_sf(dat, coords = c("x", "y"), crs = disdat::disCRS(region)) # subset the species
  }
  if(scale) {
    EnvNamesNoFactor <- names(dat)[!names(dat)%in%removenames & !sapply(dat, is.factor)]
    means <- apply(dat[,EnvNamesNoFactor, drop=TRUE], 2, mean)
    sds <- apply(dat[,EnvNamesNoFactor, drop=TRUE], 2, sd)
    dat[,EnvNamesNoFactor] <- scale(dat[,EnvNamesNoFactor, drop=TRUE])
    attr(dat, "envmeans") <- means
    attr(dat, "envsds") <- sds
  }

  dat
}
