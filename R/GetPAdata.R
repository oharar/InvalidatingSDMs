#' Get presence absences data from disdat package
#'
#' @param sp species name (must be valid in disdat)
#' @param removenames vector of variable names to remove from list of environmental variables. Default: c("siteid", "spid", "x", "y", "occ", "group", "geometry"),
#' @param scale Logical, should the numerical covariance be scaled? Defaults to TRUE
#' @param sf logical, should an sf object be returned? Defaults to FALSE
#' @returns Either a data frame (if sf==FALSE) or an sf object, with the presence-absence data
#' @examples
#' \dontrun{GetPAdata("can02")}
#' @export
#' @importFrom stats sd
#'

GetPAdata <- function(sp, removenames = c("siteid", "spid", "x", "y", "occ", "group", "geometry"),
                      scale=TRUE, sf=FALSE) {
  region <- toupper(gsub("[0-9]*", "", sp))

  if(region%in%c("NSW", "AWT")) {
    Potmp <- disdat::disPo(region)
    grp <- Potmp$group[Potmp$spid==sp][1]
    PA <- disdat::disPa(region, group = grp)[,c("siteid", sp)]
    PAEnv <- disdat::disEnv(region, group = grp)
  } else {
    PA <- disdat::disPa(region)[,c("siteid", sp)]
    PAEnv <- disdat::disEnv(region)
  }
  PAEnv <- ConvertFactors(dat=PAEnv, region=region)
  PA[,sp] <- factor(PA[,sp], levels=c(0,1))
  names(PA)[names(PA)==sp] <- "PresAbs" # change name for consistency

  PAdata <- merge(PA, PAEnv, by="siteid")

  if(sf) {
    PAdata <- sf::st_as_sf(PAdata, coords = c("x", "y"),
                           crs = disdat::disCRS(region)) # subset the species
  }

  if(scale) {
    EnvNamesNoFactor <- names(PAdata)[!names(PAdata)%in%removenames & !sapply(PAdata, is.factor)]
    means <- apply(PAdata[,EnvNamesNoFactor, drop=TRUE], 2, mean)
    sds <- apply(PAdata[,EnvNamesNoFactor, drop=TRUE], 2, sd)
    PAdata[,EnvNamesNoFactor] <- scale(PAdata[,EnvNamesNoFactor, drop=TRUE])
    attr(PAdata, "envmeans") <- means
    attr(PAdata, "envsds") <- sds
  }

  PAdata
}
