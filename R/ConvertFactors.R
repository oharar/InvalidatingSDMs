#' Internal function to convert covariates to factors
#'
#' @param dat Data frame to be conveted
#' @param region region data is from
#' @returns   A data frame like dat, but with factors and some levels merged
#'    EnvNames (vector of environmental names), species (name of species)
#'  @details
#'  For CAN, ontveg is converted to a factor
#'
#'  For NSW, vegsys is converted to a factor, and level 8 (pine forest) is converted
#'  to dry open forest, to avoid errors. Pine forest is "exotic" but also rare.
#'  For some species it isn't in the PA data.
#'
#'  For NZ, age and toxicats are converted to a factor, and classes 2 and 3 of
#'  toxicats are merged (both classes are rare, and class 3 is undocumented)
#'
#'  For SWI, calc is converted to a factor
#' @examples
#' \dontrun{ConvertFactors(data, "NSW")}
#'

ConvertFactors <- function(dat, region) {
  if(region=="CAN") dat$ontveg <- factor(dat$ontveg)
  if(region=="NSW") {
    # convert pine forest to dry open forest, to avoid errors
    # Pine forest is "exotic" but also rare. For some species it isn't in the PA data
    # because of course a standardised data set should have these annoying problems
    dat$vegsys[dat$vegsys==8] <- 3
    dat$vegsys <- factor(dat$vegsys, levels=1:9)
  }
  if(region=="NZ") {
    dat$age <- factor(dat$age)
    # Classes 2 & 3 are both rare, and according to the documentation, class 3 does not exist.
    dat$toxicats[dat$toxicats==3] <- 2
    dat$toxicats <- factor(dat$toxicats)
  }
  if(region=="SWI") dat$calc <- factor(dat$calc)
  dat
}
