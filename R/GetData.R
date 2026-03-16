
#' Get PO & PA data from disdat, and scale covariates
#'
#' @param sp species name (must be valid in disdat)
#' @param removenames vector of variable names to remove from list of environmental variables. Default: c("siteid", "spid", "x", "y", "occ", "group", "geometry"),
#' @param scale Logical, should the numerical covaraicne be scaled? Defaults to TRUE
#' @param otherSpBG Should other species be used as background points? Defaults to FALSE
#' @param ... Other arguments passed in: not used
#' @returns   A list with PO (presence only data), PA (presence absence data),
#'    EnvNames (vector of environmental names), species (name of species)
#' @examples
#' \dontrun{GetData("can02")}
#'

GetData <- function(sp, removenames=c("siteid", "spid", "x", "y", "occ", "group"),
                    scale=TRUE, otherSpBG = FALSE, ...) {
  region <- toupper(gsub("[0-9]*", "", sp))

  # Get presence-only data
  POdata <- GetPOdata(sp=sp, otherSpBG=otherSpBG, scale=scale)
  EnvNames <- names(POdata)[!names(POdata)%in%removenames]

  # Get PA data and centre
  PAdata <- GetPAdata(sp=sp, scale=FALSE)
  PAdata$PresAbsNum <- as.numeric(as.character(PAdata$PresAbs)) # convert PA to numeric from logical

  # better to pass these into GetPAdata()?
  if(!is.null(attr(POdata, "envmeans"))) {
    PAdata[,names(attr(POdata, "envmeans"))] <- sweep(PAdata[,names(attr(POdata, "envmeans"))],
                                                      2, attr(POdata, "envmeans"), "-")
    PAdata[,names(attr(POdata, "envsds"))] <- sweep(PAdata[,names(attr(POdata, "envsds"))],
                                                    2, attr(POdata, "envsds"), "/")
  }
  res <- list(
    PO = POdata,
    PA = PAdata,
    EnvNames = EnvNames,
    species = sp
  )
  res
}

