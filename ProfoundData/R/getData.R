#' @title A function to extract data
#'
#' @description  A function to extract datasets for a site
#' from the PROFOUND database.
#' @param dataset a character string providing the name of a dataset.
#' @param site a character string providing the name of a site.
#' @param location deprecated argument. Please use site instead.
#' @param forcingDataset a character string providing the name of a forcingDataset.
#' Only relevant for ISIMIP datasets.
#' @param forcingCondition a character string providing the name of a forcingCondition.
#' Only relevant for ISIMIP datasets. Without forcingDataset, the data of all forcing datasets with this condition are used.
#' @param species a character string providing the species name or species id.
#' @param variables  a character array holding the variables to be returned. Default  is all variables.
#' @param quality a number indicating the quality threshold to be used. Default is none. See Details in \code{\link{getData}}.
#' @param decreasing a boolean indicating whether the quality threshold should be applied up- or downwards. The default (NULL) uses the direction of the dataset's flags: FALSE for CLIMATE_LOCAL, TRUE otherwise (see Details).
#' @param period a character vector with the start, or the start and end, of the subset in the format
#'  "YYYY-MM-DD", e.g. c("2000-01-01", "2005-12-31"). Use NA for an open start or end, e.g. c(NA, "2005-12-31").
#'  Datasets with yearly values (TREE, STAND, NDEPOSITION, CO2_ISIMIP) are subset by year: every year that
#'  overlaps the period is kept. SOIL has no time dimension; period is ignored with a warning.
#' @param collapse a boolean indicating whether the returned data should be a
#' single data frame (TRUE) or a list of data frames (FALSE). Relevant when downloading SOIL and ISIMIP datasets.
#' @return a data frame or a list of data frames, depending on collapse.
#' @keywords ProfoundData
#' @import zoo
#' @details When using quality, please be aware that the threshold value is included
#' in the returned data. Thresholding works by removing data values that are greater
#'  (decreasing = TRUE) or smaller (decreasing = FALSE) than the given value.
#'  The quality parameter is only relevant for datasets that have quality flags. These are
#' ATMOSPHERICHEATCONDUCTION, SOILTS, FLUX (only neeCutRef and neeVutRef), METEOROLOGICAL, MODIS
#' (refl_qc applies to the seven bands reflB01 to reflB07) and CLIMATE_LOCAL (only at the sites
#' bily_kriz, collelongo, hyytiala, le_bray and soro); other datasets give a warning.
#' The flags point in different directions: in CLIMATE_LOCAL, a flag is the fraction (0 to 1) of measured
#' or well gap-filled half-hourly values, so higher is better (decreasing = FALSE); in the other
#' datasets, 0 is the best class (e.g. 0 = measured, 1 = good quality gap-filling; decreasing = TRUE).
#' By default, decreasing is set to this direction.
#' Requested variables without values, and variables that quality filtering leaves without values, are dropped with a warning. Please
#' check the metadata of each dataset before using this parameter.
#'
#' In the half-hourly datasets (FLUX, METEOROLOGICAL, SOILTS, ATMOSPHERICHEATCONDUCTION), timestampStart and
#' timestampEnd are codes of the form YYYYMMDDhhmm (class integer64), e.g. 200507010030 for 2005-07-01 00:30.
#' Differences of these codes are not durations, and their means are not valid times. For calculations, convert
#' the column date, which holds the start of the half hour as a character string, e.g.
#' as.POSIXct(data$date, tz = "UTC"). Here, UTC only avoids shifts by daylight saving time in the conversion;
#' it is not the time zone of the data.
#' @note To report errors in the package or the data, please use the issue tracker
#' in the GitHub repository of ProfoundData \url{https://github.com/TheoreticalEcology/ProfoundData}
#' @export
#' @example /inst/examples/getDataHelp.R
getData <- function(dataset, site = NULL, location = NULL, forcingDataset = NULL,
                    forcingCondition = NULL, species = NULL, variables = NULL,
                    period = NULL, collapse = TRUE,
                    quality = NULL,  decreasing = NULL){
  if (!is.null(location)) {
    warning("Argument location is deprecated.\nPlease use site instead.",
            call. = FALSE)
    site <- location
  }
  # parse and test the query
  tmp <- parseQuery(dataset =dataset, site = site,  forcingDataset = forcingDataset,
                        forcingCondition = forcingCondition, species = species,
                        variables = variables, period = period, collapse = collapse,
                        quality = quality , decreasing = decreasing)
  message(paste("Reading data from" , tmp[["dataset"]], "for the site", site,  sep = " "))
  tmp <- try(fetchQuery(tmp), FALSE)
  if ('try-error' %in% class(tmp)){
    stop("Could not fetch the query")
  }
  data <- formatData(tmp)
  return(data)
}











