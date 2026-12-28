#' @title A function to summarize data from the database
#'
#' @description  This function allows to summarize datasets for a site
#' from the PROFOUND database.
#' @param site a character string providing the name of a site.
#' @param location deprecated argument. Please use site instead.
#' @param dataset a character string providing the name of a climatic dataset
#' (CLIMATE_LOCAL, CLIMATE_ISIMIP, ...), TREE, FLUX, or STAND (only with mode = "overview").
#' @param by a character string indicating how to summarize the data with mode = "data": "year"
#' (default) or "total" (mean annual value over the complete years in the data or period). For FLUX, "day" is
#' also possible; for TREE, only "year". Other values give an error. Ignored with mode = "overview".
#' For ISIMIP data with more than one forcing dataset or more than one forcing condition, the summary is
#' always by = "total", one row per forcing dataset and forcing condition.
#' @param forcingDataset a character string providing the name of a forcingDataset.
#' Only relevant for ISIMIP datasets.
#' @param forcingCondition a character string providing the name of a forcingCondition.
#' Only relevant for ISIMIP datasets.
#' @inheritParams getData
#' @param mode a character string indicating whether to display the data summary (data) or an overview (overview).
#' @return a data frame with the summary values
#' @keywords ProfoundData
#' @note To report errors in the package or the data, please use the issue tracker
#' in the GitHub repository of ProfoundData \url{https://github.com/TheoreticalEcology/ProfoundData}
#' @section Summary values: Summary is calculated by year
#' \itemize{
#'   \item Climatic datasets
#'   \itemize{
#'    \item  p_mm and rad_Jcm2 are total yearly values
#'    \item  tmax_degC,  tmean_degC, tmin_degC, relhum_percent, airpress_hPa  and wind_ms are mean yearly values
#'    }
#'   \item FLUX dataset
#'    \itemize{
#'    \item the Ref variables (nee, reco, gpp) are summed per day in gC/m2 (by = "day") or per year in tC/ha (by = "year"; by = "total" gives the mean over the complete years)
#'    \item the standard errors (Se) and joint uncertainties (Jointunc) are not summarized, because their sum over time is not the uncertainty of the sum; they are available from \code{\link{getData}}
#'    }
#'   \item TREE dataset
#'    \itemize{
#'    \item density_treeha is the number of tree per ha
#'    \item dbhArith_cm is the arithmetic mean diameter
#'    \item dbhBA_cm is the average diameter weighted by basal area calculated as dbhBA = (ba1*dbh1 + ba2*dbh2 + ... + bak*dbhk) / (ba1 + ba2+ ... + bak), where bai and dbhi are the basal area and dbh, respectively, of the tree i, and  i = 1, 2, . . , k
#'    \item dbhDQ_cm is the mean squared diameter or quadratic mean diameter calculated as dbhDQ = sqrt( (dbh1^2 + dbh2^2+ ... + dbhk^2) / N),  where dbhi is the diameter at breast height of tree i,   i = 1, 2, . . , k, N is the total number of trees, and sqrt is the square root
#'    \item heightArith_m is the arithmetic mean height
#'    \item heightBA_m is the average height weighted by basal area or Loreys height calculated as heightBA = (ba1*h1 + ba2*h2 + ... + bak*hk) / (ba1 + ba2+ ... + bak), where bai and hi are the basal area and height, respectively, of the tree i, and  i = 1, 2, . . , k
#'    \item ba_m2ha is the basal area per hectare
#'    }
#' }
#' @details Data are summarized by years (FLUX also by days). A year counts only if all its days are in the data
#' (and in \code{period}), and a FLUX day only with all 48 half-hourly values; values of other years or days are NA,
#' and a message names them. Within a year or day, a missing value gives NA.
#' With by = "total", the values are the mean annual values over the complete years, and the column year gives
#' the range of these years (of all years if none is complete).
#' Without any data in \code{period}, the function gives a warning and stops with an error; ISIMIP forcings without data in \code{period} are left out.
#'
#' @export
#' @example inst/examples/summarizeDataHelp.R
summarizeData <- function(dataset, site, location=NULL, forcingDataset = NULL,
                          forcingCondition = NULL,  by = "year",  period = NULL,
                          mode = "data"){
  if (length(by) != 1 || !by %in% c("year", "total", "day" )) stop("Invalid by value")

  if (!mode %in% c("data", "overview" )) stop("Invalid mode value")

  if (!is.null(location)) {
    warning("Argument location is deprecated.\nPlease use site instead.",
            call. = FALSE)
    site <- location
  }

  checkArgs(dataset, site)
  dataset <- cleanDataset(dataset)


  tmp <- parseQuery(dataset=dataset, site=site, forcingDataset = forcingDataset,
                        forcingCondition = forcingCondition,collapse = TRUE, period = period)
  # get Data
  if (tmp[["dataset"]] == "SITES")  stop("Can't summarize SITES")
  if (mode == "data" && (tmp[["dataset"]] %in% c("CLIMATE_LOCAL", "TREE", "FLUX") || grepl("CLIMATE_ISIMIP", tmp[["dataset"]]))){
    allowedBy <- if (tmp[["dataset"]] == "FLUX") c("year", "total", "day") else if (tmp[["dataset"]] == "TREE") "year" else c("year", "total")
    if (!by %in% allowedBy) stop(paste0("by = \"", by, "\" is not available for ", dataset,
                                        ". Possible values: ", paste(allowedBy, collapse = ", ")), call. = FALSE)
  }
  tmp <- try(fetchQuery(tmp), FALSE)
  if ('try-error' %in% class(tmp))    stop("Could not fetch the query")
  data <- formatData(tmp)
  if (nrow(data) == 0) stop("No data to summarize", call. = FALSE) # fixes #78 (rows of NA or an unrelated error)

  if (mode == "data"){
    if (tmp[["dataset"]] == "CLIMATE_LOCAL"){
      data <- summarizePROFOUND.CLIMATE(data, by = by)
    }else if(grepl("CLIMATE_ISIMIP", tmp[["dataset"]])){
      data <- summarizePROFOUND.ISIMIP(data, by = by)
    }else if(tmp[["dataset"]] == "TREE"){
      data <- summarizePROFOUND.TREE(data)
    }else if(tmp[["dataset"]] == "FLUX"){
      data <- summarizePROFOUND.FLUX(data, by = by)
    }else{
      stop("Can't summarize the dataset")
    }
  }else if (mode == "overview"){
    if(tmp[["dataset"]] == "STAND"){
      data <- startStopPROFOUND.STAND(data)
    }else if(tmp[["dataset"]] == "TREE"){
      data <- summarizePROFOUND.TREE(data)
      data <- startStopPROFOUND.STAND(data)
      }else if(tmp[["dataset"]] == "FLUX"){
      data <- summarizePROFOUND.FLUX(data, by = "year")
      data <- startStopPROFOUND.YEARLY(data)
    }else if (tmp[["dataset"]] == "CLIMATE_LOCAL"){
      data <- summarizePROFOUND.CLIMATE(data, by = "year")
      data <- startStopPROFOUND.YEARLY(data)
    }else if (grepl("CLIMATE_ISIMIP", tmp[["dataset"]])){
      data <- startStopPROFOUND.ISIMIP(data)
    }else{
      stop("Can't summarize the dataset")
    }
  }else{
    stop("Wrong model value")
  }
  return(data)
}


