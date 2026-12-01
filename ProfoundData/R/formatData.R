# @title A function to format data downloaded from a DB
#
# @description  A function to format data downloaded from the ProfoundData database
# @param tmp a query object returned by the parseQuery function
# @param quality a boolean indicating whether the returned data will have with quality flag 0 and 1.
# @param collapse a boolean indicating whether the returned data should be a
# single dataframe (TRUE) or list of dataframes. Only needed for ISIMIP dataframe.
# @return a dataframe or list of dataframes
# @keywords ProfoundData
# @author Ramiro Silveyra Gonzalez
formatData <- function(tmp){
  message(paste("Formatting data of ", tmp[["dataset"]], sep = ""))
  # Columns of final output
  # Replace -9999 by NA
  if (!tmp[["dataset"]]== "SITES" ){
    tmp[["query"]][ tmp[["query"]] == -9999] <- NA
  #  tmp[["query"]] <- tmp[["query"]][,colSums(is.na(tmp[["query"]]))<nrow(tmp[["query"]])]
    #cat(tmp[["variables"]])
    #  if(!is.null(tmp[["variables"]]))
    if(tmp[["dropVariables"]])    tmp[["query"]] <- dropVariables(tmp[["query"]], tmp[["variablesChecked"]], tmp[["dataset"]])
    # for all datasets, so that datasets without flags give a warning (#60)
    if (!is.null(tmp[["quality"]]) && inherits(tmp[["query"]], "data.frame"))
      tmp[["query"]] <- checkQuality(rawdata = tmp[["query"]], variables = tmp[["variablesChecked"]],
                                     dataset = tmp[["dataset"]], value = tmp[["quality"]], tmp[["decreasing"]])
    if (grepl("CLIMATE_ISIMIP2B", tmp[["dataset"]])  || grepl( "CLIMATE_ISIMIPFT", tmp[["dataset"]])){
      data <- formatPROFOUND.ISIMIPDatasetConditions(tmp)
    }else if (grepl("CLIMATE_ISIMIP2A", tmp[["dataset"]])){
      data <- formatPROFOUND.ISIMIPDataset(tmp)
    }else if (grepl("CO2_ISIMIP", tmp[["dataset"]]) || grepl("NDEPOSITION_ISIMIP2B", tmp[["dataset"]]) ){
      data <- formatPROFOUND.ISIMIPConditions(tmp)
    }else if (tmp[["dataset"]]== "FLUX" || tmp[["dataset"]]== "ATMOSPHERICHEATCONDUCTION" || tmp[["dataset"]]== "SOILTS" || tmp[["dataset"]]== "FLUXNET" || tmp[["dataset"]]== "METEOROLOGICAL"){
      data <- formatPROFOUND.FLUXNET(tmp)
    }else if (grepl("MODIS", tmp[["dataset"]])){
      data <- formatPROFOUND.MODIS(tmp)
    }else if (tmp[["dataset"]]== "SOIL"){
      if (!is.null(tmp[["period"]])) warning("period is ignored for SOIL", call. = FALSE)
      data <- formatPROFOUND.SOIL(tmp)
    }else if (tmp[["dataset"]]== "CLIMATE_LOCAL"){
      data <- formatPROFOUND.CLIMATELOCAL(tmp)
    }else{
      if(!inherits(tmp[["query"]], "data.frame")) stop(paste("Error when querying:", tmp[["item"]]), call. = FALSE)
      if (!is.null(tmp[["period"]])) tmp[["query"]] <- subsetPeriod(tmp[["query"]], tmp[["period"]]) # TREE, STAND, NDEPOSITION_EMEP (#61)
      tmp[["query"]] <- tmp[["query"]][,colSums(is.na(tmp[["query"]]))<nrow(tmp[["query"]])]
      data <- tmp[["query"]]
    }
  }else if (tmp[["dataset"]]== "SITES" ){
    if(!inherits(tmp[["query"]], "data.frame")) stop(paste("Error when querying:", tmp[["item"]]), call. = FALSE)
    data <- tmp[["query"]]
  }
  nRows <- function(x) if (is.data.frame(x)) nrow(x) else sum(vapply(x, nRows, 0)) # data frame or (nested) list of them
  if (!is.null(tmp[["period"]]) && nRows(data) == 0) warning("No data in the requested period", call. = FALSE) # #61
  # variables without any value (e.g. after quality filtering) are dropped above; say so for requested variables and with quality (#60)
  if ((tmp[["dropVariables"]] || !is.null(tmp[["quality"]])) && is.data.frame(data) && nrow(data) > 0){
    empty <- setdiff(tmp[["variablesChecked"]], colnames(data))
    if (length(empty) > 0) warning("No values for ", paste(empty, collapse = ", "), " in the selected data",
                                   if (!is.null(tmp[["quality"]]) && tmp[["dataset"]] == "CLIMATE_LOCAL" && isTRUE(tmp[["decreasing"]])) " (the quality flags of CLIMATE_LOCAL increase with quality, see decreasing)",
                                   call. = FALSE)
  }
  return(data)
}





