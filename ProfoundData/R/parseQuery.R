# @title A function to parse query data from a DB
#
# @description This function parses a query to the DB and checks if the query is valid
# @param site a character string providing the name of the site
# @param dataset a character string providing the name one of the available datasets
# @return tmp a object containing only needed parameters for executing the query
# @author Ramiro Silveyra Gonzalez
parseQuery <- function(dataset, site, forcingDataset = NULL,
                       forcingCondition = NULL, species = NULL, variables = NULL, period = NULL,
                       aggregated = NULL, FUN = mean, automaticPanels = FALSE, quality = NULL ,
                       decreasing = NULL, collapse = TRUE){

  period <- checkArgs(dataset, site, period)
  if (!is.null(quality) && (!is.numeric(quality) || length(quality) != 1 || is.na(quality)))
    stop("'quality' must be a single number.", call. = FALSE)
  if (!is.null(decreasing) && (!is.logical(decreasing) || length(decreasing) != 1 || is.na(decreasing)))
    stop("'decreasing' must be TRUE or FALSE.", call. = FALSE)
  message("Parsing query")
  # Clean up the dataset and the dataset options
  dataset <- cleanDataset(dataset)
  # flags of CLIMATE_LOCAL increase with quality, those of the other datasets decrease
  if (is.null(decreasing)) decreasing <- dataset != "CLIMATE_LOCAL"
  options <- list(forcingDataset = forcingDataset, forcingCondition = forcingCondition, species = species)
  for (o in names(options)) {
    if (!is.null(options[[o]]) && (!is.character(options[[o]]) || length(options[[o]]) != 1 || is.na(options[[o]])))
      stop("'", o, "' must be a single character string.", call. = FALSE)
  }
  if(!is.null(forcingDataset)) dataset <- paste(dataset, gsub("[ +-]", "", forcingDataset), sep = "_")
  if(!is.null(forcingCondition)) dataset <- paste(dataset, gsub("[ +-]", "", forcingCondition), sep = "_")
  if(dataset == "TREE" || dataset == "STAND"){
    if(!is.null(species)){
      species <- gsub("-", "",  species)
      species <- gsub("+", "", species, fixed = TRUE)
      species <- getTreeSpecies(species)
      dataset <- paste(dataset, species, sep = "_")
    }
  }else if (!is.null(species)){
    warning("species is ignored for ", dataset, call. = FALSE) # #61
  }
  message("Checking dataset")
  # create the item.dataset
  tmp <- list( dataset = dataset, site = site,
               variables = variables,
               period = period,
               aggregated = aggregated, FUN = FUN, automaticPanels = automaticPanels,
               quality = quality , decreasing = decreasing, collapse = collapse,
               aggregated = aggregated, FUN = FUN,
               item = NULL,variablesChecked = NULL, query = NULL, data = NULL,
               dropVariables = TRUE )

  if(is.null(tmp[["variables"]])) tmp[["dropVariables"]] <- FALSE
  dataset <- getDatasets(tmp[["dataset"]])
  if (!dataset) stop("Invalid dataset. Please use browseData(\"DATASETS\") to see the available datasets", call. = FALSE)
  if (tmp[["dataset"]] == "VERSION" || grepl("METADATA", tmp[["dataset"]]) || tmp[["dataset"]] == "POLICY" || tmp[["dataset"]] == "SOURCE" ){
    stop(paste("Use browseData for accessing", tmp[["dataset"]]), call. = FALSE)
  }
  message("Checking site")
  if(is.null(tmp[["site"]])){
    if (tmp[["dataset"]] == "SITES" || tmp[["dataset"]] == "SITEDESCRIPTION" ){
      tmp[["item"]] <- paste( "SELECT * FROM", tmp[["dataset"]] ,sep = " ")
    }else{
      stop("Please provide a site name", call. = FALSE)
    }
  }else if(!is.null(tmp[["site"]])){
    tmp[["site"]] <- getsites(tmp[["site"]])
    if (!tmp[["site"]])stop("Invalid site. Please use browseData(\"SITES\") to see the available sites", call. = FALSE)
    message("Checking variables")
  #  cat(tmp[["dataset"]]); cat(tmp[["variables"]])
    tmp[["variablesChecked"]] <- parseVariables(tmp[["dataset"]], tmp[["variables"]])
    # Here code for CO2 and SITES. Based on version do something or the other.
    # Check data availability
    message("Checking the availability")
    available <- checkAvailable(dataset = tmp[["dataset"]], site=tmp[["site"]])
    if (!available){
      if (tmp$dataset == "CO2_ISIMIP"){
        # Chekc if sites are there
        if(!is.null(site)){
          site <- getsites(site)
          if (!site){stop("Invalid site. Please use browseData(\"SITES\") to see the available sites", call. = FALSE)}
        }
        tmp[["item"]] <- paste( "SELECT * FROM", tmp[["dataset"]],sep = " ")
        tmp[["site"]]<- 99
      }else if (!tmp[["dataset"]] == "SITES" ){
        stop("The dataset is not available for the site. Please use browseData() to check data availability", call. = FALSE)
      }
    }
    tmp[["item"]] <- paste( "SELECT * FROM", paste(tmp[["dataset"]], tmp[["site"]], sep = "_") ,sep = " ")
  }
  # return the tmp object
  return(tmp)
}




