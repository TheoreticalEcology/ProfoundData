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
  where <- NULL
  forcing <- lapply(options[c("forcingDataset", "forcingCondition")], gsub, pattern = "[ +-]", replacement = "")
  if (length(unlist(forcing)) > 0){
    table <- paste(c(dataset, unlist(forcing)), collapse = "_")
    if (!getDatasets(table) && getDatasets(dataset)){
      checkForcing(dataset, forcing)
      # there are no tables for a forcing condition of all forcing datasets, fixes #80
      if (is.null(forcingDataset)) where <- paste0("WHERE forcingCondition = '", forcing$forcingCondition, "'")
    }
    if (is.null(where)) dataset <- table
  }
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
  if (tmp[["dataset"]] == "VERSION" || grepl("METADATA", tmp[["dataset"]]) || tmp[["dataset"]] %in% c("POLICY", "SOURCE", "TREESPECIES")){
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
    tmp[["item"]] <- paste( "SELECT * FROM", paste(tmp[["dataset"]], tmp[["site"]], sep = "_"), where, sep = " ")
  }
  # return the tmp object
  return(tmp)
}

# Stops if a forcing dataset or condition does not exist for the dataset, and lists the available ones (#80).
# They are part of the table names, e.g. CLIMATE_ISIMIP2B_GFDLESM2M_rcp2p6.
# forcing: list with the elements forcingDataset and forcingCondition (empty if not given)
checkForcing <- function(dataset, forcing){
  tables <- getDatasets()
  values <- unique(unlist(strsplit(substring(tables[startsWith(tables, paste0(dataset, "_"))], nchar(dataset) + 2), "_")))
  isCondition <- grepl("^(historical|piControl|rcp)", values) # add new conditions of later database versions here
  available <- list(forcingDataset = values[!isCondition], forcingCondition = values[isCondition])
  if (!grepl("ISIMIP", dataset)) available <- NULL # e.g. TREE_fasy
  for (o in names(forcing)){
    if (all(forcing[[o]] %in% available[[o]])) next
    if (length(available[[o]]) == 0) stop("'", o, "' cannot be used with ", dataset, call. = FALSE)
    stop("Invalid ", o, " '", forcing[[o]], "'. Available for ", dataset, ": ", paste(available[[o]], collapse = ", "), call. = FALSE)
  }
}
