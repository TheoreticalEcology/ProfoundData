# @title A check availability function used by browseData and parseQuery
# @description  A fucntion to check availability of a dataset for a site.
# It is used by browseData and parseQuery
# @param dataset a character string providing the name of the dataset
# @param site a character string providing the name of the site
# @return a numeric boolean
checkAvailable <- function(dataset, site){
  tmp <-0
  dataset_site <- paste(dataset, site, sep="_")
  if(getDatasets(dataset_site)){
    tmp <- 1
  }
  return(tmp)
}

# Availability (1 or 0) of the datasets for each site, as in the view OVERVIEW_EXTENDED, which takes minutes to
# read (#80): a dataset is available for a site if the table <dataset>_<site_id> exists.
# dataset: one dataset (also one that is not in the view, e.g. TREE_fasy); default are all datasets of the view
getOverview <- function(dataset = NULL){
  sites <- getsites()
  overview <- sites[sites$site_id != 99, c("site_id", "site")] # 99 = global, not a site
  tables <- dbCall(RSQLite::dbListTables)
  if (is.null(dataset)) dataset <- setdiff(dbCall(RSQLite::dbListFields, "OVERVIEW_EXTENDED"), names(overview))
  for (d in dataset){
    prefix <- if (d == "FLUXNET") "FLUX" else d # FLUXNET has no tables of its own
    overview[[d]] <- as.integer(paste(prefix, overview$site_id, sep = "_") %in% tables)
  }
  return(overview)
}
