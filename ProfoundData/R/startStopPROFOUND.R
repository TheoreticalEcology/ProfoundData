# first, last, min, max and mean of the non-missing values of x, years of the first
# and last value and their number; NA and 0 if x has no values (fixes #69)
startStopRow <- function(x, year){
  year <- year[!is.na(x)]
  x <- x[!is.na(x)]
  if (length(x) == 0) return(c(rep(NA, 7), 0))
  c(x[1], x[length(x)], min(x), max(x), mean(x), year[1], year[length(year)], length(x))
}

startStopPROFOUND.YEARLY <- function(data){
  data$record_id <- NULL
  columnsNot <- c("site", "site_id")
  columnsYes <- colnames(data)[!colnames(data) %in% columnsNot]
  columnsYes <- columnsYes[!columnsYes %in% c("year")]
  colnamesCol <- c("site", "site_id",
                   "variable", "first", "last", "min", "max", "mean", "year_first", "year_last", "obs")
  collector <-as.data.frame(matrix(rep(NA, length(columnsYes) * length(colnamesCol)),
                                     nrow = length(columnsYes), ncol = length(colnamesCol),
                                     dimnames = list(columnsYes, colnamesCol)))
  collector$variable <- columnsYes
  collector$site <- unique(data$site)
  collector$site_id <- unique(data$site_id)

  for (j in 1:length(columnsYes)){
      collector[columnsYes[j], 4:ncol(collector) ] <- startStopRow(data[[columnsYes[j]]], data[["year"]])
  }

  rownames(collector) <- NULL
  return(collector)

}

startStopPROFOUND.ISIMIP <- function(data){
  data$record_id <- NULL
  columnsNot <- c("site", "site_id")
  colnamesCol <- c("site", "site_id", "forcingDataset", "forcingCondition",
                   "variable", "first", "last", "min", "max", "mean", "year_first", "year_last", "obs")

  if ("forcingDataset" %in% names(data)){
    if ("forcingCondition" %in% names(data)){
      forcingDataset <- unique(data$forcingDataset)
      forcingCondition <- unique(data$forcingCondition)
      collectorHolder <- vector("list", length = length(forcingDataset)*length(forcingCondition))
      index <- 0
      for (i in 1:length(forcingDataset)){
          for(j in 1:length(forcingCondition)){
            index <- index + 1
            columnsYes <- colnames(data)[!colnames(data) %in% columnsNot]
            columnsYes <- columnsYes[!columnsYes %in% c("year", "mo", "date", "day", "forcingDataset", "forcingCondition")]
            collector <-as.data.frame(matrix(rep(NA, length(columnsYes) * length(colnamesCol)),
                                             nrow = length(columnsYes), ncol = length(colnamesCol),
                                             dimnames = list(columnsYes, colnamesCol)))
            collector$variable <- columnsYes
            collector$site <- unique(data$site)
            collector$site_id <- unique(data$site_id)
            collector$forcingDataset <- forcingDataset[i]
            collector$forcingCondition <- forcingCondition[j]
            df <- data[data$forcingDataset == forcingDataset[i] & data$forcingCondition == forcingCondition[j], ]
            if (nrow(df) == 0) next # no data in the period (#78)
            df <- summarizePROFOUND.CLIMATE(df, by = "year")
            for (k in 1:length(columnsYes)){
              collector[columnsYes[k], 6:ncol(collector) ] <- startStopRow(df[[columnsYes[k]]], df[["year"]])
            }
            rownames(collector) <- NULL
            collectorHolder[[index]] <- collector
          }

      }
      # reduce thing
      collector <- as.data.frame(Reduce(f = function(...)rbind(...),x = collectorHolder))

    }else{
      forcingDataset <- unique(data$forcingDataset)
      collectorHolder <- vector("list", length = length(forcingDataset))
      index <- 0
      for (i in 1:length(forcingDataset)){
        index <- index + 1
        columnsYes <- colnames(data)[!colnames(data) %in% columnsNot]
        columnsYes <- columnsYes[!columnsYes %in% c("year",  "mo", "date", "day",  "forcingDataset", "forcingCondition")]
        collector <-as.data.frame(matrix(rep(NA, length(columnsYes) * length(colnamesCol)),
                                         nrow = length(columnsYes), ncol = length(colnamesCol),
                                         dimnames = list(columnsYes, colnamesCol)))
        collector$variable <- columnsYes
        collector$site <- unique(data$site)
        collector$site_id <- unique(data$site_id)
        collector$forcingDataset <- forcingDataset[i]
        collector$forcingCondition <- NULL
        df <- data[data$forcingDataset == forcingDataset[i], ]
        df <- summarizePROFOUND.CLIMATE(df, by = "year")
        for (k in 1:length(columnsYes)){
          collector[columnsYes[k], 5:ncol(collector) ] <- startStopRow(df[[columnsYes[k]]], df[["year"]])
        }
        rownames(collector) <- NULL
        collectorHolder[[index]] <- collector
      }

      #reduce bit
      collector <- as.data.frame(Reduce(f = function(...)rbind(...),x = collectorHolder))
    }
  }else{
    stop("You might have found a bug! Please report it", call. = FALSE)
  }
  return(collector)
}





startStopPROFOUND.STAND <- function(data){
  data$record_id <- NULL
  columnsNot <- c("site", "site_id", "species", "species_id")
  columnsYes <- colnames(data)[!colnames(data) %in% columnsNot]
  columnsYes <- columnsYes[!columnsYes %in% c("year")]
  species <- unique(data$species)
  species_id <- unique(data$species_id)
  site <- unique(data$site)
  site_id <- unique(data$site_id)
  all <- vector("list", length(species))
  for (i in 1:length(species)){
    dummy <- data[data$species == species[i],]
    colnamesCol <- c("site", "site_id", "species", "species_id", "variable",
                     "first", "last","min", "max", "mean", "year_first", "year_last", "obs")
    collector <-as.data.frame(matrix(rep(NA, length(columnsYes) * length(colnamesCol)),
                           nrow = length(columnsYes), ncol = length(colnamesCol),
                           dimnames = list(columnsYes, colnamesCol)))
    collector$species <- species[i]
    collector$species_id <- species_id[i]
    collector$variable <- columnsYes
    collector$site <- site
    collector$site_id <- site_id

    for (j in 1:length(columnsYes)){
      collector[columnsYes[j], 6:ncol(collector) ] <- startStopRow(dummy[[columnsYes[j]]], dummy[["year"]])
    }
    all[[i]] <- collector
  }
  all <-  Reduce(function(...) rbind(...), all)
  rownames(all) <- NULL
  return(all)
}
