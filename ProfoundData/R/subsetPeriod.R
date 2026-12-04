# @title A utitility funtion for formatData
#
# @description  A function that performs a subset on data based on a give period
# @param data dataframe, data to be subset
# @param period Date vector (from checkArgs()), either start or start and end; NA for an open start or end.
# @return dataframe
# @details Data without a date column are subset by year: every year that overlaps the period is kept (#61).
# @keywords ProfoundData
# @author Ramiro Silveyra Gonzalez
subsetPeriod <- function(data, period){
  if (length(period) == 1) period[2] <- NA
  if (!anyNA(period)) period <- sort(period)
  if ("date" %in% names(data)){
    time <- as.Date(data$date, format = "%Y-%m-%d")
  }else if ("year" %in% names(data)){
    time <- data$year
    period <- as.numeric(format(period, "%Y"))
  }else{
    warning("period is ignored: the data have no date or year column", call. = FALSE)
    return(data)
  }
  keep <- (is.na(period[1]) | time >= period[1]) & (is.na(period[2]) | time <= period[2])
  return(data[which(keep), , drop = FALSE])
}
