# User test of ProfoundData with a local copy of the PROFOUND database.
#
# Calls all exported functions as a user would, including typical mistakes,
# and records for each call whether it behaved as expected. See README.md.
#
# Usage (from this folder):  Rscript userTest.R [section ...]
#   sections: setup datasets arguments summaries netcdf plausibility report
#   default: all sections except "report" (reportDB() takes 10 to 25 min)
# Environment variables:
#   PROFOUND_DB   path to ProfoundData.sqlite (required)
#   PROFOUND_LIB  library that contains the package version to test (optional)
# Output (in ./output): userTest_results.csv, plots p*.png, netCDF files in nc/

db <- Sys.getenv("PROFOUND_DB")
if (!file.exists(db)) stop("Set PROFOUND_DB to the path of ProfoundData.sqlite")
if (nzchar(Sys.getenv("PROFOUND_LIB"))) .libPaths(c(Sys.getenv("PROFOUND_LIB"), .libPaths()))
suppressPackageStartupMessages(library(ProfoundData))
out <- "output"
dir.create(out, showWarnings = FALSE)
sections <- commandArgs(TRUE)
if (!length(sections)) sections <- c("setup", "datasets", "arguments", "summaries", "netcdf", "plausibility")
cat("ProfoundData", as.character(packageVersion("ProfoundData")), "|", R.version.string, "| database",
    db, "\n")

results <- data.frame(section = character(), call = character(), expected = character(),
                      observed = character(), verdict = character(), seconds = numeric())
section <- ""

# chk(expr, expect) runs expr and records the outcome. expect: "ok" (no error),
# "error" (must stop) or "detect" (must stop, warn, or give a message starting
# with "error", as writeSim2netCDF() does).
chk <- function(expr, expect = "ok", show = TRUE) {
  call <- paste(deparse(substitute(expr), width.cutoff = 500), collapse = " ")
  warns <- character(); errMsgs <- character(); val <- NULL; t0 <- Sys.time()
  err <- tryCatch(withCallingHandlers({ val <- expr; NULL },
           warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") },
           message = function(m) {
             if (grepl("^error", conditionMessage(m), ignore.case = TRUE)) errMsgs <<- c(errMsgs, trimws(conditionMessage(m)))
             invokeRestart("muffleMessage")
           }),
         error = function(e) conditionMessage(e))
  obs <- if (!is.null(err)) paste("ERROR:", err) else if (length(c(warns, errMsgs))) paste("WARN:", paste(unique(c(warns, errMsgs)), collapse = " | ")) else "ok"
  pass <- switch(expect, ok = is.null(err), error = !is.null(err), detect = !is.null(err) || length(c(warns, errMsgs)) > 0)
  sec <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  results[nrow(results) + 1, ] <<- list(section, call, expect, gsub("\n", " ", obs), if (pass) "PASS" else "FAIL", sec)
  cat("\n### ", call, "\n   expect:", expect, " | observed:", obs, " | ", if (pass) "PASS" else "FAIL", " | sec:", sec, "\n")
  if (show && is.null(err) && !is.null(val)) {
    if (is.data.frame(val)) cat("   dim:", dim(val), "\n   cols:", paste(head(names(val), 25), collapse = ", "), if (ncol(val) > 25) "...", "\n")
    else if (is.list(val)) cat("   list of", length(val), ":", paste(head(names(val), 8), collapse = ", "), "\n")
    else cat("   value:", head(format(val), 10), "\n")
  }
  invisible(val)
}
start <- function(name) {
  if (!name %in% sections) return(FALSE)
  section <<- name
  cat("\n\n================ section", name, "================\n")
  if (name != "setup") setDB(db)
  TRUE
}
# min, max and number of NAs of the numeric columns
rng <- function(d) {
  if (!is.data.frame(d)) return(invisible())
  num <- d[sapply(d, is.numeric)]
  num <- num[!names(num) %in% c("record_id", "site_id", "species_id", "table_id")]
  if (ncol(num)) print(t(sapply(num, function(x) c(min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE), nNA = sum(is.na(x))))), digits = 4)
}
pr <- function(d, n = 6) if (is.data.frame(d)) print(head(d, n), digits = 4)

## ---- setup: database registration and browseData ----
if (start("setup")) {
  chk(getData("CLIMATE_LOCAL", site = "soro"), "error")   # no database registered yet
  chk(browseData(), "error")
  chk(getDB(), "detect")
  chk(setDB(file.path(tempdir(), "nonexistent", "ProfoundData.sqlite")), "error")
  chk(setDB(dirname(db)), "error")
  txt <- tempfile(fileext = ".txt"); writeLines("not a database", txt)
  chk(setDB(txt), "error")
  chk(setDB(db))
  chk(getDB())
  chk(browseData())
  chk(browseData(collapse = FALSE))
  chk(browseData(dataset = "DATASETS"))
  chk(browseData(dataset = "DATASETS", variables = TRUE))
  chk(browseData(dataset = "CLIMATE_LOCAL", variables = TRUE))
  chk(browseData(dataset = "FLUX", variables = TRUE))
  chk(browseData(dataset = "TREE", variables = TRUE))
  chk(browseData(dataset = "CLIMATE_LOCAL"))
  chk(browseData(dataset = "SITES"))
  chk(browseData(site = "le_bray"))
  chk(browseData(site = "hyytiala", dataset = "FLUX"))
  chk(browseData(site = "solling_beech", dataset = "FLUX"))
  chk(browseData(dataset = "VERSION"))
  chk(browseData(dataset = "TREESPECIES"))
  chk(browseData(dataset = "METADATA_CLIMATE_LOCAL"))
  pr(chk(browseData(dataset = "METADATA_TREE", site = "solling_spruce")), 3)
  chk(browseData(dataset = "METADATA_FLUX", site = "hyytiala"))
  chk(browseData(dataset = "METADATA_FLUX", site = "solling_beech"), "error")
  chk(browseData(dataset = "SOURCE"))
  print(chk(browseData(dataset = "SOURCE", site = "solling_spruce")))
  chk(browseData(dataset = "SOURCE", site = "hyytiala"))
  chk(browseData(dataset = "POLICY"))
  str(chk(browseData(dataset = "POLICY", site = "solling_spruce")))
  chk(browseData(dataset = "POLICY", site = "hyytiala"))
  # mistakes
  chk(browseData(dataset = "SITEDESCRIPTION"), "error")
  chk(browseData(site = "Hyytiala"), "error")
  chk(browseData(site = "hyytiala", dataset = "CLIMATE_LOCL"), "error")
  chk(browseData(dataset = "CLIMATE_LOCL"), "error")
  chk(browseData(dataset = "climate_local"), "error")
  chk(browseData(dataset = "FLUXNET"), "detect")
  chk(browseData(site = 12))
  chk(browseData(site = "12"))
  chk(browseData(dataset = "DATASETS", site = "soro"), "detect")
  chk(browseData(location = "soro"), "detect")
}

## ---- datasets: getData for every dataset at hyytiala (with FLUX) and solling_beech (without) ----
if (start("datasets")) {
  for (site in c("hyytiala", "solling_beech")) {
    cat("\n-------- ", site, " --------\n")
    for (ds in c("SITES", "SITEDESCRIPTION", "TREE", "STAND", "SOIL", "CLIMATE_LOCAL", "METEOROLOGICAL", "FLUX",
                 "ATMOSPHERICHEATCONDUCTION", "SOILTS", "NDEPOSITION_EMEP", "NDEPOSITION_ISIMIP2B", "CO2_ISIMIP",
                 "MODIS", "MODIS_MOD09A1", "MODIS_MOD11A2", "MODIS_MOD13Q1", "MODIS_MOD15A2", "MODIS_MOD17A2")) {
      exp <- if (site == "solling_beech" && ds %in% c("METEOROLOGICAL", "FLUX", "ATMOSPHERICHEATCONDUCTION", "SOILTS")) "error" else "ok"
      d <- eval(bquote(chk(getData(.(ds), site = .(site)), .(exp))))
      if (is.data.frame(d)) {
        rng(d)
        if ("date" %in% names(d)) cat("   dates:", range(d$date), "\n")
        if ("year" %in% names(d)) cat("   years:", range(d$year), "\n")
      } else if (is.list(d)) str(d, 1, list.len = 5)
    }
    eval(bquote(chk(getData("CLIMATE_ISIMIP2A", site = .(site), forcingDataset = "GFDLESM2M"), "error")))
    eval(bquote(chk(getData("CLIMATE_ISIMIPFT", site = .(site), forcingDataset = "GFDLESM2M"))))
    rng(eval(bquote(chk(getData("CLIMATE_ISIMIP2A", site = .(site), forcingDataset = "GSWP3")))))
    d <- eval(bquote(chk(getData("CLIMATE_ISIMIP2B", site = .(site), forcingDataset = "GFDLESM2M", forcingCondition = "rcp8p5"))))
    rng(d); if (is.data.frame(d)) cat("   dates:", range(d$date), "\n")
    rng(eval(bquote(chk(getData("CLIMATE_ISIMIP2BLBC", site = .(site), forcingDataset = "MIROC5", forcingCondition = "historical")))))
    rng(eval(bquote(chk(getData("CLIMATE_ISIMIPFT", site = .(site), forcingDataset = "NorESM1M", forcingCondition = "rcp4p5")))))
  }
}

## ---- arguments: period, variables, quality, decreasing, collapse, forcing, species, mistakes ----
if (start("arguments")) {
  # period
  d <- chk(getData("CLIMATE_LOCAL", "hyytiala", period = c("2005-01-01", "2005-12-31"))); cat("   range:", range(d$date), nrow(d), "\n")
  d <- chk(getData("CLIMATE_LOCAL", "hyytiala", period = "2010-06-01")); cat("   range:", range(d$date), "\n")
  d <- chk(getData("CLIMATE_LOCAL", "hyytiala", period = c(NA, "1997-12-31"))); cat("   range:", range(d$date), "\n")
  d <- chk(getData("CLIMATE_LOCAL", "hyytiala", period = c("2005-12-31", "2005-01-01"))); cat("   n:", nrow(d), "\n")
  d <- chk(getData("CLIMATE_LOCAL", "hyytiala", period = as.Date(c("2005-01-01", "2005-01-31")))); cat("   n:", nrow(d), "\n")
  chk(getData("CLIMATE_LOCAL", "hyytiala", period = c("2005", "2006")), "error")
  chk(getData("CLIMATE_LOCAL", "hyytiala", period = c("01.01.2005", "31.12.2005")), "error")
  chk(getData("CLIMATE_LOCAL", "hyytiala", period = c("2005/01/01", "2005/12/31")), "error")
  chk(getData("CLIMATE_LOCAL", "hyytiala", period = c("2005-02-30", "2005-12-31")), "error")
  chk(getData("CLIMATE_LOCAL", "hyytiala", period = c("2005-01-01", "2005-12-31", "2006-01-01")), "error")
  print(dim(chk(getData("CLIMATE_LOCAL", "hyytiala", period = c("1800-01-01", "1801-12-31")), "detect")))
  d <- chk(getData("TREE", "solling_beech", period = c("1995-06-01", "2000-06-01"))); cat("   years:", unique(d$year), "\n")
  d <- chk(getData("STAND", "solling_beech", period = c("1995-06-01", "2000-06-01"))); cat("   years:", unique(d$year), "\n")
  chk(getData("SOIL", "solling_beech", period = c("1995-06-01", "2000-06-01")), "detect")
  pr(chk(getData("NDEPOSITION_EMEP", "hyytiala", period = c("2000-01-01", "2001-12-31"))), 3)
  print(chk(getData("CO2_ISIMIP", "hyytiala", period = c("2000-01-01", "2001-12-31"))))
  d <- chk(getData("FLUX", "hyytiala", period = c("2005-01-01", "2005-01-02"))); pr(d[, 1:8]); cat("   n:", nrow(d), "\n")
  # variables
  d <- chk(getData("CLIMATE_LOCAL", "hyytiala", variables = c("tmax_degC", "p_mm"))); cat("   cols:", names(d), "\n")
  chk(getData("CLIMATE_LOCAL", "hyytiala", variables = "tmax"), "error")
  d <- chk(getData("CLIMATE_LOCAL", "hyytiala", variables = c("tmax_degC", "precip_mm")), "detect"); cat("   cols:", names(d), "\n")
  d <- chk(getData("CLIMATE_LOCAL", "hyytiala", variables = "date")); cat("   cols:", names(d), "\n")
  d <- chk(getData("FLUX", "hyytiala", variables = "neeCutRef_umolCO2m2s1", period = c("2005-01-01", "2005-12-31"))); cat("   cols:", names(d), "\n")
  chk(getData("FLUX", "hyytiala", variables = "neeCutRef_qc"), "detect")
  # quality and decreasing
  d0 <- getData("FLUX", "hyytiala", variables = "neeCutRef_umolCO2m2s1", period = c("2005-01-01", "2005-12-31"))
  d <- chk(getData("FLUX", "hyytiala", variables = "neeCutRef_umolCO2m2s1", period = c("2005-01-01", "2005-12-31"), quality = 0))
  cat("   NA before/after:", sum(is.na(d0$neeCutRef_umolCO2m2s1)), sum(is.na(d$neeCutRef_umolCO2m2s1)),
      "| values with qc > 0 kept:", sum(!is.na(d$neeCutRef_umolCO2m2s1) & d0$neeCutRef_qc > 0, na.rm = TRUE), "\n")
  d <- chk(getData("CLIMATE_LOCAL", "hyytiala", quality = 1, decreasing = FALSE)); cat("   n:", nrow(d), " NA tmax:", sum(is.na(d$tmax_degC)), "\n")
  a <- getData("CLIMATE_LOCAL", "hyytiala")
  b <- chk(getData("CLIMATE_LOCAL", "hyytiala", quality = 0.5))  # CLIMATE_LOCAL: higher flag = better
  cat("   values with tmax_qc < 0.5 kept:", sum(!is.na(b$tmax_degC) & a$tmax_qc < 0.5, na.rm = TRUE),
      " removed:", sum(is.na(b$tmax_degC) & !is.na(a$tmax_degC)), "\n")
  chk(getData("CLIMATE_LOCAL", "solling_beech", quality = 1, decreasing = FALSE), "detect")
  chk(getData("TREE", "solling_beech", quality = 1), "detect")
  chk(getData("STAND", "hyytiala", quality = 1), "detect")
  chk(getData("METEOROLOGICAL", "hyytiala", period = c("2005-01-01", "2005-01-31"), quality = 0))
  chk(getData("MODIS_MOD09A1", "hyytiala", quality = 0))
  chk(getData("SOILTS", "hyytiala", period = c("2005-01-01", "2005-01-31"), quality = 0))
  chk(getData("CLIMATE_LOCAL", "hyytiala", quality = "good"), "error")
  chk(getData("CLIMATE_LOCAL", "hyytiala", quality = c(0, 1)), "error")
  # collapse
  str(chk(getData("SOIL", "hyytiala", collapse = FALSE)), 1)
  chk(getData("SOIL", "hyytiala", collapse = TRUE))
  str(chk(getData("CLIMATE_ISIMIP2A", "hyytiala", collapse = FALSE, period = c("2000-01-01", "2000-01-05"))), 1)
  str(chk(getData("CLIMATE_ISIMIP2B", "hyytiala", forcingDataset = "GFDLESM2M", collapse = FALSE, period = c("2000-01-01", "2000-01-05"))), 1)
  str(chk(getData("NDEPOSITION_ISIMIP2B", "hyytiala", collapse = FALSE)), 1)
  str(chk(getData("CO2_ISIMIP", "hyytiala", collapse = FALSE)), 1)
  chk(getData("CLIMATE_LOCAL", "hyytiala", collapse = FALSE))
  # forcingDataset and forcingCondition
  chk(getData("CLIMATE_ISIMIP2B", "hyytiala", forcingDataset = "GFDL-ESM2M", forcingCondition = "rcp2p6", period = c("2010-01-01", "2010-01-05")))
  chk(getData("CLIMATE_ISIMIP2B", "hyytiala", forcingDataset = "GFDLESM2M", forcingCondition = "rcp26"), "error")
  chk(getData("CLIMATE_ISIMIP2B", "hyytiala", forcingDataset = "gfdlesm2m"), "error")
  chk(getData("CLIMATE_ISIMIP2B", "hyytiala", forcingCondition = "rcp2p6", period = c("2010-01-01", "2010-01-05")))
  chk(getData("CLIMATE_ISIMIP2A", "hyytiala", forcingDataset = "GSWP3", forcingCondition = "historical"), "error")
  d <- chk(getData("CO2_ISIMIP", "hyytiala", forcingCondition = "rcp8p5")); print(range(d$year))
  pr(chk(getData("NDEPOSITION_ISIMIP2B", "hyytiala", forcingCondition = "rcp2p6")), 2)
  chk(getData("CLIMATE_LOCAL", "hyytiala", forcingDataset = "GFDLESM2M"), "error")
  # species
  print(unique(chk(getData("TREE", "hyytiala", species = "Pinus sylvestris"))$species))
  print(unique(chk(getData("TREE", "hyytiala", species = "pisy"))$species))
  print(unique(chk(getData("STAND", "hyytiala", species = "Picea abies"))$species))
  chk(getData("TREE", "hyytiala", species = "Fagus sylvatica"), "error")
  chk(getData("TREE", "hyytiala", species = "pinus sylvestris"), "error")
  chk(getData("CLIMATE_LOCAL", "hyytiala", species = "Pinus sylvestris"), "detect")
  # site and dataset arguments, including mistakes
  print(nrow(chk(getData("SITES"))))
  print(chk(getData("SITES", "hyytiala")))
  chk(getData("SITEDESCRIPTION", "hyytiala"))
  chk(getData("CLIMATE_LOCAL", 12))
  chk(getData("CLIMATE_LOCAL", "Hyytiala"), "error")
  chk(getData("CLIMATE_LOCAL", "hyytiälä"), "error")
  chk(getData("CLIMATE_LOCAL"), "error")
  chk(getData("CLIMATE_LOCAL", site = 99), "error")
  chk(getData("CLIMATE_LOCAL", c("hyytiala", "soro")), "error")
  chk(getData("CLIMATE", "hyytiala"), "error")
  chk(getData("climate_local", "hyytiala"), "error")
  chk(getData(c("CLIMATE_LOCAL", "FLUX"), "hyytiala"), "error")
  chk(getData("FLUX", "solling_beech"), "error")
  chk(getData("TREE", "le_bray"), "error")
  chk(getData("METADATA_FLUX", "hyytiala"), "error")
  chk(getData("OVERVIEW", "hyytiala"), "detect")
  chk(getData("FLUXNET", "le_bray"), "detect")
  chk(getData("ENERGYBALANCE", "hyytiala", period = c("2005-01-01", "2005-01-02")), "detect")
  chk(getData("CLIMATE_LOCAL", location = "hyytiala"), "detect")
}

## ---- summaries: summarizeData, plotData, queryDB ----
if (start("summaries")) {
  pr(chk(summarizeData("CLIMATE_LOCAL", "hyytiala")))
  pr(chk(summarizeData("CLIMATE_LOCAL", "hyytiala", by = "total")))
  pr(chk(summarizeData("CLIMATE_LOCAL", "hyytiala", period = c("2005-01-01", "2006-12-31"))))
  pr(chk(summarizeData("CLIMATE_LOCAL", "hyytiala", mode = "overview")), 20)
  pr(chk(summarizeData("FLUX", "hyytiala")), 30)
  pr(chk(summarizeData("FLUX", "hyytiala", by = "day", period = c("2005-07-01", "2005-07-03"))))
  pr(chk(summarizeData("FLUX", "hyytiala", by = "total")))
  pr(chk(summarizeData("FLUX", "hyytiala", mode = "overview")), 20)
  pr(chk(summarizeData("TREE", "hyytiala")), 10)
  pr(chk(summarizeData("TREE", "solling_beech", mode = "overview")), 20)
  pr(chk(summarizeData("STAND", "solling_beech", mode = "overview")), 20)
  pr(chk(summarizeData("CLIMATE_ISIMIP2B", "solling_beech", forcingDataset = "GFDLESM2M", forcingCondition = "rcp2p6")))
  pr(chk(summarizeData("CLIMATE_ISIMIP2B", "solling_beech", forcingDataset = "GFDLESM2M")), 10)
  pr(chk(summarizeData("CLIMATE_ISIMIP2A", "solling_beech", mode = "overview")), 10)
  pr(chk(summarizeData("CLIMATE_ISIMIP2B_IPSLCM5ALR_historical", "solling_beech")))
  chk(summarizeData("STAND", "solling_beech"), "error")
  chk(summarizeData("CLIMATE_LOCAL", "hyytiala", by = "month"), "error")
  chk(summarizeData("CLIMATE_LOCAL", "hyytiala", by = "day"), "error")
  chk(summarizeData("CLIMATE_LOCAL", "hyytiala", mode = "summary"), "error")
  chk(summarizeData("MODIS", "hyytiala"), "error")
  chk(summarizeData("FLUX", "solling_beech"), "error")
  pr(chk(summarizeData("CLIMATE_LOCAL", "hyytiala", period = c("1800-01-01", "1801-01-01")), "detect"))
  # plotData: each plot is written to output/
  plt <- function(file, expr) {
    png(file.path(out, file), width = 1400, height = 1000, res = 110); on.exit(dev.off())
    eval.parent(substitute(expr))
  }
  plt("p01_climate_lebray.png", chk(plotData("CLIMATE_LOCAL", "le_bray", automaticPanels = TRUE)))
  plt("p02_tree_sollingbeech.png", chk(plotData("TREE", "solling_beech", automaticPanels = TRUE)))
  plt("p03_stand_sollingbeech.png", chk(plotData("STAND", "solling_beech")))
  plt("p04_flux_hyytiala_month.png", chk(plotData("FLUX", "hyytiala", variables = c("neeCutRef_umolCO2m2s1", "gppNtVutRef_umolCO2m2s1"), aggregated = "month", period = c("2003-01-01", "2006-12-31"))))
  plt("p05_flux_hyytiala_q0.png", chk(plotData("FLUX", "hyytiala", variables = "neeCutRef_umolCO2m2s1", period = c("2005-01-01", "2005-12-31"), quality = 0)))
  plt("p06_isimip2b_month.png", chk(plotData("CLIMATE_ISIMIP2B", "solling_beech", forcingDataset = "GFDLESM2M", forcingCondition = "rcp2p6", variables = "tmax_degC", period = c("2020-01-01", "2021-12-31"), aggregated = "month", FUN = median)))
  plt("p07_modis13_year.png", chk(plotData("MODIS_MOD13Q1", "hyytiala", aggregated = "year")))
  plt("p08_ndep.png", chk(plotData("NDEPOSITION_EMEP", "solling_beech")))
  plt("p09_co2.png", chk(plotData("CO2_ISIMIP", "solling_beech", forcingCondition = "rcp8p5")))
  plt("p10_tree_height.png", chk(plotData("TREE", "hyytiala", variables = "height1_m")))
  plt("p11_tree_hyytiala_pisy.png", chk(plotData("TREE", "hyytiala", species = "Pinus sylvestris", automaticPanels = FALSE)))
  plt("p12_meteo_year.png", chk(plotData("METEOROLOGICAL", "hyytiala", variables = "taF_degC", aggregated = "year")))
  plt("p13_climate_soro_quality.png", chk(plotData("CLIMATE_LOCAL", "soro", period = c("2011-01-01", "2012-12-31"), quality = 1, decreasing = FALSE)))
  plt("p14_isimip2a_month_sum.png", chk(plotData("CLIMATE_ISIMIP2A", "solling_beech", variables = "p_mm", period = c("2000-01-01", "2000-12-31"), aggregated = "month", FUN = sum)))
  plt("p15_soilts.png", chk(plotData("SOILTS", "hyytiala", period = c("2005-01-01", "2005-12-31"))))
  plt("p16_climate_p_year.png", chk(plotData("CLIMATE_LOCAL", "hyytiala", variables = "p_mm", aggregated = "year")))
  chk(plotData("SOIL", "hyytiala"), "error")
  chk(plotData("CLIMATE_LOCAL", "hyytiala", aggregated = "week"), "error")
  chk(plotData("SITES", "hyytiala"), "error")
  chk(plotData("CLIMATE_LOCAL", "hyytiala", period = c("1800-01-01", "1801-01-01")), "detect")
  # queryDB
  pr(chk(queryDB("SELECT date, tmax_degC FROM CLIMATE_LOCAL_12 LIMIT 3")))
  pr(chk(queryDB("SELECT date, tmax_degC FROM CLIMATE_LOCAL WHERE site == 'hyytiala' LIMIT 3")))
  pr(chk(queryDB("SELECT * FROM TREE_piab LIMIT 2")))
  pr(chk(queryDB("SELECT * FROM SITES WHERE site == 'nowhere'")))
  chk(queryDB("SELECT * FROM NOTABLE"), "error")
}

## ---- netcdf: writeSim2netCDF ----
if (start("netcdf")) {
  chk(source(system.file("examples", "writeSim2netCDFHelp.R", package = "ProfoundData")))
  df <- data.frame(lon = rep(30, 10), lat = rep(20, 10), time = seq(1920, 2010, 10),
                   dbh_total = 10:19, cwood_fasy = seq(40, 85, 5))
  folder <- file.path(out, "nc"); dir.create(folder, showWarnings = FALSE)
  chk(writeSim2netCDF(df = df, comment1 = NA, comment2 = "c2", modelname = "formind", GCM = "hadgem",
                      RCP = "rcp85", ses = "nat", ss = "co2const", region = "Kroof", folder = folder))
  fs <- list.files(folder, full.names = TRUE); print(basename(fs))
  nc <- RNetCDF::open.nc(grep("cwood", fs, value = TRUE)[1]); RNetCDF::print.nc(nc)
  cat("time:", RNetCDF::var.get.nc(nc, "time"), "\nvalues:", RNetCDF::var.get.nc(nc, "cwood_fasy"), "\n")
  RNetCDF::close.nc(nc)
  chk(writeSim2netCDF(df = df, folder = file.path(out, "does_not_exist")), "detect")
  chk(writeSim2netCDF(df = data.frame(lon = 1, lat = 1, time = 2000, foo_bar = 1), folder = folder), "detect")
  chk(writeSim2netCDF(df = df), "error")
}

## ---- plausibility: column types and database values that looked suspicious ----
if (start("plausibility")) {
  d <- getData("FLUX", "hyytiala", period = c("2005-07-01", "2005-07-01"))
  print(sapply(d[1:9], function(x) class(x)[1]))
  print(head(d[, c("timestampStart", "timestampEnd", "date", "year", "mo", "day")], 3))
  g <- getData("CLIMATE_ISIMIP2A", "hyytiala", forcingDataset = "GSWP3")
  cat("GSWP3 hyytiala, day with highest tmax:\n"); print(g[which.max(g$tmax_degC), c("date", "tmax_degC", "tmean_degC", "tmin_degC")])
  f <- getData("CLIMATE_ISIMIPFT", "hyytiala", forcingDataset = "NorESM1M", forcingCondition = "rcp4p5")
  cat("ISIMIPFT NorESM1M rcp4p5 hyytiala, days with relhum > 100:", sum(f$relhum_percent > 100), " max:", max(f$relhum_percent), "\n")
  m <- getData("MODIS_MOD09A1", "hyytiala")
  cat("MOD09A1 hyytiala, reflB05 > 100:", sum(m$reflB05_percent > 100, na.rm = TRUE), " max:", max(m$reflB05_percent, na.rm = TRUE), "\n")
  for (ds in c("MODIS", "MODIS_MOD09A1", "MODIS_MOD11A2", "MODIS_MOD13Q1", "MODIS_MOD15A2", "MODIS_MOD17A2"))
    cat(ds, "hyytiala, date range:", range(getData(ds, "hyytiala")$date), "\n")
  t <- getData("TREE", "solling_beech")
  cat("TREE solling_beech, mean height by year:\n"); print(round(tapply(t$height1_m, t$year, mean, na.rm = TRUE), 1))
  f <- getData("FLUX", "hyytiala", period = c("1996-01-01", "1997-12-31"), variables = c("neeCutRef_umolCO2m2s1", "gppNtVutRef_umolCO2m2s1"))
  cat("FLUX hyytiala, share of neeCutRef_qc classes 0-3 by year:\n")
  print(tapply(f$neeCutRef_qc, f$year, function(x) round(prop.table(table(factor(x, 0:3))), 2)))
  cat("FLUX hyytiala, monthly mean GPP (umol CO2 m-2 s-1):\n")
  print(round(tapply(f$gppNtVutRef_umolCO2m2s1, list(f$year, f$mo), mean), 2))
  pr(summarizeData("FLUX", "hyytiala")[, 1:4], 3)
}

## ---- report: reportDB (10 to 25 min) ----
if (start("report")) {
  r <- chk(reportDB(tempdir())); cat("report:", r, file.exists(r), "\n")
  chk(reportDB(file.path(tempdir(), "nonexistent_dir")), "error")
}

write.csv(results, file.path(out, "userTest_results.csv"), row.names = FALSE)
cat("\n\n================ summary ================\n")
print(table(results$section, results$verdict))
fails <- results[results$verdict == "FAIL", ]
cat("\nFAIL:\n", sprintf("- %s\n  expected %s, observed %s\n", fails$call, fails$expected, fails$observed), sep = "")
slow <- head(results[order(-results$seconds), ], 8)
cat("\nSlowest calls:\n", sprintf("%6.1f s  %s\n", slow$seconds, slow$call), sep = "")
