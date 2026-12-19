# Regression comparison, step 1: run a fixed set of ProfoundData calls with one
# installed package version and store, per call, the returned value, messages,
# warnings, error and elapsed time, plus the arguments of all exported functions.
# Run once per version, then compare the two files with regressionCompare.R.
#
# Usage (from this folder):  Rscript regressionRun.R <lib> <out.rds>
#   <lib>      library that contains the package version to run
#   <out.rds>  result file; plots go to <out>.pdf, netCDF files to a temporary folder
# Environment variable PROFOUND_DB: path to ProfoundData.sqlite (required).
# Calls that a version does not support are recorded as errors, not stopped on.

a <- commandArgs(TRUE)
if (length(a) != 2 || !grepl("\\.rds$", a[2])) stop("usage: Rscript regressionRun.R <lib> <out.rds>")
db <- Sys.getenv("PROFOUND_DB")
if (!file.exists(db)) stop("Set PROFOUND_DB to the path of ProfoundData.sqlite")
library(ProfoundData, lib.loc = a[1])
version <- as.character(packageVersion("ProfoundData", lib.loc = a[1]))
cat("ProfoundData", version, "|", R.version.string, "\n")
setDB(db)
ncFolder <- file.path(tempdir(), "nc"); dir.create(ncFolder, showWarnings = FALSE)
set.seed(1)
df <- data.frame(lon = rep(30, 10), lat = rep(20, 10), time = seq(1920, 2010, 10),
                 dbh_total = 10:19, nee_total = rnorm(10, -1e-8, 5e-9),
                 evap = rnorm(10, 0.001, 0.0001), cwood_fasy = seq(40, 85, 5))

calls <- alist(
  # browseData
  bD_default   = browseData(),
  bD_ext       = browseData(collapse = FALSE),
  bD_DATASETS  = browseData(dataset = "DATASETS"),
  bD_DS_vars   = browseData("DATASETS", variables = TRUE),
  bD_SITES     = browseData(dataset = "SITES"),
  bD_VERSION   = browseData(dataset = "VERSION"),
  bD_FLUX      = browseData(dataset = "FLUX"),
  bD_FLUX_vars = browseData(dataset = "FLUX", variables = TRUE),
  bD_CL_hyy    = browseData(dataset = "CLIMATE_LOCAL", site = "hyytiala"),
  bD_CL_vars   = browseData("CLIMATE_LOCAL", site = "hyytiala", variables = TRUE),
  bD_TREE_sol  = browseData(dataset = "TREE", site = "solling_beech"),
  bD_site_only = browseData(site = "hyytiala"),
  bD_METADATA  = browseData("METADATA_CLIMATE_LOCAL"),
  bD_SOURCE    = browseData("SOURCE"),
  bD_POLICY    = browseData("POLICY"),
  # getData: datasets and sites
  gD_SITES     = getData("SITES"),
  gD_SITES_hyy = getData("SITES", site = "hyytiala"),
  gD_SITEDESC  = getData("SITEDESCRIPTION", site = "hyytiala"),
  gD_SITEDESC_all = getData("SITEDESCRIPTION"),
  gD_CL_hyy    = getData("CLIMATE_LOCAL", site = "hyytiala"),
  gD_CL_sol    = getData("CLIMATE_LOCAL", site = "solling_beech"),
  gD_CL_leb    = getData("CLIMATE_LOCAL", site = "le_bray"),
  gD_CL_id12   = getData("CLIMATE_LOCAL", site = 12),
  gD_CL_chr12  = getData("CLIMATE_LOCAL", site = "12"),
  gD_FLUX_hyy  = getData("FLUX", site = "hyytiala"),
  gD_FLUX_leb  = getData("FLUX", site = "le_bray"),
  gD_FLUX_sol  = getData("FLUX", site = "solling_beech"),
  gD_MET_hyy   = getData("METEOROLOGICAL", site = "hyytiala"),
  gD_MET_soro  = getData("METEOROLOGICAL", site = "soro"),
  gD_ATMOS     = getData("ATMOSPHERICHEATCONDUCTION", "hyytiala"),
  gD_SOILTS    = getData("SOILTS", site = "soro"),
  gD_TREE_hyy  = getData("TREE", site = "hyytiala"),
  gD_TREE_sol  = getData("TREE", site = "solling_beech"),
  gD_STAND_hyy = getData("STAND", site = "hyytiala"),
  gD_STAND_leb = getData("STAND", site = "le_bray"),
  gD_SOIL_hyy  = getData("SOIL", site = "hyytiala"),
  gD_SOIL_sol  = getData("SOIL", site = "solling_beech"),
  gD_SOIL_nc   = getData("SOIL", site = "soro", collapse = FALSE),
  gD_MODIS_hyy = getData("MODIS", site = "hyytiala"),
  gD_MOD09     = getData("MODIS_MOD09A1", "hyytiala"),
  gD_MOD11     = getData("MODIS_MOD11A2", "soro"),
  gD_MOD15_leb = getData("MODIS_MOD15A2", site = "le_bray"),
  gD_MOD17     = getData("MODIS_MOD17A2", "soro"),
  gD_ISI2A_sol = getData("CLIMATE_ISIMIP2A", site = "solling_beech"),
  gD_ISI2A_nc  = getData("CLIMATE_ISIMIP2A", site = "soro", collapse = FALSE),
  gD_ISI2B_hyy = getData("CLIMATE_ISIMIP2B", site = "hyytiala", forcingDataset = "GFDLESM2M", forcingCondition = "rcp2p6"),
  gD_ISI2B_leb = getData("CLIMATE_ISIMIP2B", site = "le_bray", forcingDataset = "GFDLESM2M", forcingCondition = "rcp2p6"),
  gD_ISI2B_nc  = getData("CLIMATE_ISIMIP2B", site = "soro", forcingDataset = "HadGEM2ES", collapse = FALSE),
  gD_ISI2B_cond = getData("CLIMATE_ISIMIP2B", "hyytiala", forcingCondition = "rcp2p6"),
  gD_ISI2B_name = getData("CLIMATE_ISIMIP2B_GFDLESM2M_rcp2p6", site = "soro"),
  gD_ISI2BLBC  = getData("CLIMATE_ISIMIP2BLBC", "hyytiala", forcingDataset = "GFDLESM2M", forcingCondition = "rcp2p6"),
  gD_ISIFT     = getData("CLIMATE_ISIMIPFT", "hyytiala"),
  gD_CO2_hyy   = getData("CO2_ISIMIP", site = "hyytiala"),
  gD_CO2_nc    = getData("CO2_ISIMIP", site = "soro", collapse = FALSE),
  gD_NDEP_sol  = getData("NDEPOSITION_EMEP", site = "solling_beech"),
  gD_NDEP2B    = getData("NDEPOSITION_ISIMIP2B", site = "le_bray"),
  # getData: arguments
  period       = getData("CLIMATE_LOCAL", site = "hyytiala", period = c("2000-01-01", "2000-12-31")),
  period_Date  = getData("CLIMATE_LOCAL", "hyytiala", period = as.Date(c("2000-01-01", "2000-12-31"))),
  period_POSIX = getData("CLIMATE_LOCAL", "hyytiala", period = as.POSIXct(c("2000-01-01", "2000-12-31"), tz = "UTC")),
  period_start = getData("CLIMATE_LOCAL", "hyytiala", period = "2005-06-01"),
  period_NA_end = getData("CLIMATE_LOCAL", "hyytiala", period = c(NA, "2000-01-31")),
  period_NA_Date = getData("CLIMATE_LOCAL", "hyytiala", period = c(NA, as.Date("2000-01-31"))),
  period_start_NA = getData("CLIMATE_LOCAL", "hyytiala", period = c("2005-06-01", NA)),
  period_reversed = getData("CLIMATE_LOCAL", "hyytiala", period = c("2000-12-31", "2000-01-01")),
  period_shortfmt = getData("CLIMATE_LOCAL", "hyytiala", period = c("2000-1-1", "2000-12-31")),
  period_slash = getData("CLIMATE_LOCAL", "hyytiala", period = c("2000/01/01", "2000/12/31")),
  period_FLUX  = getData("FLUX", "hyytiala", period = c("2000-01-01", "2000-01-31")),
  period_TREE  = getData("TREE", site = "solling_beech", period = c("1990-01-01", "2000-12-31")),
  period_ISI2B = getData("CLIMATE_ISIMIP2B", site = "hyytiala", forcingDataset = "GFDLESM2M", forcingCondition = "historical", period = c("1990-01-01", "1990-12-31")),
  vars         = getData("CLIMATE_LOCAL", site = "hyytiala", variables = c("tmean_degC", "p_mm")),
  vars_bad     = getData("CLIMATE_LOCAL", "hyytiala", variables = c("tmean_degC", "bogus")),
  q_CL         = getData("CLIMATE_LOCAL", site = "hyytiala", quality = 1),
  q_CL_decF    = getData("CLIMATE_LOCAL", "hyytiala", quality = 1, decreasing = FALSE),
  q_FLUX       = getData("FLUX", site = "hyytiala", quality = 1),
  q_FLUX_0     = getData("FLUX", "hyytiala", quality = 0, variables = "neeCutRef_umolCO2m2s1"),
  q_string     = getData("FLUX", "hyytiala", quality = "1"),
  q_MOD15      = getData("MODIS_MOD15A2", site = "le_bray", quality = 0),
  q_MOD13      = getData("MODIS_MOD13Q1", "soro", quality = 0),
  species      = getData("TREE", site = "solling_beech", species = "Fagus sylvatica"),
  species_abb  = getData("TREE", "hyytiala", species = "pisy"),
  species_vec  = getData("TREE", "hyytiala", species = c("Pinus sylvestris", "Picea abies")),
  species_FLUX = getData("FLUX", "hyytiala", species = "Pinus sylvestris"),
  # getData: mistakes
  location_arg = getData("CLIMATE_LOCAL", location = "hyytiala"),
  site_upper   = getData("CLIMATE_LOCAL", site = "Hyytiala"),
  site_vector  = getData("CLIMATE_LOCAL", site = c("hyytiala", "soro")),
  site_invalid = getData("CLIMATE_LOCAL", site = "nowhere"),
  site_lebray  = getData("SITEDESCRIPTION", site = "lebray"),
  ds_lower     = getData("climate_local", site = "hyytiala"),
  ds_space     = getData("CLIMATE LOCAL", site = "hyytiala"),
  ds_invalid   = getData("NOTHING", site = "hyytiala"),
  ds_ENERGYBALANCE = getData("ENERGYBALANCE", site = "hyytiala"),
  # summarizeData
  sD_CL_hyy    = summarizeData("CLIMATE_LOCAL", site = "hyytiala"),
  sD_CL_month  = summarizeData("CLIMATE_LOCAL", site = "hyytiala", by = "month"),
  sD_CL_total  = summarizeData("CLIMATE_LOCAL", site = "hyytiala", by = "total"),
  sD_CL_period = summarizeData("CLIMATE_LOCAL", "hyytiala", period = c("2000-03-01", "2003-12-31")),
  sD_CL_ov     = summarizeData("CLIMATE_LOCAL", site = "hyytiala", mode = "overview"),
  sD_FLUX_hyy  = summarizeData("FLUX", site = "hyytiala"),
  sD_FLUX_day  = summarizeData("FLUX", site = "soro", by = "day"),
  sD_FLUX_total = summarizeData("FLUX", "soro", by = "total"),
  sD_FLUX_ov   = summarizeData("FLUX", "soro", mode = "overview"),
  sD_MET_hyy   = summarizeData("METEOROLOGICAL", site = "hyytiala"),
  sD_TREE_sol  = summarizeData("TREE", site = "solling_beech"),
  sD_TREE_total = summarizeData("TREE", "hyytiala", by = "total"),
  sD_ISI2A     = summarizeData("CLIMATE_ISIMIP2A", "soro"),
  sD_ISI2B     = summarizeData("CLIMATE_ISIMIP2B", site = "hyytiala", forcingDataset = "GFDLESM2M", forcingCondition = "rcp2p6"),
  sD_ISI2B_all = summarizeData("CLIMATE_ISIMIP2B", "soro"),
  sD_ISI2B_per = summarizeData("CLIMATE_ISIMIP2B", site = "hyytiala", forcingDataset = "GFDLESM2M", forcingCondition = "historical", period = c("1990-01-01", "1999-12-31")),
  # plotData (plots go to <out>.pdf)
  pD_CL_hyy    = plotData("CLIMATE_LOCAL", site = "hyytiala"),
  pD_CL_day    = plotData("CLIMATE_LOCAL", "hyytiala", aggregated = "day"),
  pD_CL_month  = plotData("CLIMATE_LOCAL", site = "hyytiala", aggregated = "month"),
  pD_CL_year   = plotData("CLIMATE_LOCAL", "hyytiala", aggregated = "year"),
  pD_CL_FUN    = plotData("CLIMATE_LOCAL", "hyytiala", aggregated = "month", FUN = sum),
  pD_CL_noPanels = plotData("CLIMATE_LOCAL", "hyytiala", automaticPanels = FALSE),
  pD_CL_q      = plotData("CLIMATE_LOCAL", "hyytiala", quality = 1),
  pD_FLUX_hyy  = plotData("FLUX", site = "hyytiala"),
  pD_FLUX_vars = plotData("FLUX", "soro", variables = "neeCutRef_umolCO2m2s1", period = c("2005-01-01", "2005-12-31")),
  pD_MET       = plotData("METEOROLOGICAL", "soro", period = c("2005-01-01", "2005-03-31")),
  pD_TREE_sol  = plotData("TREE", site = "solling_beech"),
  pD_TREE_hyy  = plotData("TREE", "hyytiala"),
  pD_STAND_sol = plotData("STAND", site = "solling_beech"),
  pD_SOIL_sol  = plotData("SOIL", site = "solling_beech"),
  pD_MOD15     = plotData("MODIS_MOD15A2", site = "hyytiala"),
  pD_ISI2B     = plotData("CLIMATE_ISIMIP2B", site = "hyytiala", forcingDataset = "GFDLESM2M", forcingCondition = "rcp2p6"),
  pD_ISI2B_all = plotData("CLIMATE_ISIMIP2B", site = "hyytiala", forcingDataset = "GFDLESM2M"),
  pD_CO2       = plotData("CO2_ISIMIP", site = "hyytiala"),
  # other functions
  queryDB      = queryDB("SELECT * FROM SITES"),
  queryDB_empty = queryDB("SELECT * FROM SITES WHERE site_id = -1"),
  getPanels4   = getPanels(4),
  getDB        = getDB(),
  netcdf       = writeSim2netCDF(df = df, comment1 = NA, comment2 = NA, institution = "PIK",
                   contact = "isi-mip@pik-potsdam.de", modelname = "formind", GCM = "hadgem",
                   RCP = "rcp85", ses = "nat", ss = "co2const", region = "Kroof", folder = ncFolder),
  netcdf_files = list.files(ncFolder)
)

run1 <- function(e) {
  msgs <- character(); warns <- character(); t0 <- proc.time()[3]
  val <- tryCatch(withCallingHandlers(eval(e, globalenv()),
           message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") },
           warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }),
           error = function(err) structure(list(msg = conditionMessage(err)), class = "runError"))
  list(value = val, messages = msgs, warnings = warns, time = unname(proc.time()[3] - t0))
}
pdf(sub("\\.rds$", ".pdf", a[2]))
out <- list()
for (n in names(calls)) {
  out[[n]] <- run1(calls[[n]])
  cat(format(Sys.time(), "%H:%M:%S"), n,
      if (inherits(out[[n]]$value, "runError")) paste("ERROR:", out[[n]]$value$msg) else "ok",
      sprintf("%.1fs", out[[n]]$time), "\n")
  gc()
}
invisible(dev.off())

# arguments and defaults of all exported functions
api <- sapply(sort(getNamespaceExports("ProfoundData")), function(f)
  lapply(as.list(formals(get(f, envir = asNamespace("ProfoundData")))),
         function(v) paste(deparse(v), collapse = " ")), simplify = FALSE)
saveRDS(list(version = version, calls = out, api = api), a[2])
cat("done\n")
