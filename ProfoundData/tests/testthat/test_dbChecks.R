# Database and argument checks (#53) and the main functions on a small synthetic database (#55);
# no PROFOUND database needed

test_that("setDB() accepts only PROFOUND databases; a missing database gives a clear error", {
  old <- ProfoundData:::dbConnection()
  on.exit(do.call(ProfoundData:::dbConnection, old))
  db <- makeTestDB()

  settings::reset(ProfoundData:::dbConnection)
  expect_error(browseData(), "No PROFOUND database is registered")
  expect_error(setDB(), "Please provide db_name")  # no file dialog in non-interactive sessions

  empty <- tempfile(fileext = ".sqlite"); file.create(empty)
  text <- tempfile(fileext = ".sqlite"); writeLines("no database", text)
  expect_error(setDB(empty), "Not a PROFOUND database")
  expect_error(setDB(text), "Not a PROFOUND database")
  expect_error(setDB(file.path(tempdir(), "missing.sqlite")), "not found: .*missing.sqlite")
  expect_error(setDB(tempdir()), "is a folder")
  expect_error(setDB(c(empty, text)), "single character string")
  expect_error(browseData(), "No PROFOUND database is registered") # failed setDB() registers nothing

  # any file name; relative paths are stored as absolute paths
  db2 <- file.path(tempdir(), "profound.db"); file.copy(db, db2)
  wd <- setwd(tempdir())
  on.exit(setwd(wd), add = TRUE)
  setDB("profound.db")
  setwd(wd)
  expect_equal(getDB(), normalizePath(db2, winslash = "/"))

  # the database is opened read-only, and the connection is closed after a failed query
  expect_error(queryDB("DROP TABLE SITES"), "readonly")
  expect_error(queryDB("SELECT * FROM NOPE"), "no such table")
  expect_message(res <- queryDB("SELECT * FROM SITES WHERE site = 'nowhere'"), "no rows")
  expect_equal(nrow(res), 0)
  expect_true(file.remove(db2)) # fails on Windows if a connection is still open

  # a moved or deleted database is not replaced by an empty file
  expect_error(browseData(), "does not exist")
  expect_false(file.exists(db2))
})

test_that("data functions check dataset, site and period before querying", {
  old <- ProfoundData:::dbConnection()
  on.exit(do.call(ProfoundData:::dbConnection, old))
  setDB(makeTestDB())

  expect_error(getData(c("TREE", "STAND"), site = "soro"), "'dataset' must be a single")
  expect_error(getData("CLIMATE_LOCAL", site = c("soro", "hyytiala")), "'site' must be a single")
  expect_error(browseData(c("TREE", "STAND")), "'dataset' must be a single")
  expect_error(plotData(c("TREE", "STAND"), site = "soro"), "'dataset' must be a single")
  expect_error(summarizeData(c("TREE", "STAND"), site = "soro"), "'dataset' must be a single")
  expect_error(getData("CLIMATE_ISIMIP2B", site = "soro", forcingDataset = c("GFDLESM2M", "HadGEM2ES")),
               "'forcingDataset' must be a single")
  expect_error(getData("TREE", site = "soro", species = c("pisy", "fasy")), "'species' must be a single")
  expect_warning(expect_error(getData("ENERGY BALANCE", site = "soro"), "Invalid dataset"), "ATMOSPHERICHEATCONDUCTION")
  for (period in list("01.01.2000", "2000-02-30", "2000-01-01xyz", "99-01-01", 2000,
                      c("2000-01-01", "2000-06-01", "2001-01-01"), c(NA, NA)))
    expect_error(getData("CLIMATE_LOCAL", site = "soro", period = period), "Invalid period")
  # quality = c(0, 1) was recycled over the rows, quality = "good" was ignored
  for (quality in list("good", c(0, 1), NA))
    expect_error(getData("CLIMATE_LOCAL", site = "soro", quality = quality), "'quality' must be a single number")
  expect_error(plotData("CLIMATE_LOCAL", site = "soro", quality = c(0, 1)), "'quality' must be a single number")
  expect_error(getData("CLIMATE_LOCAL", site = "soro", quality = 0, decreasing = "yes"), "'decreasing' must be")

  x <- getData("CLIMATE_LOCAL", site = "soro", period = c("2000-03-01", "2000-03-10"))
  expect_equal(range(x$date), c("2000-03-01", "2000-03-10"))
  x <- getData("CLIMATE_LOCAL", site = "soro", period = c(NA, as.Date("2000-01-05")))
  expect_equal(range(x$date), c("2000-01-01", "2000-01-05"))
  x <- getData("CLIMATE_LOCAL", site = "soro", period = "2001-12-30")
  expect_equal(nrow(x), 2)
  x <- getData("CLIMATE_LOCAL", site = "soro", period = c("2001-12-30", NA))
  expect_equal(nrow(x), 2)
  x <- getData("CLIMATE_LOCAL", site = "soro", period = as.Date(c("2000-01-10", "2000-01-01")))
  expect_equal(range(x$date), c("2000-01-01", "2000-01-10"))
})

test_that("browseData() handles datasets that are not in the overview (#80)", {
  old <- ProfoundData:::dbConnection()
  on.exit(do.call(ProfoundData:::dbConnection, old))
  setDB(makeTestDB())

  species <- data.frame(species_id = "fasy", species = "Fagus sylvatica")
  expect_equal(browseData("TREESPECIES"), species)
  expect_equal(browseData("TREESPECIES", site = "soro"), species)
  expect_equal(browseData("TREESPECIES", variables = TRUE), names(species))
  expect_error(getData("TREESPECIES"), "Use browseData for accessing TREESPECIES")
  expect_error(getData("TREESPECIES", site = "soro"), "Use browseData for accessing TREESPECIES")

  # tables of single species: sites with data, as for the datasets in the overview
  expect_equal(browseData("TREE_fasy"), data.frame(site_id = 21L, site = "soro", TREE_fasy = 1L))
  expect_equal(browseData("TREE_fasy", site = "soro"), 1)
  expect_error(browseData("TREE_fasy_21"), "not available")

  # availability is read from the tables, not from the slow view OVERVIEW_EXTENDED
  overview <- queryDB("SELECT * FROM OVERVIEW_EXTENDED")
  expect_equal(browseData(collapse = FALSE), overview)
  expect_equal(browseData(site = "soro"), overview)
  conn <- RSQLite::dbConnect(RSQLite::SQLite(), ProfoundData:::dbConnection()$dbname)
  RSQLite::dbWriteTable(conn, "FLUX_21", data.frame(site_id = 21L))
  RSQLite::dbWriteTable(conn, "OVERVIEW_EXTENDED", cbind(overview, FLUXNET = 0L), overwrite = TRUE)
  RSQLite::dbDisconnect(conn)
  expect_equal(unlist(browseData(collapse = FALSE)[c("FLUX", "FLUXNET")]), c(FLUX = 1, FLUXNET = 1))

  expect_error(browseData("DATASETS", site = "soro"), "leave out dataset")
  expect_error(browseData("NOPE", site = "soro"), "Invalid dataset and/or site")
})

test_that("main functions work on the synthetic database", {
  old <- ProfoundData:::dbConnection()
  on.exit(do.call(ProfoundData:::dbConnection, old))
  setDB(makeTestDB())

  expect_equal(nrow(browseData()), 1)
  expect_equal(browseData("CLIMATE_LOCAL")$site, "soro")
  expect_equal(browseData(site = "soro", dataset = "CLIMATE_LOCAL"), 1)
  expect_error(browseData(site = "nowhere"), "browseData\\(\"SITES\"\\)")
  expect_true("CLIMATE_LOCAL" %in% browseData("DATASETS"))

  x <- getData("CLIMATE_LOCAL", site = "soro", variables = "p_mm")
  expect_equal(nrow(x), 731)
  expect_true("p_mm" %in% names(x) && !"tmean_degC" %in% names(x))
  expect_error(getData("FLUX", site = "soro"), "browseData")
  expect_equal(getData("SITES")$site, c("soro", "global"))

  s <- summarizeData("CLIMATE_LOCAL", site = "soro", by = "year")
  expect_equal(nrow(s), 2)

  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  expect_error(plotData("CLIMATE_LOCAL", site = "soro", variables = "tmean_degC"), NA)
})

# fixes #80
test_that("forcingCondition without forcingDataset returns all forcing datasets, and unknown values give a clear error", {
  old <- ProfoundData:::dbConnection()
  on.exit(do.call(ProfoundData:::dbConnection, old))
  setDB(makeTestDB())

  x <- getData("CLIMATE_ISIMIP2B", site = "soro", forcingCondition = "rcp2p6")
  expect_equal(unique(paste(x$forcingDataset, x$forcingCondition)), c("GFDLESM2M rcp2p6", "MIROC5 rcp2p6"))
  expect_equal(nrow(x), 6)
  x <- getData("CLIMATE_ISIMIP2B", site = "soro", forcingCondition = "rcp2p6", collapse = FALSE)
  expect_equal(nrow(x$MIROC5$rcp2p6), 3)
  expect_equal(nrow(getData("CLIMATE_ISIMIP2B", site = "soro", forcingDataset = "MIROC5", forcingCondition = "rcp2p6")), 3)

  expect_equal(summarizeData("CLIMATE_ISIMIP2B", site = "soro", forcingCondition = "rcp2p6")$forcingDataset, c("GFDLESM2M", "MIROC5"))
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  expect_error(plotData("CLIMATE_ISIMIP2B", site = "soro", forcingCondition = "rcp2p6"), NA)

  expect_error(getData("CLIMATE_ISIMIP2B", site = "soro", forcingCondition = "rcp26"),
               "Invalid forcingCondition 'rcp26'. Available for CLIMATE_ISIMIP2B: historical, rcp2p6")
  expect_error(getData("CLIMATE_ISIMIP2B", site = "soro", forcingDataset = "GFDL", forcingCondition = "rcp2p6"),
               "Invalid forcingDataset 'GFDL'. Available for CLIMATE_ISIMIP2B: GFDLESM2M, MIROC5")
  expect_error(getData("CLIMATE_LOCAL", site = "soro", forcingDataset = "MIROC5"), "'forcingDataset' cannot be used with CLIMATE_LOCAL")
  expect_error(getData("NOPE", site = "soro", forcingDataset = "MIROC5"), "Invalid dataset")
})
