# Tests for #78 (empty periods, SOIL with variables, forcings without data in the period)

test_that("a period without data keeps the columns and gives clear messages (#78)", {
  old <- ProfoundData:::dbConnection()
  on.exit(do.call(ProfoundData:::dbConnection, old))
  setDB(makeTestDB())
  p <- c("1800-01-01", "1801-01-01")
  full <- suppressMessages(getData("CLIMATE_LOCAL", "soro"))
  x <- expect_warning(suppressMessages(getData("CLIMATE_LOCAL", "soro", period = p)), "No data in the requested period")
  expect_equal(nrow(x), 0)
  expect_named(x, names(full))
  w <- capture_warnings(suppressMessages(plotData("CLIMATE_LOCAL", "soro", period = p)))
  expect_match(w, "CLIMATE_LOCAL: No data to plot", fixed = TRUE, all = FALSE)
  expect_error(suppressWarnings(suppressMessages(summarizeData("CLIMATE_LOCAL", "soro", period = p))), "No data to summarize")
})

test_that("SOIL with variables is split by table (#78)", {
  skip_if_not(file.exists(databaseLocation), "PROFOUND_DB does not point to the database")
  skip_on_cran()
  setDB(databaseLocation)
  tables <- unique(suppressMessages(getData("SOIL", "le_bray"))$table_id)
  x <- suppressMessages(getData("SOIL", "le_bray", variables = "clay_percent", collapse = FALSE))
  expect_length(x, length(tables))
  expect_true("clay_percent" %in% names(x[[2]]))
  x <- suppressMessages(getData("SOIL", "le_bray", variables = c("table_id", "clay_percent")))
  expect_equal(sum(grepl("table_id", names(x))), 1)
  expect_warning(suppressMessages(getData("SOIL", "le_bray", variables = "type_ka5", collapse = FALSE)), "No values for type_ka5")
})

test_that("ISIMIP forcings without data in the period are named or left out (#78)", {
  skip_if_not(file.exists(databaseLocation), "PROFOUND_DB does not point to the database")
  skip_on_cran()
  setDB(databaseLocation)
  p <- c("1990-01-01", "2000-12-31")
  x <- expect_warning(suppressMessages(getData("CO2_ISIMIP", "hyytiala", period = p, collapse = FALSE)),
                      "No data in the requested period for rcp2p6, rcp4p5, rcp6p0, rcp8p5", fixed = TRUE)
  expect_equal(nrow(x$historical), 11)
  p <- c("2150-01-01", "2150-12-31")
  expect_warning(suppressMessages(getData("CLIMATE_ISIMIP2B", "hyytiala", period = p, collapse = FALSE)), "\\.rcp4p5")
  for (mode in c("data", "overview")){
    x <- expect_warning(suppressMessages(summarizeData("CLIMATE_ISIMIP2B", "hyytiala", period = p, mode = mode)), NA)
    expect_gt(nrow(x), 0)
    expect_false(any(x$forcingDataset == "HadGEM2ES" & x$forcingCondition == "rcp4p5"))
  }
})
