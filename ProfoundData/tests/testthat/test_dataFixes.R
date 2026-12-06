# Tests for #60 (quality flags of MODIS variables), #61 (period, site id and species arguments) and #62 (summaries of incomplete years)

test_that("each variable is mapped to its quality flag (#60)", {
  skip_if_not(file.exists(databaseLocation), "PROFOUND_DB does not point to the database")
  skip_on_cran()
  setDB(databaseLocation)
  expect_equal(getVariables("MODIS_MOD15A2", quality = TRUE), c(fpar_percent = "fpar_qc", lai = "lai_qc"))
  expect_equal(getVariables("MODIS_MOD13Q1", quality = TRUE), c(ndvi16 = "ndvi16_qc", evi16 = "evi16_qc"))
  expect_equal(unname(getVariables("MODIS_MOD09A1", quality = TRUE)), rep("refl_qc", 7))
  expect_equal(unname(getVariables("FLUX", quality = TRUE)), c("neeCutRef_qc", "neeVutRef_qc"))
})

test_that("getData(quality =) filters all MODIS variables with flags (#60)", {
  skip_if_not(file.exists(databaseLocation), "PROFOUND_DB does not point to the database")
  skip_on_cran()
  setDB(databaseLocation)
  x <- suppressMessages(getData("MODIS", "collelongo", quality = 0))
  expect_equal(sum(x$lai_qc > 0 & !is.na(x$lai), na.rm = TRUE), 0)
  expect_equal(sum(x$refl_qc > 0 & !is.na(x$reflB01_percent), na.rm = TRUE), 0)
  x <- expect_warning(suppressMessages(getData("MODIS_MOD13Q1", "soro", quality = 0)), NA)
  expect_equal(sum(x$ndvi16_qc > 0 & !is.na(x$ndvi16), na.rm = TRUE), 0)
  expect_true("lai_qc" %in% names(suppressMessages(getData("MODIS", "soro", variables = "lai"))))
  # datasets without flags and requested variables without values left give a warning
  expect_warning(suppressMessages(getData("TREE", "soro", quality = 0)), "no quality flags")
  expect_warning(suppressMessages(getData("CLIMATE_LOCAL", "soro", variables = "tmax_degC", quality = 0, decreasing = TRUE,
                                          period = c("2000-01-01", "2000-01-03"))), "No values for tmax_degC")
  expect_warning(suppressMessages(getData("CLIMATE_LOCAL", "soro", quality = 0, decreasing = TRUE, period = c("2000-01-01", "2000-01-03"))),
                 "increase with quality")
  # the default direction keeps the good values of CLIMATE_LOCAL (flags increase with quality)
  x <- suppressMessages(getData("CLIMATE_LOCAL", "hyytiala", variables = "tmax_degC", quality = 0.5))
  expect_true(all(x$tmax_qc[!is.na(x$tmax_degC)] >= 0.5))
  expect_gt(sum(!is.na(x$tmax_degC)), 6000)
  # variables that are empty in the database itself are not reported when only quality is given
  collectWarnings <- function(expr){ w <- NULL
    withCallingHandlers(suppressMessages(expr), warning = function(c){ w <<- c(w, conditionMessage(c)); invokeRestart("muffleWarning") })
    w }
  expect_false(any(grepl("No values", collectWarnings(getData("SOIL", "soro", quality = 0)))))
  expect_false(any(grepl("No values", collectWarnings(getData("CLIMATE_LOCAL", "kroof", quality = 0, period = c("2000-01-01", "2000-01-03"))))))
  w <- collectWarnings(getData("METEOROLOGICAL", "hyytiala", quality = 0, period = c("2005-01-01", "2005-01-10")))
  expect_true(any(grepl("lwInF_Wm2", w)) && !any(grepl("lwInFMDS_Wm2", w))) # lwInFMDS_Wm2 has no values in this period
})

test_that("period subsets yearly datasets by year (#61)", {
  skip_if_not(file.exists(databaseLocation), "PROFOUND_DB does not point to the database")
  skip_on_cran()
  setDB(databaseLocation)
  p <- c("2000-01-01", "2001-12-31")
  for (d in c("TREE", "STAND"))
    expect_true(all(suppressMessages(getData(d, "solling_beech", period = p))$year %in% 2000:2001))
  expect_equal(range(suppressMessages(getData("NDEPOSITION_EMEP", "soro", period = p))$year), 2000:2001)
  expect_equal(range(expect_warning(suppressMessages(getData("CO2_ISIMIP", "soro", period = p)), NA)$year), 2000:2001)
  # a period that starts within a year keeps that year
  expect_equal(min(suppressMessages(getData("NDEPOSITION_EMEP", "soro", period = c("2005-07-01", NA)))$year), 2005)
  expect_equal(max(suppressMessages(getData("NDEPOSITION_EMEP", "soro", period = c(NA, "2005-07-01")))$year), 2005)
  expect_warning(suppressMessages(getData("SOIL", "soro", period = p)), "period is ignored")
  expect_warning(suppressMessages(getData("CLIMATE_ISIMIP2B", "soro", period = c("1500-01-01", "1500-01-05"), collapse = FALSE)),
                 "No data in the requested period")
})

test_that("empty periods, site ids as strings, species and incomplete years on the synthetic database (#61, #62)", {
  old <- ProfoundData:::dbConnection()
  on.exit(do.call(ProfoundData:::dbConnection, old))
  setDB(makeTestDB())
  expect_warning(suppressMessages(getData("CLIMATE_LOCAL", "soro", period = c("1800-01-01", "1801-01-01"))),
                 "No data in the requested period")
  expect_equal(nrow(suppressMessages(getData("CLIMATE_LOCAL", "21", period = "2001-12-31"))), 1)
  expect_warning(suppressMessages(getData("CLIMATE_LOCAL", "soro", species = "fasy")), "species is ignored")
  p <- c("2000-12-01", "2001-12-31")
  x <- expect_message(summarizeData("CLIMATE_LOCAL", "soro", by = "year", period = p), "2000 (31 of 366 days)", fixed = TRUE)
  p2001 <- sum(suppressMessages(getData("CLIMATE_LOCAL", "soro", period = c("2001-01-01", "2001-12-31")))$p_mm)
  expect_equal(x$p_mm, c(NA, p2001))
  expect_equal(suppressMessages(summarizeData("CLIMATE_LOCAL", "soro", by = "total", period = p))$p_mm, p2001)
})

test_that("summaries give NA for incomplete years and missing values (#62)", {
  dates <- seq(as.Date("2001-12-01"), as.Date("2002-12-31"), by = "day")
  data <- data.frame(site = "kroof", site_id = 1, date = format(dates), year = as.integer(format(dates, "%Y")),
                     p_mm = 1, tmean_degC = 10)
  x <- expect_message(ProfoundData:::summarizePROFOUND.CLIMATE(data, by = "year"), "2001 (31 of 365 days)", fixed = TRUE)
  expect_equal(x$p_mm, c(NA, 365))
  x <- suppressMessages(ProfoundData:::summarizePROFOUND.CLIMATE(data, by = "total"))
  expect_equal(x$p_mm, 365)
  expect_equal(x$year, "2002-2002")
  data$p_mm[300] <- NA
  expect_equal(suppressMessages(ProfoundData:::summarizePROFOUND.CLIMATE(data, by = "year"))$p_mm, c(NA_real_, NA_real_))
})

test_that("summarizeData() for FLUX without Se and Jointunc and with incomplete days (#62)", {
  skip_if_not(file.exists(databaseLocation), "PROFOUND_DB does not point to the database")
  skip_on_cran()
  setDB(databaseLocation)
  x <- suppressMessages(summarizeData("FLUX", "bily_kriz", by = "year"))
  expect_false(any(grepl("Se_|Jointunc", names(x))))
  expect_false(anyNA(x$neeVutRef_tCha1))
  x <- suppressMessages(summarizeData("FLUX", "bily_kriz", by = "day", period = c("2008-12-30", "2008-12-31")))
  expect_equal(is.na(x$neeVutRef_gCm2), c(FALSE, TRUE))
})
