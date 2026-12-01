# Tests for #69: summarizeData(mode = "overview") failed for variables without values

test_that("overview of a variable without values gives NA and obs = 0", {
  data <- data.frame(site = "kroof", site_id = 1, year = 2001:2003, a = c(NA, 2, 5), b = NA_real_)
  x <- ProfoundData:::startStopPROFOUND.YEARLY(data)
  expect_equal(unlist(x[x$variable == "a", c("first", "last", "min", "max", "mean", "year_first", "year_last", "obs")]),
               c(first = 2, last = 5, min = 2, max = 5, mean = 3.5, year_first = 2002, year_last = 2003, obs = 2))
  expect_true(all(is.na(x[x$variable == "b", c("first", "last", "min", "max", "mean", "year_first", "year_last")])))
  expect_equal(x$obs[x$variable == "b"], 0)
})

test_that("overview of ISIMIP climate data with an empty air pressure column works", {
  dates <- seq(as.Date("2001-01-01"), as.Date("2002-12-31"), by = "day")
  data <- data.frame(site = "kroof", site_id = 1, date = format(dates), year = as.integer(format(dates, "%Y")),
                     mo = 1, day = 1, forcingDataset = "GFDLESM2M", forcingCondition = "rcp2p6",
                     tmean_degC = 10, p_mm = 1, airpress_hPa = NA_real_)
  x <- expect_warning(ProfoundData:::startStopPROFOUND.ISIMIP(data), NA)
  expect_equal(x$obs[x$variable == "airpress_hPa"], 0)
  expect_equal(x$obs[x$variable == "p_mm"], 2)
  expect_equal(x$mean[x$variable == "p_mm"], 365)
})
