# Site-specific metadata and policy are shown although SOURCE_SITES_master has site_id 99 for all rows
# in database 0.3 (#66, #67)

test_that("site-specific metadata views do not lose rows through SOURCE_SITES_master (synthetic database)", {
  old <- ProfoundData:::dbConnection()
  on.exit(do.call(ProfoundData:::dbConnection, old))
  db <- makeTestDB()
  conn <- RSQLite::dbConnect(RSQLite::SQLite(), db)
  meta <- data.frame(variable = c("record_id", "foliageBiomass_kgha"), type = c("INTEGER", "REAL"),
                     units = c("adimensional", "kg ha-1"), description = c("Record ID", "Foliage biomass"))
  RSQLite::dbWriteTable(conn, "METADATA_STAND", meta)
  RSQLite::dbWriteTable(conn, "METADATA_STAND_master", meta)
  RSQLite::dbWriteTable(conn, "METADATA_STAND_SITES_master",
                        data.frame(variable = "foliageBiomass_kgha", site_id = 21L, comments = "litterfall"))
  RSQLite::dbWriteTable(conn, "SITESID_master", data.frame(site_id = 21L, site = "soro"))
  RSQLite::dbWriteTable(conn, "SOURCE_master", data.frame(site_id = 99L, dataset = "STAND", source = "provider"))
  RSQLite::dbWriteTable(conn, "SOURCE_SITES_master", data.frame(site_id = 99L, dataset = "STAND", source = "provider"))
  # same structure as the views in the PROFOUND database
  RSQLite::dbExecute(conn, "CREATE VIEW METADATA_STAND_21 AS SELECT foo.variable AS variable, bar.site AS site,
    foo.site_id AS site_id, foo.type AS type, foo.units AS units, foo.description AS description,
    foo.comments AS comments, spam.source AS source FROM (SELECT METADATA_STAND_SITES_master.variable,
    METADATA_STAND_SITES_master.site_id, METADATA_STAND_master.type, METADATA_STAND_master.units,
    METADATA_STAND_master.description, METADATA_STAND_SITES_master.comments FROM METADATA_STAND_SITES_master
    INNER JOIN METADATA_STAND_master ON METADATA_STAND_SITES_master.variable = METADATA_STAND_master.variable
    WHERE METADATA_STAND_SITES_master.site_id = '21' UNION SELECT variable, 21 AS site_id, type, units,
    description, NULL AS comments FROM METADATA_STAND_master WHERE variable = 'record_id') AS foo
    INNER JOIN SITESID_master AS bar ON foo.site_id = bar.site_id
    INNER JOIN (SELECT site_id, source FROM SOURCE_SITES_master WHERE dataset='STAND') AS spam ON foo.site_id = spam.site_id")
  expect_equal(nrow(RSQLite::dbGetQuery(conn, "SELECT * FROM METADATA_STAND_21")), 0)
  RSQLite::dbDisconnect(conn)
  setDB(db)

  x <- browseData(dataset = "METADATA_STAND", site = "soro")
  expect_equal(x$variable, c("record_id", "foliageBiomass_kgha"))
  expect_equal(x$comments[2], "litterfall")
  expect_true(all(is.na(x$source)))

  # a database with correct site ids is read through the view unchanged
  conn <- RSQLite::dbConnect(RSQLite::SQLite(), db)
  RSQLite::dbExecute(conn, "UPDATE SOURCE_SITES_master SET site_id = 21")
  RSQLite::dbDisconnect(conn)
  x <- browseData(dataset = "METADATA_STAND", site = "soro")
  expect_equal(nrow(x), 2)
  expect_equal(unique(x$source), "provider")
})

test_that("site-specific metadata and policy are complete in the PROFOUND database", {
  skip_if_not(file.exists(databaseLocation), "PROFOUND_DB does not point to the database")
  old <- ProfoundData:::dbConnection()
  on.exit(do.call(ProfoundData:::dbConnection, old))
  setDB(databaseLocation)
  x <- browseData(dataset = "METADATA_STAND", site = "solling_spruce")
  expect_gt(nrow(x), 0)
  expect_match(x$comments[x$variable == "foliageBiomass_kgha"], "litterfall")
  expect_true(all(c("TREE", "STAND", "SOIL", "CLIMATE_LOCAL") %in%
                    browseData(dataset = "POLICY", site = "solling_spruce")$dataset))
  expect_gt(nrow(browseData(dataset = "METADATA_CLIMATE_LOCAL", site = "hyytiala")), 0)
  expect_equal(unique(browseData(dataset = "METADATA_CLIMATE_LOCAL", site = "le_bray")$source), "FLUXNET")
})
