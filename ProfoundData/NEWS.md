# ProfoundData 0.3.0

## Breaking changes

Some calls that worked in 0.2.1 now stop with an error, and some results differ; details in the entries below.

- writeSim2netCDF() needs folder (#51)
- getData(), plotData(), browseData() and summarizeData(): period must have the form "YYYY-MM-DD" (#53); getData() and plotData(): quality must be a single number
- the database is opened read-only, and data functions stop instead of opening a file dialog when no database is registered (#53); downloadDatabase() needs location in non-interactive sessions (#45)
- getData(quality = ) keeps the best instead of the worst values of CLIMATE_LOCAL by default, and also filters MODIS lai, ndvi16, evi16 and reflectances (#60)
- period is applied to TREE, STAND, NDEPOSITION_EMEP, CO2_ISIMIP and NDEPOSITION_ISIMIP2B (#61)
- summarizeData(): yearly FLUX values in tC/ha are 10 times smaller (corrected, #37), FLUX Se and Jointunc are no longer returned (#62), partly covered years are NA and by = "total" is the mean over complete years (#62), unsupported values of by give an error (#54), rad_Jcm2day is renamed rad_Jcm2 (#26)
- plotData(aggregated = "month") and "day" aggregate per month of each year and per date (#54)
- browseData("DATASETS") no longer lists the site-specific tables (#46); queryDB() returns an empty data frame instead of an error when no rows match (#55)

## Minor changes

- renamed the variable rad_Jcm2day to rad_Jcm2 (#26)
- updated DOI and download links to database version 0.3 (#37)
- minor change to plotting TREE variables
- citation("ProfoundData") cites the published data paper (Reyer et al. 2020, Earth System Science Data) (#44)
- links in DESCRIPTION and help pages point to the TheoreticalEcology repository and website (#44)
- tcltk and BayesianTools are no longer dependencies (#44)
- fixes for CRAN check NOTEs (LazyData, help links) and return values added to help pages (#44)
- downloadDatabase() asks before downloading into the working directory (otherwise needs location), skips an existing database (new argument overwrite) and deletes the zip file (#45)
- reportDB() writes to tempdir() by default, returns the path of the report and needs the package pander (#45)
- requires R >= 3.5.0 (#45)
- vignettes rebuilt with database version 0.3: published data paper cited, outdated links updated (also those printed from the database tables); their sources in data-raw/ read the database path from PROFOUND_DB (#47)
- ?ProfoundData lists known problems of the contents of database version 0.3 that are not yet corrected in the database (#40, #42, #65, #66, #70, #71, #72)
- citation("ProfoundData") names the data licence correctly as CC Attribution-NonCommercial 4.0 (was "CC Attribution 4.0")
- writeSim2netCDF() has no default for folder (was "ISI-MIP" in the working directory); calls without folder now fail (#51)
- getData(), plotData() and summarizeData() report the reason when a query cannot be parsed (e.g. an invalid site) instead of "Could not parse the query" (#51)
- setDB() checks that the file is a PROFOUND database (tables OVERVIEW and SITES), says whether the path is not a single string, does not exist or is a folder, accepts any file name and stores the absolute path; without a path it opens a file dialog only in interactive sessions (#53)
- the database is opened read-only (queryDB() can no longer change it); data functions stop with a message pointing to setDB() if no database is registered (instead of opening a file dialog) or if the registered file no longer exists (#53)
- getData(), browseData(), plotData() and summarizeData() check that dataset, site and the forcing and species options are single values and that period has the form "YYYY-MM-DD" with one or two dates, before querying the database (#53)
- queryDB() returns an empty data frame with a message when the query returns no rows (was an error) (#55)
- sqldf is no longer a dependency (#55)
- writeSim2netCDF() help: comments that are NA or empty are not written to the file (#55)
- tests of the main functions on a small synthetic database, so that they also run without the PROFOUND database (#55)
- messages say "Reading data" instead of "Downloading data" and point to browseData() instead of internal functions; dead code and the unused internal function getSiteDescription() removed (#55)
- browseData() shows the site-specific metadata and data policy of STAND, TREE, SOIL and CLIMATE_LOCAL, which were missing because of wrong site ids in database version 0.3 (#66); their source is shown as NA (#67)
- plotData(aggregated = "month") and aggregated = "day" now aggregate per month of each year and per date; before, they pooled the values of each calendar month (12 values) and of each day of the month (31 values) across all years. aggregated = "date" now also works for daily and MODIS data, and invalid values give an error (#54)
- summarizeData() gives an error for values of by that a dataset does not support (by = "total" for TREE, by = "day" except for FLUX); before, it silently returned the yearly summary (#54)
- getData() and plotData() warn when quality is given for a dataset without quality flags and when a variable has no values left after filtering; the help says which datasets and sites have flags and in which direction they increase (#60)
- getData() warns that period is ignored for SOIL; getData() and plotData() warn that species is ignored for datasets without species; a period without data gives a warning; site ids given as strings (e.g. "21") work (#61)
- summarizeData(dataset = "FLUX") no longer returns the standard errors (Se) and joint uncertainties (Jointunc), also with mode = "overview": summed over time, they are not the uncertainty of the summed fluxes. They remain available from getData() (#62)
- TRUE and FALSE instead of T and F in code and tests
- PROFOUNDdatabase vignette: the saturation vapour pressure for relative humidity is the mean of es(tmax) and es(tmin), as used in the database (was given as half their difference) (#63)

## Bugfixes

- getData(quality = ) and plotData(quality = ) kept the worst values of CLIMATE_LOCAL by default, whose flags increase with quality; the new default decreasing = NULL uses the direction of the dataset (FALSE for CLIMATE_LOCAL, TRUE otherwise); explicitly given values of decreasing work as before
- getData() and plotData() accepted any value of quality: quality = "good" was ignored and quality = c(0, 1) alternated between both thresholds over the rows; quality must now be a single number and decreasing TRUE or FALSE
- writeSim2netCDF() rejected the species codes pipi (Pinus pinaster, the species at le_bray), bepu, soau, psme, qupu, abal and c3gr, the disturbance codes fi, wi, ins, dr, graz and dis, and the variable name intercep of the ISIMIP2b forest protocol (intercept still works), and named harvstemno "by natural management"; file names, time axis and attributes still differ from the protocol (#68)
- summarizeData(dataset = "FLUX") returned yearly fluxes in tC/ha that were 10 times too large (#37)
- downloadDatabase(): wrong unzip path, 60 s timeout and dependence on an external unzip program (#45)
- plotData() restores par() for TREE and STAND with several species (#51)
- plotData() for half-hourly data (FLUX, METEOROLOGICAL, SOILTS, ATMOSPHERICHEATCONDUCTION) computed the daily mean of the last day of the period mostly from values of the first day, and warned that zoo index entries are not unique (#54)
- plotData() for ISIMIP climate data with several forcing conditions stopped with "Missing date!" when one condition had no data in the period; it now warns and plots the other conditions (#54)
- summarizeData(mode = "overview") stopped with "replacement has 6 items, need 8" when a variable had no values (air pressure at kroof, solling_beech and solling_spruce); such variables now get NA and obs = 0 (#69)
- getData(quality = ) did not filter lai (MODIS_MOD15A2), ndvi16 and evi16 (MODIS_MOD13Q1) and the reflectance bands reflB01 to reflB07 (MODIS_MOD09A1, flag refl_qc), and getData(variables = ) did not return their flags (#60)
- getData() and plotData() ignored period for TREE, STAND and NDEPOSITION_EMEP, and for CO2_ISIMIP and NDEPOSITION_ISIMIP2B with a warning; yearly datasets are now subset by year, keeping every year that overlaps the period (#61)
- summarizeData() summed or averaged years that were only partly covered by period (e.g. December alone as an annual precipitation) and summed missing values as 0; such years are now NA with a message, a missing value within a year gives NA, FLUX days with fewer than 48 half-hourly values are NA with by = "day", and by = "total" is the mean annual value over the complete years (#62)
- getData() examples: site "le_bray" and the comments on collapse corrected (#51)
- reportDB() wrote intermediate files into the package library (#45)
- summarizeData(dataset = "FLUX", by = "day") returned missing or wrong dates (day and month swapped) (#46)
- writeSim2netCDF() stored the latitude as integer, labelled piab and hawo with wrong species names, wrote the attribute "unit" instead of "units", returned TRUE when no file was written, and warned that the argument large of RNetCDF::create.nc() is deprecated (files are written in the 64-bit offset format as before; requires RNetCDF >= 2.0-3); the example now writes its files (#46)
- browseData(dataset = "DATASETS") also listed the site-specific tables (#46)
- database queries left a connection open; queryDB() now also disconnects after a failed query and gives a clean error message (#46, #53)
- reportDB() used the large plot size for ATMOSPHERICHEATCONDUCTION (#46)
- writeSim2netCDF() wrote comment1 and comment2 as "NA" unless given for every column; now also one string for all files or one per output variable; other lengths return FALSE (#52)
- writeSim2netCDF() rejected tibbles, failed unclearly without output variables or with an invalid DBH class (e.g. dbh_fasy_x10), and wrote files before finding an invalid column name (#52)
- writeSim2netCDF() took the years in the file name from the first and last row instead of the time range, left the file open after a failed write, and used the unit "kg C m2" for cvegag and cvegbg (now "kg m-2") (#52)
- a deleted or moved database was replaced by an empty file at the registered path, and setDB() accepted any existing file with "sqlite" in its path (#53)
- a period of three or more dates returned the full time series, and a period in another format failed with an unclear as.Date() error (#53)
- writeSim2netCDF() left partly written files in the folder when RNetCDF failed while writing; now no files are left (#55)
- smaller fixes: "+" is now removed from dataset and species names, plotData() refuses SITEDESCRIPTION, getData() gives "Could not fetch the query" instead of "subscript out of bounds", and the warning about non-existing variables separates them with commas (#46)

# ProfoundData 0.2.1 

small updates and improvement of user-experience

# ProfoundData 0.2.0 

## Modifications to adapt to new ProfoundData database version (v0.2.0) 

## New function(s)

* reportDB to create a site-by-site report of all avalaible data

## New options for existing functions

- summarizeData now also works for the FLUX dataset. 
  
- new option *mode* for summarizeData with two possible values: data and overview.

## Other changes

* Information of the DB connection is no longer stored as a variable in the package environment,
but as an option relying on the [settings R-package](https://cran.r-project.org/package=settings). Thus, there is a new package dependency.

* The package vignette has been restructured and its content distributed into three different documents: profoundData.html, PROFOUNDdatabase.html and PROFOUNDsites.html. The latter must be created by the user with the function reportDB.


# v0.1.6 - Release Notes

## Modifications to adapt to new PROFOUND database version (v0.1.12)

## New function(s)

* New function getDB to return information on the connection to the database

## New options for exisiting function

* New options for plotData/getData to do more specific queries:
    - species
    - quality
    - variables
    - forcingDataset, forcingConditions
    
* SITEDESCRIPTION is accessible through getData, not browseData.


# v0.1.5 - Release Notes

## Modifications to adapt to new ProfoundData database version (v0.1.11) 

## New function(s)

* summarizeData to summarize climatic datasets and TREE data
* queryDB to pass self-defined queries to the database
* New options for browseData to access
  - data policy
  - data source
  - sites description
  
# v0.1.3 - Release Notes

## Modifications to adapt to new ProfoundData database version (v0.1.9) 

## New options for exisiting functions

* New options for plotData and more datasets
* browseData integrates previous getFunctions and allows, besides previous options, to access VERSION and METADATA
* New option in getData to download the SITES


# v0.1.2 - Release Notes

## Minor modifications

* Corrected small bugs and typos.

* Format options for new datasets in the DB.

# v0.1.1 - Release Notes

## First package release



