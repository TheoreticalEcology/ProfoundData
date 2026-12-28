# ProfoundData 0.3.1

## Bug fixes

- browseData(): listing the sites of a dataset, the datasets of a site or the extended overview (collapse = FALSE) took one to several minutes; now it takes about a second (#80).
- browseData("TREESPECIES") returns the table of tree species (also with site, before: 0), and the tables of single species (e.g. browseData("TREE_fasy")) return the sites with data; before, both stopped after a few minutes with "undefined columns selected". getData("TREESPECIES") now points to browseData(), and browseData("DATASETS", site = "soro") says how to list the datasets of a site (#80).
- getData(), plotData() and summarizeData(): for the climate datasets CLIMATE_ISIMIP2B, CLIMATE_ISIMIP2BLBC and CLIMATE_ISIMIPFT, forcingCondition without forcingDataset stopped with "Invalid dataset"; now the data of all forcing datasets with this condition are used. If a value of forcingDataset or forcingCondition does not exist for the dataset, the error now names the argument and, where there are any, the available values (#80).
- reportDB() no longer gives warnings about a changed working directory, the vignette title and the deprecated pandoc option --mathjax (#80).

## Documentation

- ?browseData says that the site descriptions are read with getData() (#63), and ?reportDB gives a realistic run time (#80).
- ?getData explains the format of timestampStart and timestampEnd in the half-hourly datasets (#80).

# ProfoundData 0.3.0

This release brings the package back to CRAN and adapts it to version 0.3 of the PROFOUND database (doi:10.5880/PIK.2020.006). Most changes fix errors in how data are read, filtered, summarized, plotted and exported. Some of them change results or make calls stop that worked in 0.2.1; these are marked **Breaking** below. Known problems in the contents of database version 0.3 are listed in ?ProfoundData.

## Major changes

- summarizeData(): yearly FLUX values in tC/ha were 10 times too large and are now correct (#37). Years only partly covered by period are now NA instead of partial sums, missing values are no longer summed as 0, and by = "total" is the mean annual value over complete years (#62). The FLUX columns Se and Jointunc are no longer returned, because their sums over time are not the uncertainty of the summed fluxes; they remain available from getData() (#62). Values of by that a dataset does not support now give an error (#54). **Breaking:** yearly and total values differ from 0.2.1, and unsupported values of by stop.
- getData(quality = ): for CLIMATE_LOCAL, whose flags increase with quality, the best instead of the worst values are kept by default (new default decreasing = NULL uses the direction of the dataset's flags). MODIS lai, ndvi16, evi16 and reflectances are now filtered as well, and getData(variables = ) returns their flags (#60). quality must be a single number and decreasing TRUE or FALSE. **Breaking:** different values are kept for CLIMATE_LOCAL and MODIS, and other values of quality stop.
- getData() and plotData(): period now also subsets the yearly datasets TREE, STAND, NDEPOSITION_EMEP, CO2_ISIMIP and NDEPOSITION_ISIMIP2B, keeping every year that overlaps the period (#61). In getData(), plotData(), browseData() and summarizeData(), period must have the form "YYYY-MM-DD" with one or two dates (#53). **Breaking:** yearly datasets return fewer years when period is given, and other formats of period stop.
- plotData(aggregated = "month") aggregates per month of each year and "day" per date; before, they pooled each calendar month and each day of the month across all years (#54). **Breaking:** these plots differ from 0.2.1.
- The database is opened read-only. Without a registered database, data functions stop with a message pointing to setDB() instead of opening a file dialog (#53). downloadDatabase() needs location in non-interactive sessions (#45), and writeSim2netCDF() needs folder (#51). **Breaking:** such calls without a registered database, location or folder stop.
- The variable rad_Jcm2day is renamed rad_Jcm2 (#26). browseData("DATASETS") no longer lists the site-specific tables (#46), and queryDB() returns an empty data frame with a message instead of an error when no rows match (#55). **Breaking:** code using rad_Jcm2day or relying on the queryDB() error needs to be adapted.

## Bug fixes

- getData() and plotData(): invalid values of quality were silently ignored or applied inconsistently (#60); site ids given as strings (e.g. "21") now work; warnings now point out when period is ignored (SOIL), species is ignored, quality is given for a dataset without flags, or a period or filter leaves no data (#60, #61).
- summarizeData(dataset = "FLUX", by = "day") returned missing or wrong dates (#46), and FLUX days with fewer than 48 half-hourly values are now NA (#62); summarizeData(mode = "overview") failed for variables without values, such as air pressure at some sites (#69).
- plotData(): half-hourly data (FLUX, METEOROLOGICAL, SOILTS, ATMOSPHERICHEATCONDUCTION) gave a wrong mean for the last day of the period; ISIMIP climate data with several forcing conditions stopped with "Missing date!" when one condition had no data; aggregated = "date" now also works for daily and MODIS data; graphical settings are restored after TREE and STAND plots (#51, #54).
- browseData() now shows the site-specific metadata and data policy of STAND, TREE, SOIL and CLIMATE_LOCAL, which were missing because of wrong site ids in the database (#66, #67).
- writeSim2netCDF(): the latitude was stored as an integer, some species were labelled wrongly, comments were written as "NA", file names used the wrong years, the unit of cvegag and cvegbg was wrong, and TRUE was returned even when no file was written (#46, #52). Species, disturbance and variable codes of the ISIMIP2b forest protocol that were rejected are now accepted; file names, time axis and attributes still differ from the protocol (#68). Tibbles are accepted, all column names are checked before any file is written, and no partly written files are left after an error (#52, #55).
- Database access: connections were left open after queries (#46); a moved or deleted database was replaced by an empty file, and setDB() accepted any file with "sqlite" in its path; it now checks that the file is a PROFOUND database (#53). Error messages now give the reason when a query fails, for example an invalid site (#46, #51).
- downloadDatabase() failed on standard setups (wrong unzip path, 60 s timeout, external unzip program); it now asks before downloading into the working directory, can skip an existing database (new argument overwrite) and deletes the zip file. reportDB() wrote into the package library; it now writes to tempdir() by default and returns the path of the report (#45).

## Other changes

- citation("ProfoundData") cites the published data paper (Reyer et al. 2020, Earth System Science Data) and names the data licence correctly (CC BY-NC 4.0) (#44).
- The vignettes are rebuilt with database version 0.3, with updated links (#47); a formula for relative humidity in the PROFOUNDdatabase vignette is corrected (#63).
- Dependencies: tcltk, BayesianTools and sqldf are no longer needed, pander is suggested for reportDB(), and R >= 3.5.0 and RNetCDF >= 2.0-3 are required (#44, #45, #46, #55).
- Links point to the TheoreticalEcology repository and website, help pages describe return values, and CRAN check NOTEs are fixed (#44).
- Tests of the main functions run on a small synthetic database, so that they also run without the PROFOUND database (#55).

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



