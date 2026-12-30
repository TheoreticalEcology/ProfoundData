#' @title Overview of the functions in the ProfoundData package
#' @description \if{html}{\figure{logo.svg}{options: style='float: right' alt='ProfoundData logo' width='120'}}
#' The ProfoundData R package provides functions to explore, visualize and get data from the PROFOUND database.  The development of the PROFOUND database and the ProfoundData R package was facilitated by COST Action FP1304 PROFOUND.
#'
#' A brief description of the PROFOUND database is available in the vignette 'PROFOUNDdatabase' (
#' you can open it by running this command: \code{vignette('PROFOUNDdatabase')}).
#'
#' Note: before you can use the package, you need to download the database via \code{\link{downloadDatabase}} and
#' register the database location via \code{\link{setDB}}
#'
#' Below is a list of the package's functions grouped by theme. See the package
#' vignette for more information and examples (\code{vignette('ProfoundData')}).
#' 
#' @section I. Browse the database: Functions to explore the database.
#' \itemize{
#'   \item \code{\link{browseData}} To check
#'   \itemize{
#'    \item  available sites
#'    \item  available datasets
#'    \item  available variables for a dataset
#'    \item  available datasets for a site
#'    \item  database version
#'    \item  metadata
#'    \item  policy
#'    \item  source
#'    \item  site description
#'    }
#'    \item \code{\link{summarizeData}} To obtain
#'     \itemize{
#'    \item  data overviews
#'    \item  data summaries
#'    }
#'
#' }
#'
#' @section II. Extract data: Functions to extract data. Data can be extracted for one site and one dataset at a time.
#' \itemize{
#'  \item \code{\link{getData}} To extract data
#' }
#'
#'
#' @section III. Visualize data: Functions to plot data from the database.
#' \itemize{
#'   \item \code{\link{plotData}} To plot data
#' }
#'
#' @section IV. Utilities: Miscellaneous
#' \itemize{
#'  \item \code{\link{downloadDatabase}} To download the database
#'  \item \code{\link{setDB}} To set the connection to the database
#'  \item \code{\link{getDB}} To retrieve the filepath to the database
#'   \item \code{\link{queryDB}} To pass self-defined queries
#'  \item \code{\link{reportDB}} To create a site-by-site report of the database
#'   \item \code{\link{writeSim2netCDF}} To write netCDF-files
#' }
#'
#' @section V. Known issues in database version 0.3: The following problems of
#' the database contents are not yet corrected in the database.
#' \itemize{
#'  \item STAND, solling_beech and solling_spruce: \code{foliageBiomass_kgha} is
#'  annual leaf litterfall, not standing foliage biomass
#'  (\url{https://github.com/TheoreticalEcology/ProfoundData/issues/40}).
#'  \item \code{rad_Jcm2} is 0 on 836 days (1969-2006) at solling_beech and
#'  solling_spruce (CLIMATE_LOCAL), and 0 or below 0.02 on 43 days in 2002 at
#'  le_bray (CLIMATEFLUXNET, although \code{rad_qc} is 1). Treat these values as
#'  missing (\url{https://github.com/TheoreticalEcology/ProfoundData/issues/42}).
#'  \item Site-specific sources: \code{browseData(dataset = "SOURCE", site = ...)}
#'  lists no source for TREE, STAND and SOIL, and for CLIMATE_LOCAL at six sites; the source in
#'  the site-specific metadata and data policy of these datasets is NA
#'  (\url{https://github.com/TheoreticalEcology/ProfoundData/issues/66}).
#'  \item SOILTS: the soil water content columns \code{swcFMDS1_degC} to
#'  \code{swcFMDS5_degC} are in percent, not degrees Celsius. MODIS and
#'  MODIS_MOD15A2: \code{fpar_percent} is a fraction between 0 and 1
#'  (\url{https://github.com/TheoreticalEcology/ProfoundData/issues/65}).
#'  \item FLUX, hyytiala 2007 and le_bray 2002: the daytime-partitioned
#'  \code{gppDt*} columns are 0 and the \code{recoDt*} columns are constant for the
#'  whole year. Treat these values as missing
#'  (\url{https://github.com/TheoreticalEcology/ProfoundData/issues/70}).
#'  \item CLIMATE_LOCAL: \code{tmax_degC} is above 40 at bily_kriz on three days
#'  in August and September 2002 (also in METEOROLOGICAL), and
#'  \code{relhum_percent} is 0 at hyytiala on 1996-05-17
#'  (\url{https://github.com/TheoreticalEcology/ProfoundData/issues/71}).
#'  \item SOIL: at kroof, the depths of the deepest layer are stored as text
#'  (">120") and returned as 0; at le_bray, \code{cSigma_kgm2} is returned as
#'  text (\url{https://github.com/TheoreticalEcology/ProfoundData/issues/72}).
#' }
#'
#' @author Except where indicated otherwise, the functions in this package were written by Ramiro Silveyra Gonzalez, Christopher Reyer, Florian Hartig and Mats Mahnken. Ramiro Silveyra Gonzalez was the main developer of the package. Florian Hartig is currently the maintainer. 
#' @keywords package
#' @keywords Profound DB
#' @import methods RSQLite DBI stats utils graphics RNetCDF settings
"_PACKAGE"

globalVariables(c("table_id", "DateSubset"))

# here is good place for imports
