#' @title A function to write netCDF-files
#' @description This function transforms simulation results into netCDF files based on the ISIMIP2b forest protocol
#'
#' @param df A data.frame containing in the first three columns longitude latitude
#'  and time. These columns are followed by columns containing the output variables.
#'   The columns have to be named with the output variable name as required by the 2B
#'   protocol (see Details).
#' @param modelname The name of the used forest model
#' @param GCM The climate model which created the used climate time series
#' @param RCP The RCP scenario
#' @param ses The scenario describing forest management. UMsoc equals the "nat"
#' settings and histsoc and 2005soc equal the "man" settings in the ISIMIP2a
#' protocol. Default value: "nat".
#' @param ss  "co2" for all experiments other than the sensitivity experiments
#' for which 2005co2 is explicitly written.  Note: even models in which CO2 has
#' no effect should use the co2 identifier relevant to the experiment.  Default
#' value: "co2const".
#' @param start not used; the start and end years are taken from the column time.
#' @param region the region or site of the simulation
#' @param folder The folder in which all netCDF files will be written. Required (no
#' default), e.g. \code{tempdir()}.
#' @param contact Your mail address
#' @param institution Your institution
#' @param comment1 Optional comment regarding your simulation: one string for all
#' files or one per output variable
#' @param comment2 Optional comment regarding your simulation, as comment1.
#' Comments that are NA or empty are not written to the file.
#'
#' @details
#' The function transforms your simulation output data frame into several netCDF
#' files and writes them into the indicated folder, with file names based on the naming convention of
#'  the ISIMIP2(B)-protocol (\url{https://www.isimip.org/protocol/}). Units and long names
#'  of variables will be created automatically. Variable names and species,
#'  disturbance and dbh-class codes follow Tables 37 and 38 of the ISIMIP2b
#'  protocol for regional forests (version of 31 January 2021).
#' @section Differences from the ISIMIP2b protocol:
#' The files do not fully conform to ISIMIP2b. They differ from the forest protocol and from the
#' ISIMIP instructions for preparing simulation files
#' (\url{https://www.isimip.org/protocol/preparing-simulation-files/}) in these points:
#' \itemize{
#'  \item File name: there is no identifier for the bias correction, arguments are used as given (no
#'  conversion to lower case), and the extension is \code{.nc} instead of \code{.nc4}.
#'  \item Defaults: \code{GCM = "hadgem"}, \code{ses = "nat"}, \code{ss = "co2const"} and
#'  \code{region = "Kroof"} are not identifiers of the protocol (which uses, e.g., \code{"hadgem2-es"},
#'  \code{"histsoc"}, \code{"co2"} and lower case region names).
#'  \item Format: netCDF-3 (64-bit offset) instead of compressed netCDF4 classic.
#'  \item Time steps: only annual values can be written (one row per year), while the protocol asks for daily or
#'  monthly values of some variables (e.g. gpp, evap and lai). There is no dimension for soil layers or dbh classes.
#'  \item Time axis: integer years since 1901-01-01 instead of days since 1661-01-01. The column \code{time}
#'  must therefore hold calendar years (e.g. 2001).
#'  \item Coordinates: \code{lon} and \code{lat} are stored as float and \code{time} as integer instead of
#'  double, without the attribute \code{axis}; \code{time} also has no \code{standard_name} and \code{long_name}.
#'  \item Variables: the variable in the file is named as the column (e.g. \code{cveg_fasy}, but
#'  \code{cveg-fasy} in the file name), has the attributes \code{short_field_name} and
#'  \code{long_field_name} instead of \code{long_name}, and no \code{missing_value}.
#'  \item Global attributes: the institution is written as \code{institute}, not \code{institution}.
#' }
#' @return TRUE if a file was written for every output variable, otherwise FALSE
#'  (with a message explaining the problem).
#' @example /inst/examples/writeSim2netCDFHelp.R
#' @export
#' @author Friedrich J. Bohn

writeSim2netCDF<-function(df
                          , comment1= NA
                          , comment2=NA
                          , institution= 'PIK'
                          , contact= 'isi-mip@pik-potsdam.de'
                          , modelname="formind"
                          , GCM="hadgem"
                          , RCP="rcp85"
                          , ses ="nat"
                          , ss="co2const"
                          , region="Kroof"
                          , start='1980'
                          , folder){
  force(folder) # fixes #51 (error without folder, before any other check)

  # cheque if data frame
  if (!inherits(df, "data.frame")) {
    message( paste('Error: input data must be a data.frame, not a ', class(df)[1]))
    return(FALSE)
  }
  nvar <- ncol(df) - 3
  if (nvar < 1) {
    message("Error: no output variables after the columns lon, lat and time")
    return(FALSE)
  }
  # one comment per output variable, NA written as "" (fixes #52)
  perVariable <- function(x) {
    if (length(x) == ncol(df)) x <- x[-(1:3)] # old form: one entry per column
    if (!length(x) %in% c(0, 1, nvar)) return(NULL)
    x <- rep_len(as.character(x), nvar)
    x[is.na(x)] <- ""
    x
  }
  comment1 <- perVariable(comment1)
  comment2 <- perVariable(comment2)
  if (is.null(comment1) || is.null(comment2)) {
    message("Error: comment1 and comment2 must have length 1 or one entry per output variable")
    return(FALSE)
  }

  # check all column names before writing any file
  units <- variables_long <- character(nvar)
      for( i in 4:ncol(df)){
        variable<-colnames(df)[i]
        code<-strsplit(variable,"_")[[1]]
        # swith code part 1
        {switch(code[1],
                dbh={
                  unit<-"cm"
                  variable_long<-"Mean DBH"
                },
                dbhdomhei={
                  unit<-"cm"
                  variable_long<-"Mean DBH of 100 highest trees"
                },
                hei={
                  unit<-"m"
                  variable_long<-"Stand Height"
                },
                domhei={
                  unit<-"m"
                  variable_long<-"Dominant Height"
                },
                density={
                  unit<-"ha-1"
                  variable_long<-"Stand Density"
                },
                ba={
                  unit<-"m2 ha-1"
                  variable_long<-"Basal Area"
                },
                mort={
                  unit<-"m3 ha-1"
                  variable_long<-"Volume of Dead Trees"
                },
                harv={
                  unit<-"m3 ha-1"
                  variable_long<-"Harvest by dbh-class"
                },
                stemno={
                  unit<-"ha-1"
                  variable_long<-"Remaining stem number after disturbance and management by dbh class"
                },
                vol={
                  unit<-"m3 ha-1"
                  variable_long<-"Stand Volume"
                },
                cveg={
                  unit<-"kg m-2"
                  variable_long<-"Carbon Mass in Vegetation biomass"
                },
                clitter={
                  unit<-"kg m-2"
                  variable_long<-"Carbon Mass in Litter Pool"
                },
                cvegag = {
                  unit <- "kg m-2"
                  variable_long <- "Carbon Mass in aboveground vegetation biomass"
                },cvegbg = {
                  unit <- "kg m-2"
                  variable_long <- "Carbon Mass in belowground vegetation biomass"
                },
                csoil={
                  unit<-"kg m-2"
                  variable_long<-"Carbon Mass in Soil Pool"
                },
                age={
                  unit<-"yr"
                  variable_long<-"Tree age by dbh class"
                },
                gpp={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Gross Primary Production"
                },
                npp={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Net Primary Production"
                },
                ra={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Autotrophic (Plant) Respiration"
                },
                rh={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Heterotrophic Respiration"
                },
                nee={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Net Ecosystem Exchange"
                },
                mai={
                  unit<-"m3 ha-1"
                  variable_long<-"Mean Annual Increment"
                },
                fapar={
                  unit<-"%"
                  variable_long<-"Fraction of absorbed photosynthetically active radiation"
                },
                lai={
                  unit<-"m2 m-2"
                  variable_long<-"Leaf Area Index"
                },
                species={
                  unit<-"%"
                  variable_long<-"Species composition"
                },
                evap={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Total Evapotranspiration "
                },
                intercep=, # protocol name (#68); intercept kept for compatibility
                intercept={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Evaporation from Canopy (interception) "
                },
                esoil={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Water Evaporation from Soil"
                },
                trans={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Transpiration"
                },
                soilmoist={
                  unit<-"kg m-2"
                  variable_long<-"Soil Moisture"
                },
                mortstemno={
                  unit<-"ha-1"
                  variable_long<-"Removed stem numbers by size class by natural mortality"
                },
                harvstemno={
                  unit<-"ha-1"
                  variable_long<-"Removed stem numbers by size class by management"
                },
                dist={
                  unit<-"m3 ha-1"
                  variable_long<-"Volume of disturbance damage"
                },
                nlit={
                  unit<-"g m-2 a-1"
                  variable_long<-"Nitrogen of annual Litter"
                },
                nsoil={
                  unit<-"g m-2 a-1"
                  variable_long<-"Nitrogen in Soil"
                },
                nppleaf={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Net Primary Production allocated to leaf biomass"
                },
                npproot={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Net Primary Production allocated to fine root biomass"
                },
                nppagwood={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Net Primary Production allocated to above ground wood biomass"
                },
                nppbgwood={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Net Primary Production allocated to below ground wood biomass"
                },
                rr={
                  unit<-"kg m-2 s-1"
                  variable_long<-"Root autotrophic respiration"
                },
                cleaf={
                  unit<-"kg m-2"
                  variable_long<-"Carbon Mass in Leaves"
                },
                cwood={
                  unit<-"kg m-2"
                  variable_long<-"Carbon Mass in Wood"
                },
                croot={
                  unit<-"kg m-2"
                  variable_long<-"Carbon Mass in Roots"
                },
                tsl={
                  unit<-"K"
                  variable_long<-"Temperature of Soil"
                },
                {
                  message(paste("error:colname",variable,"does not correspond to the ISIMIP2b forest protocol"))
                  return(FALSE)
                }
        )
      }
        # switch code part 2
        if (length(code)>1){
          switch(code[2],
                 total={variable_long<-paste(variable_long,"Total")},
                 fasy={variable_long<-paste(variable_long,"Fagus sylvatica")},
                 quro={variable_long<-paste(variable_long,"Quercus robur")},
                 qupe={variable_long<-paste(variable_long,"Quercus petraea")},
                 pisy={variable_long<-paste(variable_long,"Pinus sylvestris")},
                 piab={variable_long<-paste(variable_long,"Picea abies")},
                 lade={variable_long<-paste(variable_long,"Larix decidua")},
                 eugl={variable_long<-paste(variable_long,"Eucalyptus globulus")},
                 acpl={variable_long<-paste(variable_long,"Acer platanoides ")},
                 bepe={variable_long<-paste(variable_long,"Betula pendula")},
                 frex={variable_long<-paste(variable_long,"Fraxinus excelsior")},
                 poni={variable_long<-paste(variable_long,"Populus nigra")},
                 rops={variable_long<-paste(variable_long,"Robinia pseudoacacia")},
                 pipi={variable_long<-paste(variable_long,"Pinus pinaster")},
                 bepu={variable_long<-paste(variable_long,"Betula pubescens")},
                 soau={variable_long<-paste(variable_long,"Sorbus aucuparia")},
                 psme={variable_long<-paste(variable_long,"Pseudotsuga menziesii")},
                 qupu={variable_long<-paste(variable_long,"Quercus pubescens")},
                 abal={variable_long<-paste(variable_long,"Abies alba")},
                 c3gr={variable_long<-paste(variable_long,"C3 grass")},
                 hawo={variable_long<-paste(variable_long,"hard woods")},
                 fi={variable_long<-paste(variable_long,"fire")},
                 wi={variable_long<-paste(variable_long,"wind")},
                 ins={variable_long<-paste(variable_long,"insects")},
                 dr={variable_long<-paste(variable_long,"drought")},
                 graz={variable_long<-paste(variable_long,"grazing")},
                 dis={variable_long<-paste(variable_long,"diseases")},
                 domhei={},
                 height={},
                 {
                   message(paste("error:colname",variable,"does not correspond to the ISIMIP2b forest protocol"))
                   return(FALSE)
                 }
          )
        }
        # switch code part 3
        if (length(code)>2){
          class<-suppressWarnings(as.numeric(strsplit(code[3],"c")[[1]][2]))
          if(is.na(class) || class >140 || class <0 )           {
            message(paste("error:colname",variable,"does not correspond to the ISIMIP2b forest protocol"))
            return(FALSE)
          }
          variable_long<-paste(variable_long,"DBH_class_",class,"-",class+5)

        }

        units[i - 3] <- unit
        variables_long[i - 3] <- variable_long
      }

      # write netCDF files; after a failed write, remove the files written so far
      files <- character(0)
      for (j in seq_len(nvar)) {
        written <- tryCatch(write.netCDF(df
                     ,colnames(df)[j + 3]
                     ,variable_long=variables_long[j]
                     ,unit= units[j]
                     ,comment1=comment1[j]
                     ,comment2=comment2[j]
                     ,institution=institution
                     ,contact= contact
                     ,modelname=modelname
                     ,GCM=GCM
                     ,RCP=RCP
                     ,ses =ses
                     ,ss=ss
                     ,region=region
                     ,folder=folder),
                     error = function(e) {
                       message("Error: writing ", colnames(df)[j + 3], " failed: ", conditionMessage(e))
                       FALSE
                     })
        if (identical(written, FALSE)) {
          unlink(files)
          return(FALSE)
        }
        files <- c(files, written)
        }
      return (TRUE)
      }


write.netCDF<-function(df
                       ,variable
                       ,variable_long=  'precipitation'
                       ,unit= 'kg  m-2  s-1'
                       , comment1=  ""
                       , comment2=""
                       ,institution= 'PIK'
                       , contact= 'isi-mip@pik-potsdam.de'
                       ,modelname="formind"
                       , GCM="hadgem"
                       ,RCP="rcp85"
                       ,ses ="nat"
                       ,ss="co2const"
                       ,region="Kroof"
                       ,folder){
  # cheques
  if (colnames(df)[1] != "lon" || colnames(df)[2] != "lat" || colnames(df)[3] != "time") {
    message('Error: First 3 columns must be named "lon", "lat", "time".')
    return(FALSE)
  }
  if(length(unique(df$lon))>1||length(unique(df$lat))>1){
    message("Error: more than one coordinate in data")
    return(FALSE)
  }

  # filenameconstructtion
  timestep="annual"
  start<-min(df$time)
  end<-max(df$time)
  filename<-paste(modelname,GCM,RCP,ses,ss,gsub("_", "-", variable),region,timestep,start,end,sep="_")
  filename<-paste0(folder,"/",filename,".nc")
  title<-paste(modelname,GCM,RCP,ses,ss)
  #df$time<-paste0(df$time,"-01-01")


  #create file
  ncout <- RNetCDF::create.nc(filename, format = "offset64") # 64-bit offset format as in 0.2.1 (was large = TRUE)
  done <- FALSE
  on.exit({
    RNetCDF::close.nc(ncout)
    if (!done) unlink(filename) # no partly written file after a failed write
  })

  #definitions
  RNetCDF::dim.def.nc(ncout, "lon", 1)
  RNetCDF::dim.def.nc(ncout, "lat", 1)
  RNetCDF::dim.def.nc(ncout, "time", unlim=TRUE)

  # variables
  RNetCDF::var.def.nc(ncout, "lon", "NC_FLOAT", "lon")
  RNetCDF::att.put.nc(ncout, "lon", "long_name", "NC_CHAR", "longitude")
  RNetCDF::att.put.nc(ncout, "lon", "standard_name", "NC_CHAR", "longitude")
  RNetCDF::att.put.nc(ncout, "lon", "units", "NC_CHAR", "degrees_east")

  RNetCDF::var.def.nc(ncout, "lat", "NC_FLOAT", "lat")
  RNetCDF::att.put.nc(ncout, "lat", "long_name", "NC_CHAR", "latitude")
  RNetCDF::att.put.nc(ncout, "lat", "standard_name", "NC_CHAR", "latitude")
  RNetCDF::att.put.nc(ncout, "lat", "units", "NC_CHAR", "degrees_north")

  RNetCDF::var.def.nc(ncout, "time", "NC_INT", "time")
  RNetCDF::att.put.nc(ncout, "time", "units", "NC_CHAR", "years since 1901-01-01")
  RNetCDF::att.put.nc(ncout, "time", "calendar", "NC_CHAR", "standard")

  RNetCDF::var.def.nc(ncout, variable, "NC_FLOAT", c(0:2))
  RNetCDF::att.put.nc(ncout, variable, "_FillValue", "NC_FLOAT", 1.e+20)
  RNetCDF::att.put.nc(ncout, variable, "short_field_name", "NC_CHAR", variable)
  RNetCDF::att.put.nc(ncout, variable, "long_field_name", "NC_CHAR", variable_long)
  RNetCDF::att.put.nc(ncout, variable, "units", "NC_CHAR", unit)

  RNetCDF::att.put.nc(ncout, "NC_GLOBAL", "title", "NC_CHAR", title)
  RNetCDF::att.put.nc(ncout, "NC_GLOBAL", "comment1", "NC_CHAR", comment1)
  RNetCDF::att.put.nc(ncout, "NC_GLOBAL", "comment2", "NC_CHAR", comment2)
  RNetCDF::att.put.nc(ncout, "NC_GLOBAL", "institute", "NC_CHAR", institution)
  RNetCDF::att.put.nc(ncout, "NC_GLOBAL", "contact", "NC_CHAR", contact)

  # data
  RNetCDF::var.put.nc(ncout,"lon",df$lon[1],1,1)
  RNetCDF::var.put.nc(ncout,"lat",df$lat[1],1,1)
  RNetCDF::var.put.nc(ncout,"time",df$time-1901,1,length(df$time))
  RNetCDF::var.put.nc(ncout,variable,df[[variable]],c(1,1,1),c(1,1,nrow(df)))
  done <- TRUE
  filename
}


