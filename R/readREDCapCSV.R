#' read REDCap data file and return data.frame
#' 
#' Reads a CSV file exported from REDCap and returns a table with one row per 
#' participant with registered tubes and accompanying data.
#' @param REDCap_file path to file storing the REDCap export data
#' @param dateformat how dates are stored within the REDCap file. Uses the notation of parse_datetime(). Default: %Y-%m-%d %H:%M
#' @return data.frame with the parsed data
#' @seealso [parse_datetime()]
#' @export
#' @examples
#' pilotStudyFile <- "./REDCapData/pilot_data.csv"
#' readREDCapCSV(pilotStudyFile, dateformat = "%d.%M.%Y %H:%M")
#'  

readREDCapCSV <- function(REDCap_file, dateformat = "%Y-%m-%d %H:%M"){
  
  
  # read rawdata
  raw <- read.table(file = REDCap_file, 
                    sep = ",", 
                    stringsAsFactors = F,
                    header = T,
                    encoding = "UTF-8") %>% 
    filter(!is.na(bsp_f_07_bc_id) # eliminate entries that don't have a blue tube (i.e. no tubes)
    )
  
  # encoding might include a BOM, which can be read by R under windows.
  # make sure that the BOM will not become part of the column name
  if(colnames(raw)[1] %in% c("X.U.FEFF.record_id")){# , "ï..record_id", "﻿..record_id")){
    colnames(raw)[1] <- "record_id"  
  }
  
  
  # parse data
  parsed <- raw %>% 
    # adapt names
    mutate(study_id       = as.character(record_id),
           study_centre   = as.factor(redcap_data_access_group),
           labstaff       = as.character(bsp_f_labstaff),
           sample_weight  = as.numeric(bsp_f_04),
           barcode_blue   = as.character(bsp_f_07_bc_id),
           barcode_orange = as.character(bsp_f_08_bc_id),
           barcode_green  = as.character(bsp_f_09_bc_id),
           barcode_purple = as.character(bsp_f_10_bc_id),
           barcode_grey1  = as.character(bsp_f_11_bc_id),
           barcode_grey2  = as.character(bsp_f_12_bc_id),
           barcode_grey3  = as.character(bsp_f_13_bc_id),
           barcode_grey4  = as.character(bsp_f_14_bc_id),
           pH_temperature = as.numeric(gsub(",", ".", bsp_f_18)),
           pH_value       = as.numeric(gsub(",", ".", bsp_f_19)),
           processing_started  = parse_datetime(bsp_f_01_start, format = dateformat),
           processing_finished = parse_datetime(bsp_f_15, format = dateformat)
    ) %>% 
    # remove old variables
    select(starts_with("study"), 
           "labstaff",
           "sample_weight",
           starts_with("barcode"), 
           starts_with("pH"), 
           starts_with("proc")
    ) %>%
    # include additional variables for later use
    mutate(sample_weight   = NA*numeric(length = nrow(raw)),
           pH_value        = NA*numeric(length = nrow(raw)),
           pH_temperature  = NA*numeric(length = nrow(raw)),
           water_content_1 = NA*numeric(length = nrow(raw)),
           water_content_2 = NA*numeric(length = nrow(raw)))
  
  return(parsed)    
}
