#' read water content data
#' 
#' Imports a CSV file containing data from water content measurements (wet weight, dry weight and difference).
#' Returns a data.frame of water content.
#' @param waterData_path path to CSV file containing the water content data
#' @param sep column separator used in the file (default: tabulator)
#' @return data.frame with the parsed data
#' @export
#' @examples
#' # import water data
#' waterData <- readWaterData(waterData_path)
#'  

readWaterData <- function(waterData_path, sep = "\t"){
  
  # import water data 
  waterData_table <- read.csv(waterData_path, 
                              header = TRUE,
                              sep = sep,
                              stringsAsFactors = TRUE) |> 
    mutate(study_id = as.character(study_id),
           tube_id = as.character(tube_id),
           date_lyo = parse_date(as.character(date_lyo), "%d.%m.%Y")) |> 
    select(tube_id, 
           tube_type,
           study_id,
           weight_empty_g,
           weight_full_wet_g,
           weight_full_dry_g,
           weight_wet_g,
           weight_dry_g, 
           date_lyo, 
           duration_h, 
           water_cont)
  
  # filter rows without a tube_id
  waterData_table <- waterData_table |> 
    filter(!is.na(tube_id))
  
  return(waterData_table)
}

