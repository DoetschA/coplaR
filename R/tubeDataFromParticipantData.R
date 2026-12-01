#' Create a tube-based list from REDCap data
#' 
#' Reads REDCap data (imported before with readREDCapCSV function) and extracts tube data.
#' Tubes will be set to status 'processed' when read from file.
#' @param participantData data.frame storing the participant data
#' @return data.frame with the extracted tube data
#' @seealso [readREDCapCSV()]
#' @export
#' @examples
#' # read data
#' pilotData <- readREDCapCSV(pilotStudyFile, dateformat = "%d.%M.%Y %H:%M")
#' # create tube list
#' pilotTubes <- tubeDataFromParticipantData(pilotData)
#'  

tubeDataFromParticipantData <- function(participantData){
  tubeData <- participantData %>% 
    # make long table along tube barcodes
    pivot_longer(
      cols = starts_with("barcode"),
      names_to = "tube_type",
      values_to = "tube_id"
    ) |> 
    # remove empty barcodes (= no tube available)
    filter(!is.na(tube_id) & !(tube_id == "0"))  |>  
    # remove the string "barcode_" from tube types
    mutate(labstaff_processing = labstaff,
           tube_type = factor(substr(tube_type, 9, 14), levels = tube_type_levels)) |> 
    # add tube specific columns
    mutate(color = fct_collapse(tube_type, 
                                grey = c("grey1", "grey2", "grey3", "grey4")),
           date_processed = processing_finished,
           date_used = POSIXct(1),
           date_stored = POSIXct(1),
           status = "processed",
           errorcode = as.character(NA),
           rack_id = as.character(NA),
           tube_position = as.character(NA),
           freezer_rack_id = as.character(NA),
           labstaff_processing = labstaff       
    )  |>  
    # remove unnecessary participant specific columns
    select(!c(labstaff,
              sample_weight, 
              starts_with("pH"), 
              starts_with("processing"),
              starts_with("water")
    )) |>  
    # put tube_id column first
    select(tube_id, everything())
  
  return(tubeData)
}
