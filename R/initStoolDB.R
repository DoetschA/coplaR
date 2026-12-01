#' Initialize database files for stool samples DB
#' 
#' Checks if DB files are already present under the specified file names. 
#' If not, new ones are created and populated with empty data.frames
#' 
#' Note that the factor levels should be defined elsewhere and passed to this function
#' 
#' @param participantDataFile path to file storing participant data
#' @param tubeDataFile path to file storing tube data
#' @param rackDataFile path to file storing rack (=box) metadata
#' @param study_centre_levels levels to be used for the study centres
#' @param tube_type_levels levels to be used for tube types
#' @param color_levels levels of tube colors
#' @param study_phase_levels levels of the study phase
#' @param status_levels levels of tube status in the DB
#' @param errorcode_levels levels of implemented errorcodes
#' @param tubepos_levels possible tube positions in rack
#' @param rackpos_levels possible rack positions in the freezer rack
#' @export
#' @examples
#' initStoolDB("stoolDB/participantData.rds", "stoolDB/tubeData.rds", "stoolDB/rackMetadata.rds")
#' 

initStoolDB <- function(participantDataFile, tubeDataFile, rackDataFile,
                        study_centre_levels, tube_type_levels, color_levels,
                        study_phase_levels, status_levels, errorcode_levels,
                        tubepos_levels, rackpos_levels){
  
  # data.frame for participants
  newParticipantData <- data.frame(
    study_id            = character(),
    study_centre        = factor(levels = study_centre_levels),
    study_phase         = factor(levels = study_phase_levels),
    barcode_blue        = character(),
    barcode_orange      = character(),
    barcode_green       = character(),
    barcode_purple      = character(),
    barcode_grey1       = character(),
    barcode_grey2       = character(),
    barcode_grey3       = character(),
    barcode_grey4       = character(),
    processing_started  = POSIXct(),
    processing_finished = POSIXct(),
    sample_weight       = numeric(),
    pH_value            = numeric(),
    pH_temperature      = numeric(),
    water_content_1     = numeric(),
    water_content_2     = numeric()
  )
  
  # data.frame for tubes
  newTubeData <- data.frame(
    tube_id             = character(),
    color               = factor(levels = color_levels),
    tube_type           = factor(levels = tube_type_levels),
    date_processed      = POSIXct(),
    date_stored         = POSIXct(),
    date_used           = POSIXct(),
    status              = factor(levels = status_levels),
    errorcode           = factor(levels = errorcode_levels),
    rack_id             = character(),
    tube_position       = factor(levels = tubepos_levels),
    freezer_rack_id     = character(),
    study_id            = character(),
    study_centre        = factor(levels = study_centre_levels),
    labstaff_processing = character(),
    study_phase         = factor(levels = study_phase_levels)
  )
  
  # data.frame for racks
  newRackMetadata <- data.frame(
    rack_id         = character(),
    rack_name       = character(),
    color           = factor(levels = color_levels),
    freezer_rack_id = character(),
    nTubes          = numeric(),
    rackpos         = factor(levels = rackpos_levels)
  )
  
  # check if DB files exists and create empty ones if not
  if(!file.exists(participantDataFile)){
    saveRDS(newParticipantData, participantDataFile)
  } else {
    warning(paste0("Existing participant data found in ", participantDataFile, "\n"))
  }
  
  if(!file.exists(tubeDataFile)){
    saveRDS(newTubeData, tubeDataFile)
  } else {
    warning(paste0("Existing tube data found in ", tubeDataFile, "\n"))
  }
  
  if(!file.exists(rackDataFile)){
    saveRDS(newRackMetadata, rackDataFile)
  } else {
    warning(paste0("Existing rack data found in ", rackDataFile, "\n"))
  }
}
