#' Function to retrieve a subset of tubes from the database.
#' 
#' Several filter criteria can be applied to select a subset of tubes from the database.
#' Criteria include tube_id, study_id, rack_id, study_centre, tube_type and status.
#' Criteria can be combined to select tubes that match multiple criteria.
#' 
#' 
#' The levels for each criterion must match the existing levels:
#' 
#' study_centre: "berlin", "bonn", "giessen", "heidelberg", "jena", "karlsruhe", "regensburg", "wien"
#' 
#' tube_type: "blue", "orange", "green", "purple", "grey1", "grey2", "grey3", "grey4"
#' 
#' status: 
#'    "processed" (tube was processed but not registered in the central storage),
#'    "stored" (tube was registered in central storage)
#'    "used" (tube was removed from storage for analysis)
#'    "error" (tube is wrong with this aliquot)
#'    
#' @param tubeDB_file path to file with tube database
#' @param showRacks also display the affected racks and mark the tubes used 
#' @param tube_id tube barcode
#' @param rack_id rack barcode
#' @param study_centre COPLANT study centre
#' @param study_id participant ID
#' @param tube_type type of tube (same as color, only that for grey there are four tubes)
#' @param status database status of the tube
#' @return data.frame of selected tubes
#' @seealso [handleTubeData()]
#' @export
#' @examples
#' # select all tubes of a certain participant
#' selectedTubesData <- getTubesForAnalysis(tubeDB_file, study_id = "1639007")
#' 
#' # select all tubes of a certain study centre that are currently registered in the storage
#' selectedTubesData <- getTubesForAnalysis(tubeDB_file, study_centre = "karlsruhe", status = "stored")
#'   

getTubesForAnalysis <- function(tubeDB_file, 
                                showRacks = FALSE,
                                tube_id = NULL,
                                rack_id = NULL, 
                                study_centre = NULL, 
                                study_id = NULL, 
                                tube_type = NULL,
                                status = NULL){
  
  # action = list, remove
  
  # load tube database
  tubeData <- readRDS(tubeDB_file)
  nTubes <- nrow(tubeData)
  
  # construct filter
  selectedTubes <- logical(length = nTubes)
  
  # if no criteria are selected, get all tubes
  if(is.null(c(tube_id, rack_id, study_centre, study_id, tube_type, status))){
    selectedTubes[] <- TRUE
  }
  
  # filter by tube_id
  if(!is.null(tube_id)){
    if(any(selectedTubes)){
      selectedTubes <- selectedTubes & (tubeData$tube_id %in% tube_id)
    } else {
      selectedTubes <- tubeData$tube_id %in%tube_id  
    }
  }
  # filter by rack_id
  if(!is.null(rack_id)){
    if(any(selectedTubes)){
      selectedTubes <- selectedTubes & (tubeData$rack_id %in% rack_id)
    } else {
      selectedTubes <- tubeData$rack_id %in% rack_id  
    }
  }
  # filter by study_centre
  if(!is.null(study_centre)){
    if(any(selectedTubes)){
      selectedTubes <- selectedTubes & (tubeData$study_centre %in% study_centre)
    } else {
      selectedTubes <- tubeData$study_centre %in% study_centre  
    }
  }
  # filter by study_id
  if(!is.null(study_id)){
    if(any(selectedTubes)){
      selectedTubes <- selectedTubes & (tubeData$study_id %in% study_id)
    } else {
      selectedTubes <- tubeData$study_id %in% study_id  
    }
  }
  # filter by tube_type
  if(!is.null(tube_type)){
    if(any(selectedTubes)){
      selectedTubes <- selectedTubes & (tubeData$tube_type %in% tube_type)
    } else {
      selectedTubes <- tubeData$tube_type %in% tube_type  
    }
  }
  # filter by status
  if(!is.null(status)){
    if(any(selectedTubes)){
      selectedTubes <- selectedTubes & (tubeData$status %in% status)
    } else {
      selectedTubes <- tubeData$status %in% status  
    }
  }
  # check if anything was selected at all
  if(!any(selectedTubes)){
    warning("No tubes were selected. Please check filter criteria!")
  }
  
  # apply filter
  outputTubeData <- tubeData[selectedTubes, ]
  
  if(showRacks){
    plotRacks(outputTubeData, show = "status")
  }
  
  return(outputTubeData)
}
  