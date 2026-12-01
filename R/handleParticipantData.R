#' Combined function for checking and updating participant data with new imports
#' 
#' Compares participant data from REDCap with current DB.
#' There are several options for handling the data:
#' *check:  data are only compared and potential errors are reported
#' *add:  data are compared and error-free new data are added to the DB
#' *update: (NOT IMPLEMENTED) existing data that may have changed is updated
#' @param participantData data.frame storing the participant data
#' @param participantDB_file path to file with participant data
#' @param action can be "check" (default), "add" or "update"
#' @param study_phase can be added to mark data from different phases; either "pilot" or "main" (default)
#' @param report_differences if previous data exist, should any differences be reported (default) or not?
#' @return list of report messages
#' @seealso [readREDCapCSV()], [tubeDataFromParticipantData()]
#' @export
#' @examples
#' # read data
#' pilotData <- readREDCapCSV(pilotStudyFile, dateformat = "%d.%M.%Y %H:%M")
#' 
#' # create tube list
#' pilotTubes <- tubeDataFromParticipantData(pilotData)
#' 
#' # read data
#' pilotData.report <- handleParticipantData(pilotData, participantDB_file, action = "check")
#' pilotData.report
#'  

handleParticipantData <- function(participantData,
                                  participantDB_file,
                                  action = "check", 
                                  study_phase = "main",
                                  report_differences = T){

  require(fs)
    
  # detect OS to be able to use the correct command for creating backup files
  myOS <- .Platform$OS.type
  
  # reporting list
  report_list <- character()  
  di <- 1
  report_list[di] <- paste0(nrow(participantData), 
                            " participant data entries found.")
  
  # filename for backup
  backupFile <- paste0(participantDB_file, ".", 
                       format(Sys.time(), "%Y%m%d%H%M%S")) 
  
  # check action option
  if(!(action %in% c("check", "add", "update")) ){
    stop("Please use one of these actions: \"check\", \"add\", \"update\"!")
  }
  
  # load database of participant data
  dbPart <- readRDS(participantDB_file)
  
  # compare new data with database
  missing_columns <- !(colnames(dbPart) %in% colnames(participantData))
  names(missing_columns) <- colnames(dbPart)
  column_mask <- missing_columns | TRUE
  column_mask[c("study_phase", "water_content_1", "water_content_2")] <- FALSE
  missing_essential <- missing_columns & column_mask
  
  if(missing_columns["study_phase"]){
    participantData$study_phase <- study_phase
  }
  if(missing_columns["water_content_1"]){
    participantData$water_content_1 <- NA
  }
  if(missing_columns["water_content_2"]){
    participantData$water_content_2 <- NA
  }
  if(any(missing_essential)){
    stop(paste0("Input data is missing the essential column \"", 
                names(missing_essential[missing_essential]),
                "\"."))
  }
  
  # check studyID for correct format
  if(any(nchar(participantData$study_id) != 7)){
    # report wrong studyID format
    wrongFormat <- nchar(participantData$study_id) != 7
    di <- di + 1
    report_list[di] <- paste0("Found ", sum(wrongFormat),
                              " studyIDs with wrong format: ",
                              participantData$study_id[wrongFormat])
  }
  
  # check study IDs for duplicates
  alreadyKnownStudyIDs <- intersect(dbPart$study_id, participantData$study_id)
  overlap_diff <- matrix(as.logical(NA), 
                         nrow = length(alreadyKnownStudyIDs),
                         ncol = ncol(dbPart))
  colnames(overlap_diff) <- colnames(dbPart)
  
  # loop all previouly registered study_ids 
  if(length(alreadyKnownStudyIDs) > 0){
    # report previously registered study_ids
    di <- di + 1
    report_list[di] <- paste0("Found ",
                              as.character(length(alreadyKnownStudyIDs)), 
                              " studyIDs that were already registered.")
    i <- 0
    
    previouslyRegisteredData <- dbPart[dbPart$study_id %in% alreadyKnownStudyIDs,]
    currentlyUpdatingData <- participantData[participantData$study_id %in% alreadyKnownStudyIDs,]
    
    for(id in alreadyKnownStudyIDs){
      i <- i + 1
      # direct compare
      overlap_diff[i, ] <- diffWithNA(
        previouslyRegisteredData[previouslyRegisteredData$study_id == id, ],
        currentlyUpdatingData[currentlyUpdatingData$study_id == id, ]
      )
      
      # report differences
      if(report_differences & any(overlap_diff[i,])){
        di <- di + 1
        report_list[di] <- paste0("Differences found for studyID ", 
                                  alreadyKnownStudyIDs[i], ": ",
                                  paste0("(",colnames(previouslyRegisteredData)[overlap_diff[i,]],
                                         ",",previouslyRegisteredData[i, overlap_diff[i,]],
                                         ",",currentlyUpdatingData[i, overlap_diff[i,]],
                                         ")", collapse = ", ")
        )
      } else {
        # di <- di + 1
        # report_list[di] <- "No differences found for previously registered studyIDs."
      }
    }
  } else {
    di <- di + 1
    report_list[di] <- "No previously registered studyIDs found."
  }
  
  # handle data according to action
  if(action == "check"){
    # only report but otherwise do nothing
    
  } else if(action == "add"){
    # add new data entries but don't overwrite existing ones
    
    # backup existing database
    file_copy(participantDB_file, backupFile)
    
    # combine data and save new database
    participantData <- participantData[!(participantData$study_id %in% alreadyKnownStudyIDs), ]
    joinedData <- rbind(dbPart,
                        participantData)
    saveRDS(joinedData, participantDB_file)
    di <- di + 1
    report_list[di] <- paste0("Adding ", nrow(participantData), " new data entries to DB.")
    
  } else if(action == "update"){
    # update field that have change using the new values
    warning("Updating is not implemented yet!")
  }
  return(report_list)
}