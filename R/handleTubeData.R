#' Combined function for checking and updating tube data with new imports
#' 
#' Compares tube data extracted from REDCap with current DB.
#' There are several options for handling the data:
#' *check:  data are only compared and potential errors are reported
#' *add:  data are compared and error-free new data are added to the DB
#' *update: (NOT IMPLEMENTED) existing data that may have changed is updated
#' @param tubeData data.frame storing the tube data
#' @param tubeDB_file path to file with tube data
#' @param action can be "check" (default), "add" or "update"
#' @param ignoreErrors if TRUE, errors like duplicate tubes will be ignored, storing the correct tubes to the DB. If FALSE (default), errors will interrupt the processing, forcing the user to resolve them first.
#' @return list of report messages
#' @seealso [tubeDataFromParticipantData()]
#' @export
#' @examples
#' mainTubeData <- tubeDataFromParticipantData(mainData) # get tube table
#' mainTubes.report <- handleTubeData(mainTubes, tubeDataFile, action = "check")
#' mainTubes.report
#'   

handleTubeData <- function(tubeData, tubeDB_file, action = "check", ignoreErrors = FALSE){

  require(fs)
  
  # comparing columns
  compareColumns <- c("tube_id", "study_id", "study_centre", 
                      "tube_type", "labstaff_processing", "color")
  
  # detect OS to be able to use the correct command for creating backup files
  myOS <- .Platform$OS.type
  
  # reporting list
  report_list <- character()  
  di <- 1
  report_list[di] <- paste0(nrow(tubeData), 
                            " tube data entries found.")
  dataIsClean <- TRUE # flag that will be FALSE if duplicates are found
  
  # filename for backup
  backupFile <- paste0(tubeDB_file, ".", 
                       format(Sys.time(), "%Y%m%d%H%M%S")) 
  
  # check action option
  if(!(action %in% c("check", "add", "update")) ){
    stop("Please use one of these actions: \"check\", \"add\", \"update\"!")
  }
  
  # load database of tube data
  dbTubeData <- readRDS(tubeDB_file)
  
  # check barcodes for correct format
  tubeData$tube_id[tubeData$tube_id == "0"] <- NA # replace zeros with NA
  wrongFormat <- which(!is.na(tubeData$tube_id) & ( # ignore NAs
    nchar(tubeData$tube_id) != 10) &                # barcode w/ 10 digits?
      !(nchar(tubeData$tube_id) == 8 &              # if not, "Jena dummy" w/
          substr(tubeData$tube_id, 1, 2) == "15")   # 8 digits + 15......?
  )
  tubeData$errorcode[wrongFormat] <- "wrong_bc_format"
  if(length(wrongFormat) > 0){
    dataIsClean <- FALSE
    dataIsClean <- FALSE
    # report duplicate studyIDs
    di <- di + 1
    report_list[di] <- paste0("Found ",
                              as.character(length(wrongFormat)), 
                              " barcodes with wrong format.")
    for(i in 1:length(wrongFormat)){
      # report duplicate
      di <- di + 1
      report_list[di] <- paste0("Wrong format found for barcode ", 
                                tubeData$tube_id[wrongFormat[i]], " (study_centre,studyID,tube_color): ",
                                paste(tubeData$study_centre[wrongFormat[i]],
                                      tubeData$study_id[wrongFormat[i]],
                                      tubeData$tube_type[wrongFormat[i]],
                                      sep = ",",
                                      collapse = "; ") )
    }
  }
  
  # check for duplicates within new data
  nbc <- table(tubeData$tube_id)
  duplicates <- names(nbc)[nbc > 1]
  tubeData$errorcode[tubeData$tube_id %in% duplicates] <- "duplicate"
  
  # check for already existing tube data (potential updates)
  combinedData <- rbind(dbTubeData, tubeData)
  nbc <- table(combinedData$tube_id)
  existingTubes <- setdiff(names(nbc)[nbc > 1], duplicates)
  
  # loop all duplicate entries
  if(length(duplicates) > 0){
    dataIsClean <- FALSE
    # report duplicate studyIDs
    di <- di + 1
    report_list[di] <- paste0("Found ",
                              as.character(length(duplicates)), 
                              " duplicate barcodes.")
    for(i in 1:length(duplicates)){
      dupCode <- duplicates[i]
      iDup <- which(combinedData$tube_id %in% dupCode)
      
      # report duplicate
      di <- di + 1
      report_list[di] <- paste0("Duplicates found for barcode ", 
                                dupCode, " (study_centre,studyID,tube_color): ",
                                paste(combinedData$study_centre[iDup],
                                      combinedData$study_id[iDup],
                                      combinedData$tube_type[iDup],
                                      sep = ",",
                                      collapse = "; ") )
    }
  }
  
  # compare all new data entries that were present before
  # are these identical or different?
  # different -> could be a duplicate or an update, report to let the user decide
  # same -> tube has already been registered and data are unchanged, skipping!
  if(length(existingTubes) > 0){
    # report existing studyIDs
    di <- di + 1
    report_list[di] <- paste0("Found ",
                              as.character(length(existingTubes)), 
                              " barcodes already in the database.")
    for(i in 1:length(existingTubes)){
      dupCode <- existingTubes[i]
      iDup <- which(combinedData$tube_id %in% dupCode)
      checkIdent <- TRUE
      # comparing all instances of the data
      for(j in 2:length(iDup)){
        if(!(identical(combinedData[iDup[1],compareColumns],
                       combinedData[iDup[j],compareColumns]))){
          checkIdent <- FALSE
          dataIsClean <- FALSE
        }
      }
      if(!checkIdent){
        # different data entries for same barcode
        di <- di + 1
        report_list[di] <- paste0("Differing data found for barcode ", 
                                  dupCode, " (studyID-tube_color): ",
                                  paste(combinedData$study_id[iDup],
                                        combinedData$tube_type[iDup],
                                        sep = "-",
                                        collapse = ", ")
        )
      } # end if
    } # end for
  } # end if
  
  # handle actions
  
  # check: report potential errors
  # add: add new data but leave updates untouched
  # update: overwrite existing data
  
  if(action == "check"){
    # only report but otherwise do nothing
    
  } else if(action == "add"){
    # add new data entries but don't overwrite existing ones
    
    # don't add false data, if duplicates are found, abort
    if(!dataIsClean){
      if(ignoreErrors){
        # duplicates are deleted and the rest is added 
        di <- di + 1
        report_list[di] <- paste0("Errors are ignored, i.e., not added to the database!")
        
        tubeData <- tubeData %>% 
          filter(!(tube_id %in% duplicates))
      } else {
        stop("There are errors remaining in the data. Please check again!" )  
      }
    }
    
    # backup existing database
    file_copy(tubeDB_file, backupFile)
    
    # set date_stored to current timepoint
    # tubeData$date_stored <- now()
    
    # combine data minus existing ones
    combinedData <- rbind(dbTubeData, tubeData[
      !(tubeData$tube_id %in% existingTubes),])
    
    # save data
    saveRDS(combinedData, tubeDB_file)
    di <- di + 1
    report_list[di] <- paste0("Adding ", 
                              nrow(tubeData) - length(existingTubes),
                              " new data entries to DB.")
  } else if(action == "update"){
    
    warning("Updating is not implemented yet!")
    
    # # update field that have changed using the new values
    # 
    # nupdate <- 0
    # 
    # if(length(existingTubes) > 0){
    #   # identify previously registered Tubes that have changed values
    #   for(i in 1:length(existingTubes)){
    #     dupCode <- existingTubes[i]
    #     iDup <- which(combinedData$tube_id %in% dupCode)
    #     checkIdent <- TRUE
    #     # if more than two instances are found, report back that updating is ambiguous and stop the processing
    #     if(length(iDup) > 2){
    #       stop( # report back that updating is not implemented for more than 2 instances
    #         paste0("Found ", length(iDup) - 1, " new entries for barcode ",
    #                dupCode, ". Cannot perform updat. Please check!")
    #       )
    #     } else if(!(identical(combinedData[iDup[1],compareColumns],
    #                           combinedData[iDup[2],compareColumns]))) {
    #       # report update
    #       di <- di + 1
    #       report_list[di] <- paste0("Updating data  for barcode ", 
    #                                 dupCode, " (studyID-tube_color), ",
    #                                 paste(combinedData$study_id[iDup],
    #                                       combinedData$tube_type[iDup],
    #                                       sep = "-",
    #                                       collapse = "->")
    #       )
    #       
    #       # update by removing old entry
    #       combinedData <- combinedData[-iDup[1],]
    #       nupdate <- nupdate + 1
    #     } # end else
    #   } # end for
    # } # end if
    # 
    # # write changes
    # 
    # # backup existing database
    # file_copy(tubeDB_file, backupFile)
    # 
    # # save data
    # saveRDS(combinedData, tubeDB_file)
    # di <- di + 1
    # report_list[di] <- paste0("Adding ", 
    #                           nrow(tubeData) - length(existingTubes),
    #                           " new data entries to DB.")
    # di <- di + 1
    # report_list[di] <- paste0("Updating ", 
    #                           nupdate,
    #                           "  data entries.")
    
  } # end else if
  return(report_list)
}
