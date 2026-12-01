#' Combined function for checking and updating rack data with new imports
#' 
#' Compares rack data from scanned racks with current DB.
#' There are several options for handling the data:
#' *check:  data are only compared and potential errors are reported
#' *add:  data are compared and error-free new data are added to the DB
#' *show_rack_status: presents plots of racks with colors encoding the status of each tube
#' *show_rack_color: presents plots of racks with the tube colors stored in the database
#' *update: (NOT IMPLEMENTED) existing data that may have changed is updated
#' @param rackScanData data.frame storing the rack data
#' @param tubeDB_file path to file with tube data
#' @param rackDB_file path to file with metadata for the racks
#' @param action can be "check" (default), "add", "show_rack_status", "show_rack_color", or "update" (not implemented yet)
#' @return list of report messages
#' @seealso [readRackscanData()]
#' @export
#' @examples
#' # import scan data
#' scannedBoxData <- readRackscanData(rackScanPath)
#' # check scanned racks data
#' handleRackData(scannedBoxData, tubeDB_file, rackDB_file, action = "check")
#'

handleRackData <- function(rackScanData, 
                           tubeDB_file, 
                           rackDB_file, 
                           action = "check", 
                           ignoreErrors = FALSE){
  
  # check action option
  if(!(action %in% c("check", "add", "show_rack_status", "show_rack_color", "show_chronological_id", "update")) ){
    stop("Please use one of these actions: 
         \"check\", \"add\", \"show_rack_status\", \"show_rack_color\", \"show_chronological_id\", \"update\"!")
  }
  
  dataIsClean <- TRUE
  compareColumns <- c("rack_id", "rack_name", "color", "nTubes")

  # reporting list
  report_list <- character()  
  di <- 0
  
  # read rack metadata
  rackMetaData <- readRDS(rackDB_file)
  
  # filename for backup
  backupTubeFile <- paste0(tubeDB_file, ".", 
                           format(Sys.time(), "%Y%m%d%H%M%S"))
  backupMetadataFile <- paste0(rackDB_file, ".",
                               format(Sys.time(), "%Y%m%d%H%M%S"))
  
  # load database of tube data
  dbTubeData <- readRDS(tubeDB_file)
  
  # check for duplicate tubes within the data
  nbc <- table(rackScanData$tube_id)
  duplicateTubes <- names(nbc)[nbc > 1]
  if(length(duplicateTubes) > 0){
    dataIsClean <- FALSE
    di <- di + 1
    report_list[di] <- paste0("There are ", 
                              length(duplicateTubes), 
                              " duplicate Tubes. Please check!")
  }
  
  # check for duplicate positions (or duplicate racks)
  nRackPos <- table(rackScanData[,c("rack_id", "tube_position")])
  duplicatePos <- which(nRackPos > 1, arr.ind = TRUE)
  rackScanData$status[duplicatePos] <- "error"
  if(length(duplicatePos) > 0){
    dataIsClean <- FALSE
    di <- di + 1
    report_list[di] <- paste0("Duplicate positions were found for Racks: ",
                              paste(unique(row.names(duplicatePos)),
                                    collapse = ","),
                              " Please check!")
  }
  
  # check if tubes are already registered
  knownTubes <- rackScanData$tube_id %in% dbTubeData$tube_id
  if(!all(knownTubes)){
    dataIsClean <- FALSE
    rackScanData$status[!knownTubes] <- "error"
    di <- di + 1
    report_list[di] <- paste0(sum(!knownTubes), 
                              " scanned tubes not found in database!")
    # report problems with unknown tubes
    for(i in which(!knownTubes)){
      di <- di + 1
      report_list[di] <- paste0("Barcode not found in the database: (tube_id,rack_id,position,scanDate): ",
                                paste(rackScanData$tube_id[i],
                                      rackScanData$rack_id[i],
                                      rackScanData$tube_position[i],
                                      rackScanData$dateScanned[i],
                                      sep = ",",
                                      collapse = "; ")
      )
    } # end for
  } # end if
  
  # extract rack data from scanned tubes
  allRackIDs <- unique(rackScanData$rack_id)
  nRacks <- length(allRackIDs)
  newRackMetadata <- data.frame(
    rack_id         = allRackIDs,
    rack_name       = character(nRacks),
    color           = factor(nRacks, levels =c(color_levels, "multiple")),
    study_centre    = factor(nRacks, levels = study_centre_levels),
    freezer_rack_id = character(nRacks),
    nTubes          = numeric(nRacks),
    rackpos         = factor(nRacks, levels = rackpos_levels)
  )
  # loop racks to determine content
  for(i in 1:nRacks){
    thisRackData <- rackScanData %>% filter(rack_id == allRackIDs[i])
    thisRackTubeData <- dbTubeData[dbTubeData$tube_id %in% thisRackData$tube_id, ] |> 
      arrange(tube_id)

    # number of tubes in this rack
    newRackMetadata[i, "nTubes"] <- nrow(thisRackData)
    
    # determine main rack features (color & study centre should ideally be identical)
    # color
    thisRackColor <- thisRackTubeData$color |> 
      as.character() |>  unique() 
    if(length(thisRackColor) == 1){ 
      newRackMetadata[i, "color"] <- thisRackColor
    } else {
      dataIsClean <- FALSE
      newRackMetadata[i, "color"] <- "multiple"
      di <- di + 1
      report_list[di] <- paste0("Rack ", allRackIDs[i],
                                " contained multiple colors. Please check!")
    }
    # study centre
    thisStudyCentre <- thisRackTubeData$study_centre |> 
      as.character() |> unique()
    if(length(thisStudyCentre) == 1){ 
      newRackMetadata[i, "study_centre"] <- thisStudyCentre
    } else {
      dataIsClean <- FALSE
      di <- di + 1
      report_list[di] <- paste0("Rack ", allRackIDs[i],
                                " contained multiple study centres. Please check!")
    }
  }  
  
  # were the rack positions already linked before?
  rackScanData <- rackScanData %>% 
    mutate(linked = FALSE)
  for(i in 1:nrow(rackScanData)){
    current_tube_id <- rackScanData$tube_id[i]
    if(current_tube_id %in% dbTubeData$tube_id){
      rackScanData[i, "linked"] <- 
        !(dbTubeData %>% 
            filter(tube_id == current_tube_id) %>% 
            select(rack_id) %>% is.na())
    }
  }
  nTubesRegistered <- sum(knownTubes)
  nTubesLinked <- sum(rackScanData$linked)
  
  
  # check for already existing rack metadata (potential updates)
  combinedRackData <- rbind(rackMetaData, newRackMetadata)
  nbc <- table(combinedRackData$rack_id)
  existingRacks <- names(nbc)[nbc > 1]
  
  # compare all new rack data entries that were present before
  # are these identical or different?
  # different -> could be a duplicate or an update, report to let the user decide
  # same -> tube has already been registered and data are unchanged, skipping!
  if(length(existingRacks) > 0){
    # report existing studyIDs
    di <- di + 1
    report_list[di] <- paste0("Found ",
                              as.character(length(existingRacks)), 
                              " rack barcodes already in the database.")
    for(i in 1:length(existingRacks)){
      dupCode <- existingRacks[i]
      iDup <- which(combinedRackData$rack_id %in% dupCode)
      checkIdent <- TRUE
      # comparing all instances of the data
      for(j in 2:length(iDup)){
        if(!(all(combinedRackData[iDup[1],compareColumns] ==
                 combinedRackData[iDup[j],compareColumns]))){
          checkIdent <- FALSE
          dataIsClean <- FALSE
        }
      }
      if(!checkIdent){
        # different data entries for same barcode
        di <- di + 1
        report_list[di] <- paste0("Differing data found for rack with barcode ", 
                                  dupCode, " (tube_color-nTubes): ",
                                  paste(combinedRackData$color[iDup],
                                        combinedRackData$nTubes[iDup],
                                        sep = "-",
                                        collapse = ", ")
        )
      } # end if
    } # end for
  } # end if
  
  # add database information to rack data (e.g. for plotting)
  rackScanData <- dbTubeData %>%
    select(tube_id, color, tube_type, study_centre, study_id, date_processed, status) %>%
    merge(rackScanData, ., by = "tube_id", all.x = TRUE) %>%
    mutate(status = status.x)
  rackScanData[is.na(rackScanData$status), "status"] <- rackScanData[is.na(rackScanData$status), "status.y"]
  
  if(action == "check"){
    # only report but otherwise do nothing
    if(dataIsClean) {
      di <- di + 1
      report_list[di] <- paste0("Scanned data is OK. Found ",
                                nRacks, " scanned Boxes.")
      di <- di + 1
      report_list[di] <- paste0("Found ", nTubesRegistered, " scanned tubes",
                                ", of which ", nTubesLinked, " were linked to boxes before.")
    }
  } else if (action == "show_rack_status"){
    # display all racks in the current data with status report
    plotRacks(rackScanData, combinedRackData, "status") 
  } else if(action == "show_rack_color"){
    # display all racks in the current data with tubes colors
    plotRacks(rackScanData, combinedRackData, "tube_type") 
  } else if(action == "show_chronological_id"){
    # display all racks with chronological numbering of tubes to detect errors more easily
    plotRacks(rackScanData, combinedRackData, "chronological_id", showLegend = F) 
  } else if(action == "add"){
    # add new data entries but don't overwrite existing ones
    
    # don't update or change existing data, if previous entries are found, abort
    if(!dataIsClean){
      if(ignoreErrors){
        # NOT IMPLEMENTED YET! Currently errors will just not be entered into the database
      } else {
        stop("There are errors remaining in the data. Please check again!" )  
      }
    } 
    
    # backup existing database
    system2("cp", paste(tubeDB_file, backupTubeFile))
    system2("cp", paste(rackDB_file, backupMetadataFile))

    # link tubes with racks and rack positions
    # in "add" mode, ignore tubes that were already registered or have errors
    addData <- rackScanData %>% 
      filter(!linked & status != "error")
    for(i in 1:nrow(addData)){
      
      iTube <- which(dbTubeData$tube_id == addData$tube_id[i])
        
      dbTubeData[iTube, "rack_id"] <- addData$rack_id[i]
      dbTubeData[iTube, "tube_position"] <- addData$tube_position[i]
      # set status to 'stored' and date_stored to current timepoint
      dbTubeData[iTube, "status"] <- "stored"
      dbTubeData[iTube, "date_stored"] <- Sys.time()
    }
    
    
    # combine data minus existing ones
    combinedRackData <- rbind(rackMetaData, newRackMetadata[
      !(newRackMetadata$rack_id %in% existingRacks),])
    
    # save tube data
    saveRDS(dbTubeData, tubeDB_file)
    # save rack data
    saveRDS(combinedRackData, rackDB_file)
    # report
    di <- di + 1
    report_list[di] <- paste0("Linking ",
                              nTubesRegistered - nTubesLinked,
                              " tubes with box positions.",
                              " Ignoring ", nTubesLinked,
                              " tubes that were already registered.")
  } else if(action == "update"){
    # update field that have change using the new values
    warning("Updating is not implemented yet!")
  }
  return(report_list)
}
