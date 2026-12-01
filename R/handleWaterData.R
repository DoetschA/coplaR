#' Combined function for checking and updating water content measurement data
#' 
#' Compares and combines water content data with the data base.
#' There are several options for handling the data:
#' *check:  data are only compared and potential errors are reported
#' *add:  data are compared and error-free new data are added to the DB
#' @param waterData data.frame storing the water content data
#' @param participantDB_file path to file with participant data
#' @param tubeDB_file path to file with tube data
#' @param rackDB_file path to file with metadata for the racks
#' @param action can be "check" (default), "add" or "update"
#' @return list of report messages
#' @seealso [readWaterData()]
#' @export

# multi-purpose function to handle new water content data
handleWaterData <- function(waterData, participantDB_file, tubeDB_file, rackDB_file, action = "check"){

  require(fs)
    
  # reporting list
  report_list <- character()  
  di <- 1
  report_list[di] <- paste0(nrow(waterData), 
                            " water data entries found.")
  
  # detect OS to be able to use the correct command for creating backup files
  myOS <- .Platform$OS.type
  
  # filename for backup
  participantBackupFile <- paste0(participantDB_file, ".", 
                                  format(Sys.time(), "%Y%m%d%H%M%S"))
  tubeBackupFile <- paste0(tubeDB_file, ".", 
                           format(Sys.time(), "%Y%m%d%H%M%S")) 
  rackBackupFile <- paste0(rackDB_file, ".", 
                           format(Sys.time(), "%Y%m%d%H%M%S")) 
  
  # check action option
  if(!(action %in% c("check", "add", "update")) ){
    stop("Please use one of these actions: \"check\", \"add\", \"update\"!")
  }
  
  # load participant, tube and rack data
  dbPartData <- readRDS(participantDB_file)
  dbTubeData <- readRDS(tubeDB_file)
  dbRackData <- readRDS(rackDB_file)
  
  # check if all tubes are known in the database
  checkTubes <- (waterData$tube_id %in% dbTubeData$tube_id)
  if(!all(checkTubes)){
    di <- di + 1
    report_list[di] <- paste0("Found ", sum(!checkTubes),
                              " tubes, not registered in the database: ",
                              paste(waterData$tube_id[!checkTubes], collapse = ","))
    stop(
      paste("Some of the tubes with water content data are not registered in the database. Please check!",
            report_list)
    )
  }
  
  # check if tubes are registered with correct status ('stored') 
  # if the rack was already reorganised and tubes were processed (lyophilized) before the current scans were stored,
  # there can be tubes that have water data but were never stored before.
  checkTubes <- waterData |>
    rename(tube_type_w = tube_type,
           study_id_w = study_id) |> 
    left_join(dbTubeData[,c("tube_id", "status", "study_id", "rack_id", "tube_type", "study_centre")],
              by = "tube_id") 
  
  # retrieve correct study_id from database
  checkTubes$study_id <- getTubesForAnalysis(tubeDB_file, tube_id = checkTubes$tube_id) |> 
    select(study_id) |> unlist() 
  
  
  if(any(checkTubes$status != "stored")){
    di <- di + 1
    report_list[di] <- paste0("Found ", sum(checkTubes$status != "stored"),
                              " tubes that don't have database status 'stored': ",
                              paste(checkTubes$tube_id[checkTubes$status != "stored"],
                                    collapse = ",")
    )
  }
  
  # (re-)calculate water content for each study_id for maximum precision
  checkTubes <- checkTubes |> 
    mutate(weight_wet_g = weight_full_wet_g - weight_empty_g,
           weight_dry_g = weight_full_dry_g - weight_empty_g,
           water_cont = (weight_wet_g - weight_dry_g) / weight_wet_g)
  
  # handle data according to action
  if(action == "check"){
    # only report check results but otherwise do nothing
    
  } else if(action == "add"){
    # add water data to data base and change tube status
    
    # update participant data base
    n_water <- 0
    for(sid in unique(checkTubes$study_id)){
      if(is.na(sid)){ next }
      # get water content for this study_id
      current_tubes <- checkTubes |> 
        filter(study_id == sid) 
      water_cont <- current_tubes |> 
        select(water_cont) |> 
        unlist()
      current_tube_id <- current_tubes |> 
        select(tube_id) |> 
        unlist()
      # check if water content was already registered
      unregistered_water <- dbPartData |> 
        filter(study_id == sid) |> 
        select(starts_with("water")) |> 
        is.na() 
      # register water content in data base
      if(length(water_cont == 2)) {
        # two measurements available
        
        if(sum(unregistered_water) == 2){
          # two slots available => enter both measurements
          dbPartData[dbPartData$study_id == sid, c("water_content_1", "water_content_2")] <-
            water_cont
          
          # register tubes as "used"
          dbTubeData$status[dbTubeData$tube_id %in% current_tube_id] <- "used"
          # register date of lyophilisation
          dbTubeData$date_used[dbTubeData$tube_id %in% current_tube_id] <- current_tubes |> 
            select(date_lyo) |> unlist() |> as.Date() |> as.POSIXct()
          # unregister position of tubes
          dbTubeData$rack_id[dbTubeData$tube_id %in% current_tube_id] <- NA
          dbTubeData$tube_position[dbTubeData$tube_id %in% current_tube_id] <- NA
          dbTubeData$freezer_rack_id[dbTubeData$tube_id %in% current_tube_id] <- NA
          
          # count participants with added water content
          n_water <- n_water + 1  
        } else {
          # less that two slots available!
          di <- di + 1
          report_list[di] <- paste0("Water content was already registered for study_id ", sid)  
        }
        
      } else if(length(water_cont == 1)){
        # one measurement available
        
        if(sum(unregistered_water) == 2){
          # two slots available => enter in first slot
          dbPartData[dbPartData$study_id == sid, "water_content_1"] <- water_cont
          
          # register tubes as "used"
          dbTubeData$status[dbTubeData$tube_id == current_tube_id] <- "used"
          # register date of lyophilisation
          dbTubeData$date_used[dbTubeData$tube_id == current_tube_id] <- current_tubes |> 
            select(date_lyo) |> unlist() |> as.Date() |> as.POSIXct()
          # unregister position of tubes
          dbTubeData$rack_id[dbTubeData$tube_id == current_tube_id] <- NA
          dbTubeData$tube_position[dbTubeData$tube_id == current_tube_id] <- NA
          dbTubeData$freezer_rack_id[dbTubeData$tube_id == current_tube_id] <- NA
          
          # count participants with added water content
          n_water <- n_water + 1  
        } else if(sum(unregistered_water) == 1) {
          # one slot available => enter in the one, which is free
          take_that <- which(!unregistered_water) # I want you back for good!
          dbPartData[dbPartData$study_id == sid, c("water_content_1", "water_content_2")][take_that] <- water_cont
          
          # register tubes as "used"
          dbTubeData$status[dbTubeData$tube_id %in% current_tube_id][take_that] <- "used"
          # register date of lyophilisation
          dbTubeData$date_used[dbTubeData$tube_id %in% current_tube_id][take_that] <- current_tubes |> 
            select(date_lyo) |> unlist() |> as.Date() |> as.POSIXct()
          # unregister position of tubes
          dbTubeData$rack_id[dbTubeData$tube_id %in% current_tube_id][take_that] <- NA
          dbTubeData$tube_position[dbTubeData$tube_id %in% current_tube_id][take_that] <- NA
          dbTubeData$freezer_rack_id[dbTubeData$tube_id %in% current_tube_id][take_that] <- NA
          # update number of tubes in registered rack
          
          # count participants with added water content
          n_water <- n_water + 1  
        } else {
          # less that two slots available!
          di <- di + 1
          report_list[di] <- paste0("Water content was already registered for study_id ", sid)  
        }
        
      } else {
        di <- di + 1
        report_list[di] <- paste0("No water content data found for study_id ", sid)
      }
    }
    
    # update racks (reduce tube counts and remove empty racks)
    for(rid in dbRackData$rack_id){
      nTubesLeft <- sum(dbTubeData$rack_id == rid, na.rm = T)
      dbRackData[dbRackData$rack_id == rid, "nTubes"] <- nTubesLeft
      if(nTubesLeft == 0){
        # rename rack as "_used"
        dbRackData[dbRackData$rack_id == rid, "rack_id"] <- paste0(rid, "_used")
        dbRackData[dbRackData$rack_id == rid, "color"] <- NA
        dbRackData[dbRackData$rack_id == rid, "study_centre"] <- NA
        dbRackData[dbRackData$rack_id == rid, "rackpos"] <- NA
        di <- di + 1
        report_list[di] <- paste0("All tubes used of Rack ", rid, ". Rack is removed from DB.")
      }
    }
    
    # backup existing databases
    file_copy(participantDB_file, participantBackupFile)
    file_copy(tubeDB_file, tubeBackupFile)
    file_copy(rackDB_file, rackBackupFile)
    
    # export update to stored database
    saveRDS(dbPartData, participantDB_file)
    saveRDS(dbTubeData, tubeDB_file)
    saveRDS(dbRackData, rackDB_file)
    
    di <- di + 1
    report_list[di] <- paste0("Adding water content data for ", n_water, " persons.")
    
  } else if(action == "update"){
    # update field that have change using the new values
    warning("Updating is not implemented yet!")
  }
  return(report_list)
}
