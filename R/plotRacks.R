#' plots content of a micronic rack from rackdata
#' 
#' Displays tubes in Micronic racks in a 48-tube rack format, usually parsed with readRackscanData.
#' @param rackData data.frame with tubes inside their racks 
#' @param rackMetaData data.frame with data on the rack level
#' @param show plot certain aspects of the tubes stored in the racks. Can be "status" (default), "color" or "tube_type"
#' @param selectTubes provide a list of tube barcodes and they will be marked red in the plot
#' @param showLegend display the legend in the plot (default: TRUE)
#' @return data.frame with the parsed data
#' @seealso [readRackscanData()]
#' @export
#' 
  
plotRacks <- function(rackData, rackMetaData, show = "status", selectTubes = NULL, showLegend = TRUE){
  
  require(ggforce)
  require(RColorBrewer)
  require(data.table)
  
  
  statusColor <- c("skyblue",
                   "cyan",
                   "green", 
                   "grey50",
                   "red")
  statusFontColor <- c("black",
                       "black",
                       "black",
                       "white",
                       "white")
  names(statusColor) <- status_levels
  names(statusFontColor) <- status_levels
  tubeColor <- c(blue = "blue", 
                 orange = "orange", 
                 green = "green", 
                 purple = "purple", 
                 grey = "grey",
                 empty = "white")
  tubeFontColor <- c(blue = "white", 
                     orange = "black", 
                     green = "black", 
                     purple = "white", 
                     grey = "black",
                     empty = "black")
  tubeTypeColor <- c(blue = "blue", 
                     orange = "orange", 
                     green = "green", 
                     purple = "purple", 
                     grey1 = "grey90",
                     grey2 = "grey70",
                     grey3 = "grey50",
                     grey4 = "grey30",
                     empty = "white")
  tubeTypeFontColor <- c(blue = "white", 
                         orange = "black", 
                         green = "black", 
                         purple = "white", 
                         grey1 = "black",
                         grey2 = "black",
                         grey3 = "white",
                         grey4 = "white",
                         empty = "black")
  selectedColor <- c(no  = "grey90", 
                     yes = "red")
  selectedFontColor <- c(no  = "black",
                         yes = "white")

  nrow = 6
  ncol = 8
  
  emptyRack <- data.frame(tube_id   = character(length = nrow*ncol),
                          rack_id   = character(length = nrow*ncol),
                          posRow    = factor(rep(LETTERS[1:nrow], ncol)),
                          posCol    = factor(rep(1:ncol, each = nrow)),
                          status    = factor("empty", levels = status_levels),
                          color     = factor(NA, levels = color_levels),
                          tube_type = factor(NA, levels = tube_type_levels),
                          selected  = factor("no", levels = c("no", "yes")))
  
  if(show == "status"){
    wellColor <- statusColor
    fontColor <- statusFontColor
  } else if(show == "color"){
    wellColor <- tubeColor
    fontColor <- tubeFontColor
  } else if(show == "tube_type"){
    wellColor <- tubeTypeColor
    fontColor <- tubeTypeFontColor
  } else if(show == "chronological_id"){
    # determine chronological ID for each tube in the scanned racks
    rackData <- rackData |> 
      mutate(chronological_id = as.character(
        rank(paste0(date_processed, study_id),
             ties.method = "min"))) 
    rackData[is.na(rackData$study_id), "chronological_id"] <- NA
    pal      <- brewer.pal(9, "YlOrRd")
    wellColor <- colorRampPalette(pal)(length(unique(rackData$chronological_id)))
    fontColor <- rep("black", length(unique(rackData$chronological_id)))
  } else if(show == "selected"){
    wellColor <- selectedColor
    fontColor <- selectedFontColor
    # find selected tubes
    rackData <- rackData |>
      mutate(selected = ifelse(tube_id %in% selectTubes, "yes", "no"))
    # identify racks with selected tubes
    selectedRacks <- rackData |> 
      filter(selected == "yes") |> 
      select(rack_id) |> 
      unique() |> 
      _[[1]]  # this will ultimately cast the result into a character vector
    # remove non-selected racks
    rackData <- rackData |> 
      filter(rack_id %in% selectedRacks)
    rackMetaData <- rackMetaData |> 
      filter(rack_id %in% selectedRacks)
  }
  
  rackIDs <- unique(rackData$rack_id)
  nRacks <- length(rackIDs)
  
  # get tube status data
  for(rid in rackIDs){
    getRackData <- rackData |> filter(rack_id == rid)
    plotRack <- emptyRack
    plotRack$rack_id <- rid
    for(row in LETTERS[1:nrow]){
      for(col in 1:ncol){
        pos <- paste0(row, col)
        if(pos %in% getRackData$tube_position){
          plotRack[plotRack$posRow == row & plotRack$posCol == col, "tube_id"] <-
            getRackData[getRackData$tube_position == pos, "tube_id"]
          plotRack[plotRack$posRow == row & plotRack$posCol == col, "status"] <-
            getRackData[getRackData$tube_position == pos, "status"]  
          plotRack[plotRack$posRow == row & plotRack$posCol == col, "color"] <- 
            getRackData[getRackData$tube_position == pos, "color"]
          plotRack[plotRack$posRow == row & plotRack$posCol == col, "tube_type"] <- 
            getRackData[getRackData$tube_position == pos, "tube_type"]
          if((show == "selected") & !is.null(selectTubes)){
            plotRack[plotRack$posRow == row & plotRack$posCol == col, "selected"] <-
              getRackData[getRackData$tube_position == pos, "selected"]
          }
          if(show == "chronological_id"){
            plotRack[plotRack$posRow == row & plotRack$posCol == col, "chronological_id"] <-
              getRackData[getRackData$tube_position == pos, "chronological_id"]
          }
        }
      }
    }
    
    # get study centre information for rack
    thisStudyCentre <- rackMetaData |> 
      filter(rack_id == rid) |> 
      select(study_centre) |> 
      _[[1]] |> 
      as.character()
    thisColor <- rackMetaData |> 
      filter(rack_id == rid) |> 
      select(color) |> 
      _[[1]] |> 
      as.character()
    
    # define labels to print on tubes in the graph
    if(show == "chronological_id"){
      plotRack <- plotRack |> 
        mutate(labels = chronological_id)
    } else if(!is.null(plotRack$study_id)){
      plotRack <- plotRack |> 
        mutate(labels = paste0(studyID, "\n", tube_id))
    } else {
      plotRack <- plotRack |> 
        mutate(labels = tube_id)
    }
    
    # plot
    pid <- plotRack %>% 
      mutate(posColNum = as.numeric(posCol),
             posRowNum = as.numeric(posRow)) %>%
      ggplot(aes(x0 = posColNum, 
                 y0 = posRowNum, 
                 x = posColNum,
                 y = posRowNum,
                 r = .45, 
                 fill = !!sym(show), #status,#show, 
                 # color = selected,
                 label = labels)) + #tube_id)) + 
      # plot circles
      geom_circle() +
      scale_fill_manual(values = wellColor, na.value = "white") +
      # add text
      geom_text(size = 2.5, aes(color = !!sym(show),)) +
      scale_color_manual(values = fontColor) + 
      # set axes
      scale_x_continuous(breaks = 1:ncol, labels = levels(emptyRack$posCol)) +
      scale_y_continuous(breaks = 1:nrow, labels = levels(emptyRack$posRow), trans = reverse_trans()) +
      # xlim(.5, .5 + ncol) + 
      # ylim(.5, .5 + nrow) + 
      coord_equal() +
      ggtitle(paste0("Rack ", rid,", ", thisStudyCentre, ", ", thisColor))
    
    if(!showLegend){
      pid <- pid + theme(legend.position="none")
    }
    
    print(pid)
    
  }
  
}

