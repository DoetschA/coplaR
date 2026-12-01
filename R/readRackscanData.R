#' read scanned rack data
#' 
#' Imports a whole folder of CSV files containing data from scanned Micronic racks (48-tube boxes).
#' Retuerns a data.frame of scanned tubes with position in racks.
#' @param rackScanPath path to folder storing the scanned racks as CSV files
#' @return data.frame with the parsed data
#' @export
#' @examples
#' # import scan data
#' scannedBoxData <- readRackscanData(rackScanPath)
#'  

readRackscanData <- function(rackScanPath){
  
  tubepos_levels      <- expand.grid(row = LETTERS[1:6], col = 1:8) |> 
    mutate(combi = paste0(row, col)) |> select(combi) |> 
    _[[1]] |> as.character()
  
  # search for rack scans
  rackFileList <- list.files(rackScanPath, pattern = ".*csv")
  
  # initialize rack data matrix
  allRacksData <- data.frame(
    tube_id = character(),
    rack_id = character(),
    tube_position = character(),
    dateScanned = POSIXct(),
    status = factor(levels = status_levels))
  
  # import rack data
  for(scanFile in rackFileList){
    # determine position of header line
    fileLines <- readLines(file.path(rackScanPath, scanFile), encoding = "latin-1")
    skipLines <- grep("^Tube", fileLines) - 1
    
    # import rack data
    nextRackData <- read.csv(file.path(rackScanPath, scanFile), header=T, sep = ",", skip = skipLines) %>% 
      dplyr::filter((Tube.Position != "Footer text") & (Status == "Code OK")) %>% 
      mutate(tube_id = as.character(Tube.ID),
             rack_id = as.character(Rack.ID),
             tube_position = factor(Tube.Position, levels = tubepos_levels),
             Date = as.character(Date),
             dateScanned = parse_date(Date, "%Y%m%d"),
             status = factor("scanned", levels = status_levels)) %>% 
      select(tube_id, rack_id, tube_position, dateScanned, status)
    
    # append to allRacksData
    allRacksData <- rbind(allRacksData, nextRackData)
  }
  
  return(allRacksData)
}
