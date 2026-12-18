#' This script is meant as preprocessing before the actual workflow which
#' is available in this repository.
#' The goal is to prepare raster data for NBS scenarios from vector layers
#' 

# 1. package and functions -----------------------------------------------------
#library(terra) # -> not needed when part of workflow - loaded in configuration.R

# function to load all shapefiles containing NBS measures in a map as SpatVector, adding them to a list,
# and sorting the list by priority.
# This function serves as preparation for the function rasterize_NBS_measures.
load_NBS_files <- function(folder_path){
  # Find all shapefiles in the given map
  files <- list.files(
    folder_path,
    pattern = "\\.shp$",
    full.names = TRUE
  )
  # load all shapefiles in the map with terra as SpatVectors
  vectors <- lapply(files, terra::vect)
  # check the priority of SpatVectors: line elements are given priority over polygons.
  
  # MC - maybe better to hardcode the order - or even give a order option in the function.
  priority <- sapply(vectors, function(x){
    if ('lines' %in% geomtype(x)) {
      2
    } else if ('polygons' %in% geomtype(x)) {
      1
    } else {
      0
    }
  })
  # sort the list according to priority
  vectors <- vectors[order(priority, decreasing = TRUE)]
}

# function to draw checkdams perpendicular to the flow direction.
# 
draw_checkdams <- function(dem, zones, min_flowacc = 500, spacing = 5, max_damwidth = 30){
  # calculate flow direction
  flowdir <- terrain(dem, "flowdir")
  # calculate flow accumulation
  flowacc <- flowAccumulation(flowdir)
  # create raster of areas where checkdams should be applied
  checkdam_zones <- rasterize(zones, dem, field = 1, background = NA)
  # identify channel cells in checkdam zones where flow accumulation is equal or larger than min_acc
  channels <- ifel(flowacc >= min_flowacc & !is.na(checkdam_zones), 1, NA)
  # identify connected groups of channel cells as seperate patches
  channel_patches <- patches(channels, directions = 8)
  # find all raster cells that have been identified as channel
  channel_cells <- which(!is.na(values(channels)))
  
  # create dataframe of all channel cells including information on elevation, flow direction, 
  # accumulation, and to which patch the cell belongs.
  df <- data.frame(xyFromCell(dem, channel_cells),
                   elevation  = dem[channel_cells][[1]],
                   flowacc   = flowacc[channel_cells][[1]],
                   flowdir    = flowdir[channel_cells][[1]],
                   patch = channel_patches[channel_cells][[1]])
  
  # divide into elevation bands by grouping cells by elevation in intervals equal to the given vertical spacing
  df$band <- floor(df$elevation / spacing)
  # sort dataframe from highest to lowest flow accumulation
  df <- df[order(-df$flowacc), ]
  # select one cell for each combination of channel patch number and elevation band.
  # highest flow accumulation in each band will be chosen because the dataframe was sorted according to flow accumulation.
  df <- df[!duplicated(df[, c("patch", "band")]), ]
  
  flowdir_codes <- c(1, 2, 4, 8, 16, 32, 64, 128)
  dx    <- c(1, 1, 0, -1, -1, -1, 0, 1)
  dy    <- c(0, -1, -1, -1, 0, 1, 1, 1)
  # match each cells flow direction to corresponding direction code
  m <- match(df$flowdir, flowdir_codes)
  # remove cells with invalid flow direction codes
  df <- df[!is.na(m), ]; m <- m[!is.na(m)]
  # for a flow direction represented by vector v = (dx,dy), calculate a
  # perpindicular vector using p = (-dy,dx)
  len <- sqrt(dx[m]^2 + dy[m]^2)
  px  <- -dy[m] / len
  py  <-  dx[m] / len
  # calculate the end points of each dam line dependent on max_damwidth, with the selected
  # channel cell in the middle of the dam.
  half_width <- max_damwidth * 0.5
  
  x1 <- df$x - px * half_width
  y1 <- df$y - py * half_width
  
  x2 <- df$x + px * half_width
  y2 <- df$y + py * half_width
  
  # count number of dam locations
  n <- nrow(df)
  # correctly format dam coordinates for terra vectorization
  coords <- cbind(object = rep(seq_len(n), each = 2), part = 1,
                  x = c(rbind(x1, x2)), y = c(rbind(y1, y2)))
  # create spatvectors of the dam locations to be used in pcr script
  lines <- vect(coords, type = "lines", crs = crs(dem))
  # intersect lines with study area
  lines <- disagg(terra::intersect(lines, zones))
  # set NBS ID of lines to 30 for use in pcr script
  lines$NBS_ID <- 30
  return(lines)
}

#' Rasterize NBS measures
#' 
#' @description
#' This function rasterizes a list of vectors each containing the locations of one
#' specific NBS. The different vectors are combined to one input raster for the 
#' R workflow to prepare NBS simulation scenarios for OpenLISEM.
#' 
#' @param vectors name of a list with vectors loaded with the function load_NBS_files()
#' @param resolution default = 5m, select the resolution you want to prepare the input on. 
#' The function searches for a mask and dem in the folder
#' ./LISEM_data/Geul_[resolution]m/maps
#' @param swale_spacing swales are placed within polygons with a specific vertical spacing in meters
#' @param graft_spacing graften are placed within polygons with a specific vertical spacing in meters
#' @param scen_num the scenario number to assign to this scenario - should be unique in ./spatial_data/NBS_maps/scenarios and >100
#' @param scen_name give a descriptive name for the scenario, will be used in LISEM simulation folders.
#'
#' @export this function will store the resulting scenario map(s) in the spatial_data folder.
#'
#' @examples ...

# TODO we get many 'spacing' pars now in the function, maybe move to a csv table with NBS properties?

rasterize_NBS_measures <- function(vectors = NULL,
                                   resolution = 5, 
                                   swale_spacing = NULL,
                                   crossdam_spacing = NULL,
                                   graft_spacing = NULL,
                                   infilstrip_spacing = NULL,
                                   scen_num = NULL,
                                   scen_name = NULL){
  
  # set the path based on choosen resolution
  path <- paste0("LISEM_data/Geul_", resolution, "m/maps/")
  # load the mask and dem
  mask <- rast(paste0(path, "mask.map"))
  dem <- rast(paste0(path, "dem.map"))
  
  # for each vector in list, rasterize and add to new list containing the rasters.
  rasters <- lapply(seq_along(vectors), function(i){
    rasterize(
      vectors[[i]],
      mask,
      background = NA,
      # Rasterize by the assigned NBS value --> has to be the same as in NBS lookup table.
      field = "NBS_ID",
      touches = TRUE # for line vectors, to make sure they are connected in raster.
    )})
  
  # loop over rasters to see if swales or graften are present
  # for swales and graften the area assigned must be updated to show the actual line elements
  for (i in seq_along(rasters)) {
  nbs_num <- unique(rasters[[i]]$NBS_ID)
  
  # can use same apporach for both LE
  if (nbs_num %in% c(17, 19, 20)) {
    if (nbs_num == 17) {
      spacing <- swale_spacing
    } else if (nbs_num == 19) {
      spacing <- graft_spacing
      # save the raster as additional map for the workflow
      writeRaster(rasters[[i]], paste0("spatial_data/NBS_maps/scenarios/", scen_num, "_", scen_name, "_terrace.tif"),
                  overwrite = TRUE)
      
    } else {
      spacing <- infilstrip_spacing
    }
    
  dem_nbs <- terra::resample(dem, rasters[[i]]) # Unused?
  
  # make contour lines based on the dem in the polygons
  blocks_poly <- vectors[[i]]
  dem_b       <- mask(crop(dem, blocks_poly), blocks_poly)
  # spacing is based on user defined vertical distance
  lev         <- seq(floor(min(dem_b[], na.rm = TRUE)),
                     ceiling(max(dem_b[], na.rm = TRUE)), by = spacing)
  contours    <- as.contour(dem_b, levels = lev)     # SpatVector lines
  contours$NBS_ID <- nbs_num
  
  # rasterize
  line_rast <- terra::rasterize(contours, rasters[[i]], field = "NBS_ID", 
                                touches = TRUE, background = NA)
  # replace polygon raster
  rasters[[i]] <- line_rast
  }
  
  if (30 %in% nbs_num){
    
    # draw checkdams
    checkdam_lines <- draw_checkdams(dem, vectors[[i]], spacing = crossdam_spacing)
    # rasterize
    line_rast <- terra::rasterize(checkdam_lines, rasters[[i]], field = "NBS_ID", 
                                  touches = TRUE, background = NA)
    # replace polygon raster
    rasters[[i]] <- line_rast
  }
  
  }
  
  # give mask 0 value for correct maps for workflow
  mask[mask == 1] <- 0
  # add mask raster to list at the end. This will make sure the entire geul catchment is covered.
  rasters <- c(rasters, list(mask))
  
  # combine rasters 1 by 1 using cover function, first raster in list goes first.
  # cover function only fills NA cells of the first supplied raster with values from the second supplied raster.
  # So most important layer has to go first!
  combined <- cover(rasters[[1]], rasters [[2]])
  if (length(rasters) > 2) {
    for (i in 3:length(rasters)){
      combined <- cover(combined, rasters[[i]])
    }
  }
  # clip the combined raster to the mask
    combined_clipped <- mask(combined, mask)
  
  # save the final raster
  writeRaster(combined_clipped,
              overwrite = TRUE, paste0("spatial_data/NBS_maps/scenarios/", scen_num, "_", scen_name, ".tif"))
}


# 2. make raster of scenario ---------------------------------------------------


# function to load NBS shapefiles and add to list sorted by priority
#example path: "E:/Work/WUR/LandEX/GIS/Pesakerdal_Snelweg_2"
folder_path <- "data/data_landex/Pesaken_Middenweg_1/"

# run the functions to make everything
vectorlist <- load_NBS_files(folder_path)
final_raster <- rasterize_NBS_measures(vectors = vectorlist,
                                       resolution = 5,
                                       scen_num = 120,
                                       scen_name = "Pesaken_Middenweg",
                                       swale_spacing = 10,
                                       graft_spacing = 10,
                                       infilstrip_spacing = 10,
                                       crossdam_spacing = 5)

# store final maps directly in the correct ./spatial_data_folder
# alternative path: "E:/Work/WUR/LandEX/GIS/Rasters/Pesakerdal_Snelweg_2.tif"

# TODO can we combine small scale maps (e.g groeneweg 1 from pesaken en Bocholtz) into 1?
