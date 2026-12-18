# code to prepare lisem input for 5 and 20 m based on the prcessed input maps
# this code takes the following steps:
# 1. run the pcraster script to make the input database

# Initialization --------------------------------------------------------------
#1. Fill runfile template ------------------------------------------------------

make_runfile_lisem <- function(work_dir = NULL,
                               rain_dir = "LISEM_runs/rain",
                               infil_dir = NULL,
                               inp_file = NULL,
                               evdate = NULL,
                               start_time = NULL,
                               end_time = NULL,
                               resolution = 5,
                               do_ndvi_run = TRUE,
                               run_type = "",
                               theta_cal = NULL,
                               cpu_cores = 0,
                               do_hpc = FALSE,
                               urban_rain = TRUE,
                               do_flowbarriers = FALSE
) 
{
  
  # select run type
  if (run_type == "cal") {
    do_ndvi_run = TRUE
  } else if (run_type == "base") {
    do_ndvi_run = FALSE
  } else {
    print("ERROR: wrong run_type. Choose from: cal OR base")
    return()
  }
  
  # Adjust runfile lisem 
  run_template <- readLines("sources/setup/runfile_template.run")
  
  #load template
  run_temp <- run_template
  proj_wd <- getwd()
  
  # adjust paths based on system
  # home directory
  run_temp <- str_replace_all(run_temp, "^Map Directory=<<map_dir>>", 
                              paste0("Map Directory=", proj_wd, "/", work_dir, "maps"))
  # result directory
  if (run_type == "cal") {
    # set correct inithead for event
    evdate <- str_remove_all(as.character(evdate), "-")
  }
  
  res <- paste0("res_", evdate)
  
  run_temp <- str_replace_all(run_temp, "^Result Directory=<<res_dir>>", 
                              paste0("Result Directory=", proj_wd, "/", work_dir, res, "/"))
  # rain files
  if (run_type == "cal") {
    rain_file <- paste0("rain_5min_", evdate, ".txt")
  } else {
    #special case for wrl1
    if (str_detect(evdate, "wrl1")) {
        rain_file <- paste0("rain_",evdate, ".txt")
    } else {
      rain_name <- str_remove(evdate, "_ih.*$")
      rain_file <- paste0("rain_", rain_name, ".txt")
    }
    # set ID map to 1 zone
    #run_temp <- str_replace_all(run_temp, "ID=ID.map",
     #                           paste0("ID=one.map"))  # moved to create_lisem_run() adjust ID.map based on several settings
    
    # set to event based
    run_temp <- str_replace_all(run_temp, "Event based=0",
                                paste0("Event based=1"))
    
  }
  run_temp <- str_replace_all(run_temp, "<<rain_dir>>",
                              paste0(proj_wd, "/", rain_dir))
  run_temp <- str_replace_all(run_temp, "<<rain_file>>",
                              rain_file)
  
  # switch off storm drains when excluding urban areas
  if (urban_rain == FALSE) {
  run_temp <- str_replace_all(run_temp, "Include storm drains=1",
                              paste0("Include storm drains=0"))
  }
  
  # enable flow barriers on cell borders (also needs mitigation/conservation to be enabled)
  if (do_flowbarriers == TRUE) {
    run_temp <- str_replace_all(run_temp, "Include Mitigation/Conservation=0", 
                                "Include Mitigation/Conservation=1")
    run_temp <- str_replace_all(run_temp, "Include flow barriers=0", 
                                "Include flow barriers=1")
  }
  
  # infiltration files
  run_temp <- str_replace(run_temp, "<<swatre_inp>>",
                          paste0(proj_wd, "/", inp_file))
  
  run_temp <- str_replace_all(run_temp, "<<swatre_dir>>", 
                              paste0(proj_wd, "/", infil_dir))
  
  # initial head
  runname <- evdate
  if (run_type == "cal") {
    if (theta_cal > 90) {
      # use precalculated initial head values, heterogeneous over the catchment
      # can still be calibrated with an homogeneous factor.
      # set correct inithead for event
      ih_ev <- str_remove(runname, "^\\d\\d")
      
      run_temp <- str_replace_all(run_temp, "<<ih>>", 
                                  paste0("ih", ih_ev))
      # correct theta_cal
      theta_cal <- theta_cal - 100
      
    } else {
      # use 1 homogeneous initial head value for the whole catchment.
      # we fill -100 always, with the calibration factor this can be tuned the 
      # the desired value.
      run_temp <- str_replace_all(run_temp, "Use one matrix potential=0", 
                                  paste0("Use one matrix potential=1"))
    }
  } else {
    # run with standard rain
    run_temp <- str_replace_all(run_temp, "<<ih>>", 
                                paste0("ih"))
    #special case for wrl1
    if (str_detect(evdate, "wrl1")) {
    # in the standard runs we use a homogeneous inithead:
    # -50 = wet and -100 = dry

    #set homogeneous init head
    inihead <- ifelse(str_detect(evdate, "wet"), -50, -100)
    } else {
      # find inithead from the evdate
      inihead <- paste0("-", str_extract(evdate, "\\d*$"))
    }
    
    
    
    run_temp <- str_replace_all(run_temp, "Use one matrix potential=0", 
                                paste0("Use one matrix potential=1"))
    run_temp <- str_replace_all(run_temp, "Initial matrix potential=-100", 
                                paste0("Initial matrix potential=", inihead))
    
  }
  
  # flow solution
  # based on testing currently we don't use MUSCL flow solutions - 20260408
  # line below switches MUSCL on:
  #  run_temp <- str_replace_all(run_temp, "Flood solution=0", "Flood solution=1")
  
  # set timestep
  if (resolution < 10)
    dt = 5 
  else    
    dt = 10 # same timestep for 10 and 20 meter resolution. why?- MC
  
  ts <- str_pad(as.character(dt), width = 3, side = "left", pad = "0")
  run_temp <- str_replace_all(run_temp, "<<dt>>", paste0(ts, ".0"))
  # set start time
  run_temp <- str_replace_all(run_temp, "<<start_time>>", paste0(start_time)) # 
  
  # set end time
  run_temp <- str_replace_all(run_temp, "<<end_time>>", paste0(end_time)) #  
  
  if (run_type == "cal") {
    datestr <- substr(runname, 3, 8)
    # set ndvi related maps
    if (do_ndvi_run == TRUE) {
      run_temp <- str_replace_all(run_temp, "cover=per.map",
                                  paste0("cover=per", datestr, ".map"))
      run_temp <- str_replace_all(run_temp, "lai=lai.map",
                                  paste0("lai=lai", datestr, ".map"))
      run_temp <- str_replace_all(run_temp, "smax=smax.map",
                                  paste0("smax=smax", datestr, ".map"))
      run_temp <- str_replace_all(run_temp, "manning=n.map",
                                  paste0("manning=n", datestr, ".map"))
    }
  }
  
  if (run_type == "cal" && do_hpc == FALSE) {
    # set baseflowmap
    run_temp <- str_replace(run_temp, "<<baseflow_map>>",
                            paste0("baseflow_", runname, ".map"))
    
  } else {
    # no baseflow: standard runs AND cal runs on hpc
    # set dummy value
    run_temp <- str_replace(run_temp, "<<baseflow_map>>",
                            paste0("nobaseflow.map"))
    # set baseflow method
    run_temp <- str_replace(run_temp, "Channel baseflow method=2",
                            paste0("Channel baseflow method=0"))
  }
  
  # set inithead calibration
  if (!is.null(theta_cal)) {
    run_temp <- str_replace(run_temp, "Psi calibration=1.00",
                            paste0("Psi calibration=", theta_cal))
  }
  
  #set number of used cpu cores
  run_temp <- str_replace(run_temp, "Nr user Cores=0",
                          paste0("Nr user Cores=", cpu_cores))
  
  
  # save the runfile
  writeLines(run_temp, paste0(work_dir, "runfiles/", runname, ".run"))
  
} # end function make_runfile_lisem()

#2. Make LISEM run ----------------------------------------------------



#' Create an OpenLISEM run
#'
#' @param resolution Number indicating the resolution of the dataset. Currently 
#' 5, 10 and 20 meter are available
#' @param catch_num The number identifier to select a subcatchment. 
#' See ./sources/setup/outpoints_description.csv for subcatchment names and numbers
#' @param swatre_file character string with the name of the used swatre input file.
#' Should be stored in ./sources/setup/calibration
#' @param run_type Either "cal" or "base". cal = calibration run with date specific 
#' maps and rainfall events. base = standard conditions for scenario testing
#' @param do_runfile Boolean. Do you want to make all runfile again? Default = TRUE
#' @param NBS_num Number of the NBS you want to add to the simulation. 0 = no nbs simulated. 
#' The number corresponds to the landuse number in ./sources/setup/tables/lu_NBS_tbl.csv
#' @param cpu_cores Number of cores which are assigned to the OpenLISEM run.
#' @param do_hpc Boolean. Create single runs for manual modelling or make a database
#' to send to an hpc. Default = FALSE
#' @param dir_name Character. Additional folder name to place the produced data.
#' Will be placed at ./LISEM_runs/hpc_runs/**dir_name** Should end with a "/"!. 
#' Only works if do_hpc = TRUE
#' @param inith_cal Calibration factor multiplying inithead for the whole 
#' catchment. Only makes sense for calibrartion events, but also works for base runs.
#' When you want to use the precalculated initial head instead of a homogeneous value,
#' Add 100 to the calibration factor, so 100 + 1.05 = 101.05. The code will adjust this back.
#' Also make sure that the precalculated values are available as maps in ./spatial_data
#' @param con_type default = wrl1. When run_type == base different conditions in terms of 
#' rainfall events and initial heads can be simulated. The rainfall files must be manually
#' prepared and the correct conditions must be added to:
#' './sources/setup/tables/condition_settings.csv' see manual.pdf for explanation 
#' @param urban_rain default = TRUE. For special cases, simulations without precipitation
#' on urban areas can be activated use urban_rain = FALSE to exclude rain from urban areas
#' This will also switch of the storm drain which are simulated below the streets in 
#' urban areas.
#' 
#' @returns creates a map and runfile dataset to run OpenLISEM
#'

create_lisem_run <- function(
    resolution = NULL,
    catch_num = NULL,
    swatre_file = "base_swatre_params.csv",
    run_type = "",
    do_runfile = TRUE,
    NBS_num = 0,
    cpu_cores = 0,
    do_hpc = FALSE,
    dir_name = "",
    inith_cal = NULL,
    con_type = "wrl1",
    urban_rain = TRUE) 
{
  
  # set some triggers
  # select run type
  if (run_type == "cal") {
    do_ndvi = TRUE
  } else if (run_type == "base") {
    do_ndvi = FALSE
  } else {
    print("ERROR: wrong run_type. Choose from: cal OR base")
    return()
  }
  
  # check if it is a base run, or simulation of a NBS
  if (NBS_num != 0) {
    do_NBS = TRUE
  } else {
    do_NBS = FALSE
  }
  
  # change directories etc if doing hpc run
  if (do_hpc == FALSE) {
    ### prepare and/or copy all maps and table in the run dir/maps
    points <- read_csv("sources/setup/outpoints_description.csv")
    
    catch_info <- points %>%
      filter(point == catch_num) %>%
      filter(cell_size == resolution)
    
    # copy basemaps to a lisem_runs folder
    catch_dir <- paste0(catch_info$subcatch_name, "_", catch_info$cell_size, "m/")
    base_dir <- paste0("LISEM_data/subcatchments/", catch_dir)
    
    
    #adjust folder name when simulating NBS
    if (NBS_num > 0 && NBS_num < 100) {
      NBS_desc <- read_csv("sources/setup/tables/lu_NBS_tbl.csv") %>%
        filter(lu_nr == NBS_num)
      NBS_name <- NBS_desc$description
      catch_dir <- paste0(catch_info$subcatch_name, "_", catch_info$cell_size, 
                          "m_", NBS_name, "/")
    } else if (NBS_num > 100) {
      scen_map <- dir(paste0(base_dir, "maps/"), paste0("^", NBS_num))
      NBS_name <- str_remove(scen_map, ".map")
      catch_dir <- paste0(catch_info$subcatch_name, "_", catch_info$cell_size, 
                          "m_", NBS_name, "/")
    }
    
    if (run_type == "cal") {
      catch_dir <- paste0(catch_info$subcatch_name, "_", catch_info$cell_size, "m_cal/")
    }
    
    run_dir <- paste0("LISEM_runs/", catch_dir)
    
  } else if (do_hpc == TRUE) {
    # copy basemaps to a lisem_runs folder
    catch_dir <- paste0(catch_num, "_", resolution, "m/")
    base_dir <- paste0("LISEM_data/hpc_subcatchments/", catch_dir)
    
    #adjust folder name when simulating NBS
    if (NBS_num > 0 && NBS_num < 100) {
      NBS_desc <- read_csv("sources/setup/tables/lu_NBS_tbl.csv") %>%
        filter(lu_nr == NBS_num)
      NBS_name <- NBS_desc$description
      catch_dir <- paste0(catch_num, "_", resolution, "m_", NBS_name, "/")
    } else if (NBS_num > 100) {
      scen_map <- dir(paste0(base_dir, "maps/"), paste0("^", NBS_num))
      NBS_name <- str_remove(scen_map, ".map")
      catch_dir <- paste0(catch_num, "_", resolution, "m_", NBS_name, "/")
    }
    
        run_dir <- paste0("LISEM_runs/hpc_runs/", dir_name, catch_dir)
    
  } else {
    print("ERROR: set do_hpc to TRUE or FALSE")
    return()
  }
  
  # create subdir for the run
  if (!dir.exists(run_dir)) {
    dir.create(run_dir, recursive = TRUE)
  }
  
  # create the following folders in the run_dir: maps, swatre, runfiles
  dirs <- c("maps", "swatre", "runfiles")
  for (dir in dirs) {
    dir_path <- paste0(run_dir, dir)
    if (!dir.exists(dir_path)) {
      dir.create(dir_path)
    }
  }
  
  base_maps <- readLines("sources/base_maps.txt")
  
  # Add NBS maps if simulating NBS
  if (NBS_num != 0) {
    nbs_map <- dir(paste0(base_dir, "maps/"), paste0("^", NBS_num, ".*"))
    base_maps <- c(base_maps, nbs_map)
  }
  
  # copy the maps to the run_dir
  subdir <- paste0(run_dir, "maps/")
  for (map in base_maps) {
    file.copy(paste0(base_dir, "maps/", map), paste0(subdir, map), 
              overwrite = TRUE)
  }
  
  # copy all inithead files
  if (run_type == "cal") {
    ih_maps <- dir(paste0(base_dir, "maps/"), pattern = "ih2")
    for (map in ih_maps) {
      file.copy(paste0(base_dir, "maps/", map), paste0(subdir, map), 
                overwrite = TRUE)
    }
  }
  
  #copy landuse and channel table to subdir
  # make a difference based on NBS simulations
  if (NBS_num != 0) {
    file.copy(from = "sources/setup/calibration/lu_nbs.tbl", to = paste0(subdir, "lu.tbl"), overwrite = T)
  } else {
    file.copy(from = "sources/setup/calibration/lu.tbl", to = subdir, overwrite = T)
  }
  
  file.copy(from = "sources/setup/tables/chan.tbl", to = subdir, overwrite = T)
  
  # create landuse calibration table: used in prepare_ndvi.mod
  # NOTE - the calibration for RR and Mannings N is already taken into account 
  # when making the landuse table: prepare_landuse_table.R
  # The Ksat calibration is used in the SWATRE files preparation.
  cal_lu <- read_csv("sources/setup/calibration/calibration_landuse.csv") %>%
    select(-cal_comment)
  nms <- as.character(seq(0, ncol(cal_lu) - 1))
  names(cal_lu) <- nms
  write.table(cal_lu, file = "sources/setup/calibration/cal_lu.tbl",
              sep = " ", row.names = FALSE,
              quote = FALSE)
  file.copy(from = "sources/setup/calibration/cal_lu.tbl", to = subdir, overwrite = T)
  
  # optional: copy NDVI maps to the dir 
  if (do_ndvi == TRUE) {
    ndvi_maps<- dir(paste0(base_dir, "maps/"), pattern = "ndvi")
    for (map in ndvi_maps) {
      file.copy(paste0(base_dir, "maps/", map), paste0(subdir, map), 
                overwrite = TRUE)
    }
  }
  
  # set condition to enable flow barriers on cell borders to false by default.
  # if NBS measure requiring flow barriers is included it will be switched to true later on.
  do_flowbarriers <- FALSE
  
  ### start running scripts
  # update the landuse map and DEM, to include the NBS
  if (NBS_num != 0) {
  
    # rename the NBS map, for easier coding
    file.copy(paste0(subdir, nbs_map), paste0(subdir, "nbs.map"), overwrite = T)
    
    # keep the original landuse map
    file.copy(paste0(subdir, "landuse.map"), paste0(subdir, "landuse_base.map"),
              overwrite = TRUE)  
    

    # check if we deal with a multiple NBS scenario
    if (NBS_num > 100) (single_nbs = FALSE) else (single_nbs = TRUE)
    
    if (single_nbs == FALSE) {
      # find which NBS numbers are included in the scenario
      # load map with terra
      map <- rast(paste0(subdir, nbs_map))
      # make matrix
      mat <- as.matrix(map)
      # find unique values
      nums <- unique(mat)
      # substract 1000 is needed to correct for graften effect
      nums <- unique(ifelse(nums > 1000, nums - 1000, nums))
      nums <- c(nums[!is.nan(nums)])
      
      # save the scenario map as landuse map
      file.copy(paste0(subdir, "nbs.map"), paste0(subdir, "landuse.map"),
                overwrite = TRUE)  
      
    }
    
    if (single_nbs == TRUE) {
      # adjust landuse map
      
      # check if the input map contains Landscape elements
      # if yes, the value in the input maps that needs to be changed is not
      # 1 but 2, this is done in the pcraster script.
      do_LE <- if(NBS_desc$do_LE == TRUE) 1 else 0
      
      pcr_script(
        script = paste0("prepare_nbs.mod ", NBS_num, " ", do_LE),
        script_dir = "sources/pcr_scripts",
        work_dir = subdir
      )
      
      # also fill nums with just 1 number in case of single_nbs
      nums <- NBS_num
      
    }
    
    # adjust the DEM for landscape elements
    # keep the original dem
    file.copy(paste0(subdir, "dem.map"), paste0(subdir, "dem_base.map"),
              overwrite = TRUE)
    
    # load the file with NBS properties for LE elements
    nbs_prop <- read_csv("sources/setup/tables/nbs_properties.csv")
    
    # in case of multiple follow the correct order
    # filter the numbers from nums that need to be executed
    measures <- c(19, 17, 20, 21, 29, 30) # specific order of adding the measures
    nums <- measures[measures %in% nums]
    
    for (i in seq_along(nums)) {
      n = nums[i]
      
      # swales - 17
      if (n == 17) {
        # find properties from table
        prop <- nbs_prop %>%
          filter(lu_nr == n)
        
        swale_width <- filter(prop, property == "swale_width")$value # [m] give the width in meters of the ditch of the swale
        swale_depth <- filter(prop, property == "swale_depth")$value # [m] the difference between the top of the dike and deepest
        
        # adjust pcraster script if this is a scenario of single nbs simulation
        if(single_nbs == TRUE) single <- 1 else single = 0
        
        # run script to make swales in the dem
        pcr_script(
          script = paste0("swales.mod ", swale_depth, " ", swale_width, " ", single),
          script_dir = "sources/pcr_scripts",
          work_dir = subdir
        )
      }
      
      # terraces / graften - 19
      if (n == 19) {
        # adjust pcraster script if this is a scenario or single nbs simulation
        if(single_nbs == TRUE) single <- 1 else single = 0
        

        # find properties from table
        prop <- nbs_prop %>%
          filter(lu_nr == n)
        
        terrace_spacing <- filter(prop, property == "terrace_spacing")$value 
        # [m] the contour elevation spacing of the designed terraces
        # this should correspond to the input map
        desired_slope <- filter(prop, property == "desired_slope")$value  
        # [%] the desired slope of the 'flat' sections 
        
        slope_deg <- (atan(desired_slope/100) * 180) / pi
        pcr_script(
          script = paste0("terraces.mod ", terrace_spacing, " ", desired_slope, " ", single),
          script_dir = "sources/pcr_scripts",
          work_dir = subdir
        )
        # use SAGA GIS fill_sinks (wang & liu) to smooth the terraces!
        gdal_translate(paste0(subdir, "ter_dem_part.map"), paste0(subdir, "ter_dem_part.sdat"), of = "SAGA")
        RSAGA::rsaga.fill.sinks(in.dem = paste0(subdir, "ter_dem_part.sgrd"), 
                                out.dem = paste0(subdir, "ter_dem_part_filled.sgrd"),
                                minslope = slope_deg,
                                method = "wang.liu.2006")
        gdal_translate(src_dataset = paste0(subdir, "ter_dem_part_filled.sdat"), 
                       dst_dataset = paste0(subdir, "ter_dem_part_filled.map"), 
                       of = "PCRASTER", oo = "PCRASTER_VALUESCALE=VS_SCALAR")
        
        # in pcraster combine adjusted dem with original dem
        pcrcalc(options = "dem.map=cover(if(terrace.map > 0 and ter_dem_part_filled.map > 0, ter_dem_part_filled.map, dem_base.map), dem_base.map)", 
                work_dir = subdir)
        
        
        if (single_nbs == FALSE) {
          # restore the nbs.map for further computations
          file.remove(paste0(subdir, "nbs.map"))
          file.rename(paste0(subdir, "nbs_lu.map"), paste0(subdir, "nbs.map"))
          # adjust the landuse.map to not have the high graften values
          file.copy(paste0(subdir, "nbs.map"), paste0(subdir, "landuse.map"),
                    overwrite = TRUE)  
        }
        
      }
      
      # infiltratiestroken - 20
      if (n == 20) {
        # adjust pcraster script if this is a scenario of single nbs simulation
        if(single_nbs == TRUE) single <- 1 else single = 0
        
        pcr_script(
          script = paste0("infiltrationstrips.mod ", single),
          script_dir = "sources/pcr_scripts",
          work_dir = subdir)
      }
      
      
      # waterbuffers - 21
      if (n == 21) {
        # find properties from table
        prop <- nbs_prop %>%
          filter(lu_nr == n)
        
        pond_volume  <- filter(prop, property == "pond_volume")$value 
        # [m3] give the design volume of the ponds
        
        # adjust pcraster script if this is a scenario of single nbs simulation
        if(single_nbs == TRUE) single <- 1 else single = 0
        
        # run script to make ponds in dem
        pcr_script(
          script = paste0("retentionponds.mod ", pond_volume, " ", single),
          script_dir = "sources/pcr_scripts",
          work_dir = subdir)
        
      }    
      
      # Tijdelijke overstromingsgebieden - 29
      if (n == 29) {
        # find properties from table
        prop <- nbs_prop %>%
          filter(lu_nr == n)
        
        max_damheight  <- filter(prop, property == "max_damheight")$value 
        # [m] give the max height of dams compared to original dem elevation
        
        # adjust pcraster script if this is a scenario of single nbs simulation
        if(single_nbs == TRUE) single <- 1 else single = 0
        
        # add flood dams to dem with pcraster script
        # creates four rasters with height values for flow barriers at N, E, S, W cell borders
        pcr_script(
          script = paste0("flood_dams.mod ", max_damheight, " ", single),
          script_dir = "sources/pcr_scripts",
          work_dir = subdir)

      }    
      
      # checkdams - 30
     if (n == 30) {
       
       # set condition to true to enable flow barriers in runfile
       do_flowbarriers <- TRUE
       
       # find properties from table
        prop <- nbs_prop %>%
          filter(lu_nr == n)
        
        flowbarrier_maxheight  <- filter(prop, property == "checkdam_maxheight")$value 
        # [m] give the maximum height that flow barriers will have
        
        flowbarrier_minheight  <- filter(prop, property == "checkdam_minheight")$value 
        # [m] give the minimum height that flow barriers will have
        
        channel_depth <- filter(prop, property == "cd_channel_depth")$value
          
        channel_manning <- filter(prop, property == "cd_channel_manning")$value
        
        # adjust pcraster script if this is a scenario of single nbs simulation
        if(single_nbs == TRUE) single <- 1 else single = 0
        
        # add flood dams to dem with pcraster script
        pcr_script(
          script = paste0("checkdams.mod ", flowbarrier_maxheight, " ", flowbarrier_minheight, " ", single, 
                          " ", channel_depth, " ", channel_manning),
          script_dir = "sources/pcr_scripts",
          work_dir = subdir)
        
      }   
    }
  
  # clean up  
  file.remove(paste0(subdir, "nbs.map"))
  }
  
  # run pcraster script to finalize run database.
  # ldd dependend maps are calculated differently for hpc runs, split in two scripts
  if (do_hpc == FALSE) {
    pcr_script(
      script = "prepare_ldd_db.mod",
      script_dir = "sources/pcr_scripts",
      work_dir = subdir
    )
  } else {
    # channels are used to create outlets
    pcr_script(
      script = "prepare_hpc_db.mod",
      script_dir = "sources/pcr_scripts",
      work_dir = subdir
    )
  }
  
  # create the correct ID.map, depends on:
  # if run_type == "base' set to 1
  # if urban_rain == FALSE set bua to -1
  # always save as ID.map
  rtype <- ifelse(run_type == "base", 1, 0)
  urain <- ifelse(urban_rain == TRUE, 1, 0)
  
  pcr_script(
    script = paste0("prepare_db.mod ", rtype, " ", urain),
    script_dir = "sources/pcr_scripts",
    work_dir = subdir
  )
  

  # optional run NDVI related script for event based ndvi, per, lai, n
  if (do_ndvi == TRUE) {
    cal_events <- read_csv("sources/selected_events.csv") %>%
      filter(use == "cal")
    events <- str_extract(cal_events$event_start, "\\d*")
    ndvi_ev <- str_remove(events, "^\\d\\d")
    for (j in seq_along(events)) {
      pcr_script(
        script = paste0("prepare_ndvi.mod ",ndvi_ev[j]),
        script_dir = "sources/pcr_scripts",
        work_dir = subdir
      )
    }
  }
  
  # run pcraster script to make storm drains.
  pcr_script(
    script = "storm_drains.mod",
    script_dir = "sources/pcr_scripts",
    work_dir = subdir
  )
  
  #set swatre directories
  if (do_hpc == TRUE) {
    infil_dir <- "LISEM_runs/hpc_runs/swatre/tables/"  
    inp_file <- "LISEM_runs/hpc_runs/swatre/profile.inp"
  } else {
    infil_dir <- paste0(run_dir, "swatre/tables/")  
    inp_file <- paste0(run_dir, "swatre/profile.inp")
  }
  
  if (run_type == "cal") {
    # add runfiles for selected events
    events <- read_csv("sources/selected_events.csv", show_col_types = FALSE) %>%
      filter(use == "cal") %>%
      mutate(ts_start = ymd_hms(event_start),
             ts_end = ymd_hms(event_end),
             str_start = paste0(str_pad(as.character(yday(ts_start)), width = 3,
                                        side = "left", pad = "0"), ":",
                                str_pad(as.character(hour(ts_start) * 60 + minute(ts_start)), width = 4,
                                        side = "left", pad = "0")),
             str_end = paste0(str_pad(as.character(yday(ts_end)), width = 3,
                                      side = "left", pad = "0"), ":",
                              str_pad(as.character(hour(ts_end) * 60 + minute(ts_end)), width = 4,
                                      side = "left", pad = "0")))
    
    for (i in seq_along(events$event_start)) {
      #make baseflow
      date_event <- str_remove_all(as.character(date(events$ts_start[i])), "-")
      baseqtbl <- read_csv("sources/base_flow_cal_events.csv",show_col_types = FALSE) %>%
        filter(date == str_remove_all(as.character(date(events$ts_start[i])), "-")) %>%
        select(-date)
      nms <- as.character(seq(0, ncol(baseqtbl) - 1))
      names(baseqtbl) <- nms
      #write space delimited tbl with colnumbers instead of names
      write.table(baseqtbl, file = paste0(subdir, "baseq.tbl"),
                  sep = " ", row.names = FALSE,
                  quote = FALSE)
      # run pcraster script to make baseflow map.
      pcr_script(
        script = "baseflow_calibration.mod",
        script_dir = "sources/pcr_scripts",
        work_dir = subdir
      )
      
      file.rename(paste0(subdir, "baseflow.map"),
                  paste0(subdir, "baseflow_", date_event, ".map"))
      
      #make an additional results directory for each standard event
      dir <- paste0("res_", date_event)
      dir_path <- paste0(run_dir, dir)
      if (!dir.exists(dir_path)) {
        dir.create(dir_path)
      }
      
      # make runfile  
      if (do_runfile == TRUE) {
        
        message("Making run file")
        make_runfile_lisem(
          work_dir = run_dir,
          infil_dir = infil_dir,  
          inp_file = inp_file,
          evdate = date(events$ts_start[i]),
          start_time = events$str_start[i],
          end_time = events$str_end[i],
          resolution = resolution,
          do_ndvi_run = do_ndvi,
          run_type = run_type,
          theta_cal = inith_cal,
          cpu_cores = cpu_cores,
          do_hpc = do_hpc,
          urban_rain = urban_rain,
          do_flowbarriers = do_flowbarriers
        )
      }
    } # end date specific loop
  } # end run_type = "cal"
  
  if (run_type == "base") {
    if (do_runfile == TRUE) {
      # load the condition settings
      cons <- read_csv("sources/setup/tables/conditions_settings.csv") |> 
        filter(con == con_type) |> 
        pivot_wider(names_from = "var", values_from = "val", values_fn = list)
      
      if (nrow(cons) == 0) {stop("condition type not present in conditions_settings.csv\n check manual.pdf for more info")}
      
      # loop over standard events in stead of dates
      
      #special case for wrl1 for backward compatibility
      rains <- unlist(cons$rain)
      initheads <- unlist(cons$inith)
      if (con_type == "wrl1") {
        initheads <- c("wet", "dry")
      }
      standard_ev <- expand_grid(rains, initheads) %>%
        mutate(ev = paste0(con_type, "_", rains, "_", initheads))
      standard_ev <- standard_ev$ev

      #make an additional results directory for each standard event
      dirs <- paste0("res_", standard_ev)
      for (dir in dirs) {
        dir_path <- paste0(run_dir, dir)
        if (!dir.exists(dir_path)) {
          dir.create(dir_path)
        }
      }
      # make runfile  
      message("Making run file")
      
      for (i in seq_along(standard_ev)) {
        make_runfile_lisem(
          work_dir = run_dir,
          infil_dir = infil_dir,  
          inp_file = inp_file,
          evdate = standard_ev[i],
          start_time = "000:0000", #fixed for all standard events
          end_time = "000:1440", #fixed for all standard events
          resolution = resolution,
          do_ndvi_run = do_ndvi,
          run_type = run_type,
          cpu_cores = cpu_cores,
          do_hpc = do_hpc,
          urban_rain = urban_rain,
          do_flowbarriers = do_flowbarriers
        )
      }
    }
  }
  
  # make swatre files for each run,
  # in case of hpc run, make once outside this function
  if (do_hpc == FALSE) {
    source("sources/r_scripts/swatre_input.R")
    make_swatre_tables(cal_file = swatre_file,
                       swatre_dir = paste0(run_dir, "swatre/"),
                       do_NBS = do_NBS)
    
    message("finished run data creation.")
  }
} # end create_lisem_run




