#! --matrixtable --lddin --clone mask.map
############################################
# Model: add cross dams on cell borders    #
# Date: 05-11-2026                         #
# Author: Tijs de Pagter                   #
############################################

binding

# load maps
landuse = landuse_NBS30_test.map;
lddir = ldd.map;
dem = dem.map;

# height of the flow barrier
#barrier_height = ${1};
barrier_height = 0.5;

# barriers lower than this (m) are not drawn
min_height = 0.1; # include as input parameter?

# single nbs (1) or scenario with multiple measures (0)? 
#single = ${2};

initial

area = dem * 0 + 1;
 
# This function currently does nothing, as there is no single measure Stroming map
# for this specific NBS. As such, measure_num will always be 30, this function is only
# included incase a single measure map is made and to be consistent with the rest of the workflow.  
#measure_num = if(single eq 1, 30, 30);

# Identify cells with NBS_ID for cross dams (NBS_ID = 30).
# Assign separate IDs to each line of cells to separate the different dams. 1 clump = 1 seperate barrier.
barriers = clump(landuse == 30); # change 30 to measure_num later

# identify the lowest dem elevation for each barrier
lowest_cellheight = areaminimum(dem, barriers);

# set the maximum barrier height to the lowest dem elevation + barrier height input.
max_height  = lowest_cellheight + barrier_height;

# Identify the actual location of the cell with lowest elevation value.
is_lowest = areaorder(dem, barriers) == 1;

# determine the ldd of the cell with lowest elevation. This will be used as the main drainage direction of the barrier,
main_dd = areamaximum(if(is_lowest then scalar(lddir)), barriers);

# Figure out which cell edges need a barrier, dependent on the main drainage direction.
barrier_N = cover(main_dd == 7 or main_dd == 8 or main_dd == 9, boolean(0));
barrier_S = cover(main_dd == 1 or main_dd == 2 or main_dd == 3, boolean(0));
barrier_E = cover(main_dd == 3 or main_dd == 6 or main_dd == 9, boolean(0));
barrier_W = cover(main_dd == 1 or main_dd == 4 or main_dd == 7, boolean(0));

# Look up for each cell which of their neighbours are also dam cells.
# this is used later to prevent barriers being drawn inbetween dam cells.
dam_s = scalar(landuse == 30); # convert to scalar for downstream function
# for each cell check if there is a dam cell in each cardinal direction
# for example, nobarrier_N checks for each cell if there is a dam cell north of it
nobarrier_N = cover(downstream(ldd(dem * 0 + 8), dam_s), 0) > 0;
nobarrier_S = cover(downstream(ldd(dem * 0 + 2), dam_s), 0) > 0;
nobarrier_E = cover(downstream(ldd(dem * 0 + 6), dam_s), 0) > 0;
nobarrier_W = cover(downstream(ldd(dem * 0 + 4), dam_s), 0) > 0;

# calculate the barrier height per cell.
# barrier height should not exceed the absolute height of the barrier in the lowest cell
height = max_height - dem;
# do not draw barrier if the height is below the minimum height
included_cells = (landuse == 30) and height >= min_height;

# prevent barriers being disconnected by keeping only the parts that are connected to the lowest cell.
# create new clumps from all cells where barriers would be drawn.
connected = clump(included_cells);
# check the IDs of the clumps that contain the lowest cells of each barrier
# for each barrier, only keep cells witch clump ID that matches the ID of the lowest cell.
lowest_id = areamaximum(if(is_lowest then scalar(connected)), barriers);
keep = cover(scalar(connected) == lowest_id, boolean(0));

# Decide which barriers will be drawn.
# barrier_x: if barrier is TRUE for a cell, draw barrier along this cell edge.
# nobarrier_x: if nobarrier is TRUE for a cell, do not draw barrier along this edge to prevent barriers between dam cells.
# keep: draw barriers on cell edges only for cells that will remain connected to the lowest cell
draw_N = keep and barrier_N and not nobarrier_N;
draw_S = keep and barrier_S and not nobarrier_S;
draw_E = keep and barrier_E and not nobarrier_E;
draw_W = keep and barrier_W and not nobarrier_W;

# report flowbar maps for use in LISEM. 
# if(defined(dem)) ensures NA values in original maps do not get a value assigned.
report flowbarn.map = if(defined(dem) then cover(if(draw_N then height), 0));
report flowbars.map = if(defined(dem) then cover(if(draw_S then height), 0));
report flowbare.map = if(defined(dem) then cover(if(draw_E then height), 0));
report flowbarw.map = if(defined(dem) then cover(if(draw_W then height), 0));