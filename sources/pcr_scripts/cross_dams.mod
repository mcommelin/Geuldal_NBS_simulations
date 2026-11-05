#! --matrixtable --lddin --clone mask.map
############################################
# Model: add cross dams on cell borders    #
# Date: 05-11-2026                         #
# Author: Tijs de Pagter                   #
############################################

binding

# input maps
landuse = landuse.map;
drainage_dir = ldd.map;
dem = dem.map;

initial

area = dem * 0 + 1;

# assign value to raster according to drainage direction:
# SW: 1, S = 2, SE = 3, W = 4, E = 6, NW = 7, N = 8, NE = 9

report flowbarriers.map = if(landuse == 30, nominal(drainage_dir), 0); # should be 30 for dams

