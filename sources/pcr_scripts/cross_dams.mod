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

initial

area = dem * 0 + 1;

# assign value to raster according to drainage direction:
# SW: 1, S = 2, SE = 3, W = 4, E = 6, NW = 7, N = 8, NE = 9

report flowbarn.map = scalar(if((lddir == 8 or lddir == 7 or lddir == 9) and landuse == 30, 0.5, 0));

report flowbare.map = scalar(if((lddir == 6 or lddir == 3 or lddir == 9) and landuse == 30, 0.5, 0));

report flowbars.map = scalar(if((lddir == 2 or lddir == 1 or lddir == 3) and landuse == 30, 0.5, 0));

report flowbarw.map = scalar(if((lddir == 4 or lddir == 1 or lddir == 7) and landuse == 30, 0.5, 0));