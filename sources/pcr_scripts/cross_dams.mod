#! --matrixtable --lddin --clone mask.map
############################################
# Model: add cross dams on cell borders    #
# Date: 05-11-2026                         #
# Author: Tijs de Pagter                   #
############################################

binding

# input maps
landuse = landuse.map;
dem = dem.map;

initial

area = dem * 0 + 1;

report flowbarriers.map = nominal(if(landuse == 29, 1, 0)); # should be 30 for dams

# need code that creates a .txt file with dam height. this should be done in R, and take a value from the 
# nbs_proverties.csv
