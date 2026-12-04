# Download additional oceanic environmental parameters

# use ocean explorer
library(oceanexplorer)

# get data
(WOA <- get_NOAA("salinity", 1, "spring", cache=TRUE))

plot_NOAA(WOA, depth = 100, epsg=3995, rng = c(30,40))

# can then filter the data for a series of locations
# example code
pts <- filter_NOAA(WOA, depth = 1000, coord = list(lon = 20, lat = -46))

# so i could make a df of the geometries of the sites that we're interested in
# then a loop to extract through all of the variables of interest?

# Salinity - monthly, seasonally
# do we need to think about different depths, or just at the surface?

# silicate

# phosphate

# nitrate

# oxygen?