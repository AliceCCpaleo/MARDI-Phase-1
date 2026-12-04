# Extracing September sea-ice concentrations from NSIDC Sea-ice dataset from 1850 to 2017 - ACC 11-05-23

library(ncdf4)
library(tidync)
library(dplyr)
library(stringr)
library(ggplot2)


#lets load in the netcdf file and look at the variables
ice <- tidync("G10010_sibt1850_v2.0.nc")
print(ice$variable)
str(ice)
# have a look at subsetting by time
# it is in years after 1850
print(ice[6]$transforms$time)

# then I guess we want to subset the file to just the lat/long of interest

# first we subset the nc file so that its a bit smaller and easier to work with
# this is just the most recent 500 data points
ice_NG1 <- hyper_filter(ice, latitude = latitude > 70, time = time >1900)

#then we will extract the nc file into a dataframe, before we filter by your lat/long
ice_NG1df <- ice_NG1 %>% tidync::hyper_tibble(force = T)

head(ice_NG1df)
View(ice_NG1df)
plot(ice_NG1df$time, ice_NG1df$seaice_conc)


#the time component is in days since 1850-01-01, so some conversion of this will be necessary
#possibly with a conversion 

class(ice_NG1df$)
#this is numeric so we need to convert it to date
start <- "1850-01-01"

ST12$date <- (as.Date(ST12$time, origin=start))
head(ST12)

View(ST12)

ST12$date <- as.character(ST12$date)
# so the time component is now in dates (although the class is character), and is a little more understandable, it is from the mid-point
# of each month, so we need to set the variable as a date, and then can extraction either just Sept or
# average for the summer eg

#this code filters the rows using a partial string from the date column
ST12_Sept <- ST12 %>%
  filter(grepl("-09-", date))

View(ST12_Sept)

plot(ST12_Sept$time, ST12_Sept$seaice_conc, type="l")

# this has now worked except the time is not in a very readable format - lets extract the year and 
# create a new variable to plot

ST12_Sept$date <- as.Date(ST12_Sept$date, format(), "%Y")
head(ST12_Sept)

ST12_Sept$year <- format(as.Date(ST12_Sept$date, format("%Y-%m-%d")), "%Y")
ST12_Sept$year <- as.numeric(ST12_Sept$year)
#this is a bit repetition and think could probably remove line 63, but have left it in incase

#then a prettier ggplot to extract and play with

ST12_SeptSeaIce <- ggplot(data=ST12_Sept, aes(year, seaice_conc))+
  geom_point(color="grey20")+
  geom_line(color="grey50", alpha=0.5)+
  geom_smooth(method="gam", formula = y ~ s(x, bs = "cs"))+
  labs(title="September Sea-ice concentration: ST12", x="Year AD", y="Sea-Ice concentration (%)")+
  theme_light()

ST12_SeptSeaIce

###########################
# repeat for your other core locations
