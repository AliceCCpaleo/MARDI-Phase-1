library(ggspatial)
library(ggplot2)
library(rnaturalearth)
library(dplyr)

# load in the data
mardic_cond_env <- read_rds(file=here("data/processed/mardi_env_condensed.rds"))

mardic_cond_env_sf <- mardic_cond_env %>%
  filter(!is.na(lon_dec), !is.na(lat_dec))

mardic_cond_env_sf <- st_as_sf(mardic_cond_env_sf,
                               coords = c("lon_dec", "lat_dec"),
                               crs = "EPSG:4326"
)

# Get country outlines
world <- ne_countries(scale = "medium", returnclass = "sf")

mardic_cond_env_sf |>
  ggplot() +
  geom_sf(aes(colour = `THA KUS`), size=2) +
  scale_colour_fermenter(type="seq", palette="RdBu", limits=c(0,1), breaks=seq(0,1,by=0.1))+
  geom_sf(data = world) +
  labs(title="Thalassiosira antarctica abundance")+
  coord_sf(crs=st_crs(3995), xlim=c(-6000000, 6000000), ylim=c(-6000000, 6000000))+
  theme_bw()+
  facet_wrap(~ds_name)

# change the name from THA KUS to your code of interest and the associated label (labs title=)
mardic_cond_env_sf |>
  ggplot() +
  geom_sf(aes(colour = ifelse(`THA KUS` > 0, "green3", "grey")), size = 2) +
  scale_colour_identity() +  # use the colors directly
  geom_sf(data = world) +
  labs(title = "Thalassiosira KUS abundance (green = >0)") +
  coord_sf(crs = st_crs(3995), xlim = c(-6000000, 6000000), ylim = c(-6000000, 6000000)) +
  theme_bw() +
  facet_wrap(~ds_name)


# Count total occurrences of THA KUS > 0, change name as you want
sum(mardic_cond_env_sf$`THA KUS` > 0.00, na.rm = TRUE)