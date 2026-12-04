###################################
# Diversity across space
library(codyn)
library(rnaturalearth)
library(ggplot2)
library(dplyr)
library(patchwork)

# lets see how diversity varies across space

#now calculate diversity - this will use the already long format mardi_diatom_harmon
head(mardi_diatom_harmon)

MARDI_shannons <- community_diversity(df = mardi_diatom_harmon, # (needs long table format)
                                      time.var = "sample",
                                      abundance.var = "percentage", 
                                      metric = "Shannon")

head(MARDI_shannons)
head(mardi_meta)

MARDI_shannons <- MARDI_shannons %>%
  mutate(site_id_in_dataset= sample)

# now i need to reattach this to the core locations etc
MARDI_shannons <- MARDI_shannons %>%
  left_join(mardi_meta, by="site_id_in_dataset")

head(MARDI_shannons)


# make a map of the diversity over space

MARDI_shannons_clean <- MARDI_shannons %>%
  filter(!is.na(lon_dec) & !is.na(lat_dec))

mardi_shannons_sf <- st_as_sf(MARDI_shannons_clean,
                              coords = c("lon_dec", "lat_dec"),
                              crs = "EPSG:4326")

world <- ne_countries(scale = "medium", returnclass = "sf")

mardi_shannons_sf|>
  ggplot() +
  geom_sf(aes(colour=Shannon), size=2) +
  geom_sf(data = world, fill="grey60", colour="black") +
  scale_shape_manual(values=c(21:25, 21:25, 21:25, 21:25, 21:25, 21:25, 21:25, 21:25, 21:25, 21:25, 21:25))+
  scale_colour_fermenter(palette="YlOrRd", limits=c(1,4), breaks=seq(1,4, by=0.5), direction = 1)+
  labs(title="Surface samples: Diatom diversity (Shannon)")+
  coord_sf(crs=st_crs(3995), xlim=c(-6000000, 6000000), ylim=c(-6000000, 6000000))+
  theme_bw()

mardi_shannons_sf|>
  ggplot() +
  geom_sf(aes(colour=diatom_dataset)) +
  geom_sf(data = world, fill="grey60", colour="black") +
  labs(title="Datasets in MARDI surface samples")+
  coord_sf(crs=st_crs(3995), xlim=c(-6000000, 6000000), ylim=c(-6000000, 6000000))+
  theme_bw()
