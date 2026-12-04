# process the datasets that have counts data

# DS 1
ds1_counts <- read_excel(here("data/raw/01/01-spp-data.xlsx")) |>
  rename(
    sample = "Station No." # rename a variable
  ) |>
  select(
    !c("...54", "TOTAL")
  ) |>
  mutate(dataset = rep("1", n())) |> # add a dataset column
  relocate(dataset, .before = 1) |>
  pivot_longer(
    -c(dataset, sample),
    names_to = "taxon_code",
    values_to = "count",
    values_drop_na = TRUE
  )

View(ds1_counts)

# write this to data/processed/01
if (!dir_exists(here("data/processed/01"))) {
  dir_create(
    here("data/processed/01")
  )
}

write_csv(
  ds1_counts,
  file = here("data/processed/01/01-spp-counts.csv")
)

# DS 4a
ds4a_counts <- read_excel(here("data/raw/04/04c-spp-data.xlsx")) |>
  rename(
    sample = "Sample" # rename a variable
  ) |>
  mutate(dataset = rep("4a", n())) |> # add a dataset column
  relocate(dataset, .before = 1) |>
  pivot_longer(
    -c(dataset, sample),
    names_to = "taxon_code",
    values_to = "count",
    values_drop_na = TRUE
  )

View(ds4a_counts)

# write this to data/processed/04
if (!dir_exists(here("data/processed/04"))) {
  dir_create(
    here("data/processed/04")
  )
}

write_csv(
  ds4a_counts,
  file = here("data/processed/04/04a-spp-counts.csv")
)

# DS 4b --> there are only 2 data points here where there is count information available, so i will wait til later for this

#DS 5a --> but not sure if this is actually count data or percentage, as it sums to between 84-100. will not include for now

#DS 5c
ds5c <- read_excel(
  here("data/raw/05/05-spp-data.xlsx"),
  sheet = "Nesterovich Data",
  skip = 1L
) |> 
  select(
    !c( cruise, number, lat, long, station, Species)
    )

View(ds5c)

# now lets revert back to counts
# Identify the index of "Total Counted"
tc_index <- which(names(ds5c) == "Total")

# Get the names of the percentage columns (to the right of "Total Counted")
percent_cols <- names(ds5c)[(tc_index + 1):ncol(ds5c)]

# Create count columns, remove percentage columns, and move "Total Counted" to the end
ds5c_counts <- ds5c %>%
  mutate(across(
    .cols = all_of(percent_cols),
    .fns = ~ round(.x / 100 * `Total`),
    .names = "{.col}_count"
  )) %>%
  select(-all_of(percent_cols)) %>%
  relocate(`Total`, .after = last_col())|>
  mutate(
    dataset = rep("5c", n()),
    sample=SAMPLE
  ) %>%
  select(
    !SAMPLE)%>% 
  relocate(dataset, .before = 1)%>%
  pivot_longer(
    -c(dataset, sample),
    names_to = "taxon_code",
    values_to = "count",
    values_drop_na = TRUE
  )  # add a dataset column

View(ds5c_counts)
colnames(ds5c_counts)

ds5c_counts <- ds5c_counts %>%
  mutate(taxon_code = str_remove(taxon_code, "_count$"))


write_csv(
  ds5c,
  file = here("data/processed/05/05c-spp-counts.csv")
)

# DS 7
ds7_counts <- read_excel(here("data/raw/07/07-spp-data.xlsx")) |>
  rename(
    sample = "Sample/ Lab nr" # rename a variable
  ) |>
  select(
    !c(Latitude, Longitude, "Cruise and site nr", "Water depth (m)",
       "...6", "Total nb of counted diatoms",
       "Nb frustules/g dry sediment",
       "Nb valves /g dry sediment"
    )
  ) |>
  mutate(dataset = rep("7", n())) |> # add a dataset column
  relocate(dataset, .before = 1) |>
  pivot_longer(
    -c(dataset, sample),
    names_to = "taxon_code",
    values_to = "count",
    values_drop_na = TRUE
  )

View(ds7_counts)

# write this to data/processed/07
if (!dir_exists(here("data/processed/07"))) {
  dir_create(
    here("data/processed/07")
  )
}

write_csv(
  ds7,
  file = here("data/processed/07/07-spp-counts.csv")
)

# DS 9

ds9_counts <- read_excel(here("data/raw/09/09-spp-data.xlsx"),
                  sheet = "diatom counts") |>
  rename(
    sample = Site
  ) |>
  mutate(
    dataset = rep("9", n()),
    sample = as.character(sample)
  ) |> # add a dataset column
  relocate(dataset, .before = 1) |>
  pivot_longer(
    -c(dataset, sample),
    names_to = "taxon_code",
    values_to = "count",
    values_drop_na = TRUE
  )

View(ds9_counts)

write_csv(
  ds9_counts,
  file=here("data/processed/09/09-spp-counts.csv")
)

# DS 10
ds10 <- read_excel(here("data/raw/10/10-spp-data.xlsx"))

# remove the blank row and the row with the absolute abundances in the core, keep row 1 as your total counted
ds10 <- ds10[-c(2, 3, 4), ]

ds10 <- ds10 |>
  mutate(
    across(
      .cols = where(
        ~ is.character(.x)
      ) & !matches("Sample"),
      .fns = ~ as.numeric(.x)
    )
  ) |>
  pivot_longer(
    cols = !Sample,
    names_to = "sample",
    values_to = "value"
  ) |>
  pivot_wider(
    names_from = "Sample",
    values_from = "value"
  )
  

View(ds10)
colnames(ds10)

# Identify the index of "Total Counted"
tc_index <- which(names(ds10) == "Total Counted")

# Get the names of the percentage columns (to the right of "Total Counted")
percent_cols <- names(ds10)[(tc_index + 1):ncol(ds10)]

# Create count columns, remove percentage columns, and move "Total Counted" to the end
ds10_counts <- ds10 %>%
  mutate(across(
    .cols = all_of(percent_cols),
    .fns = ~ round(.x / 100 * `Total Counted`),
    .names = "{.col}_count"
  )) %>%
  select(-all_of(percent_cols)) %>%
  relocate(`Total Counted`, .after = last_col())|>
  mutate(
    dataset = rep("10", n())
  ) |> 
  relocate(dataset, .before = 1)%>%
  pivot_longer(
    -c(dataset, sample),
    names_to = "taxon_code",
    values_to = "count",
    values_drop_na = TRUE
  )  # add a dataset column

View(ds10_counts)
head(ds10_counts)

ds10_counts <- ds10_counts %>%
  mutate(taxon_code = str_remove(taxon_code, "_count$"))

########################

# write this to data/processed/10
if (!dir_exists(here("data/processed/10"))) {
  dir_create(
    here("data/processed/10")
  )
}

write_csv(
  ds10_counts,
  file = here("data/processed/10/10-spp-counts.csv")
)

#####################
head(ds1_counts)
head(ds4a_counts)
head(ds7_counts)
head(ds9_counts)
head(ds10_counts)

## join all data sets
all_counts <- ds1_counts |>
  bind_rows(
    ds4a_counts,
    ds5c_counts,
    ds7_counts,
    ds9_counts,
    ds10_counts
  )

write_csv(
  all_counts,
  file = here("data/processed/combined-diatom-counts-long.csv")
)

###################### add mardi-code script

###############################################################################
#                                                                             #
#                              MARDI code addition                            #
#                                                                             #
###############################################################################
# This script will take the combined raw data set and add
# a MARDI CODE for each taxon

# packages
library("readr")
library("fs")
library("googledrive")
library("stringr")
library("readxl")

# check if we have the Mardi code translation file
# if we don't, download it
dict_fn <- here("data/mardi-species-dictionary-long.xlsx")
if (!fs::file_exists(dict_fn)) {
  ## MARDI species dictionary
  drive_download("W3 species-dictionary-long.xlsx",
                 path = dict_fn)
}

# Load the dictionary
mardi_dict <- read_excel(dict_fn, na = c("", "NA"))

# Need to clean the dictionary a bit

# this is removing the dataset 10s in the code
# dataset_id was numeric in the xlsx file, delete the ".0"
mardi_dict <- mardi_dict |>
  mutate(
    dataset_id = str_replace_all(dataset_id, "\\.0$", "")
  )

# Data set 9 was deleted so those have blank codes
mardi_dict <- mardi_dict |>
  filter(!is.na(mardi_code))

# Data set 4 was split to 4A and 4B, so we can delete any row
# with dataset_id == 4
mardi_dict <- mardi_dict |>
  filter(!dataset_id == "4")

# Standardise to 4a, 4b, 5a, etc
mardi_dict <- mardi_dict |>
  mutate(
    dataset_id = str_to_lower(dataset_id)
  )

# Remove all the NA in dataset_code
mardi_dict <- mardi_dict |>
  filter(
    !is.na(dataset_code)
  )

# Remove any "\n" in dataset_code
mardi_dict <- mardi_dict |>
  mutate(
    dataset_code = str_replace_all(dataset_code, "[\n]", "")
  )

# load the combined data

head(mardi_dict)

# this is to see which names aren't common between the all_counts and mardi_dict
mardi_diatom <- all_counts |>
  anti_join(
    mardi_dict,
    by = join_by(taxon_code == dataset_code)
  ) |>
  distinct(
    taxon_code, .keep_all = TRUE
  ) |>
  arrange(
    dataset, taxon_code
  )

View(mardi_diatom)

mardi_diatom_harmon <- all_counts |>
  left_join(
    mardi_dict,
    by = join_by(taxon_code == dataset_code, dataset == dataset_id)
  ) |>
  select(
    !taxon_code
  )

View(mardi_diatom_harmon)

# for the workshop quickly add a map for some taxa
# move this to it's own script soon

# packages
library("janitor")
library("dplyr")
library("readxl")
library("sf")
library("rnaturalearth")
library("rnaturalearthdata")
library("stringr")
library("ggplot2")
library(RColorBrewer)


# load the site metadata
mardi_meta <- read_excel(here("data/mardi-site-metadata.xlsx"))

# right now there is a ...19 column, delete it if it exists
if ("...19" %in% names(mardi_meta)) {
  mardi_meta <- mardi_meta |>
    select(
      !`...19`
    )
}


# clean the column names
mardi_meta <- mardi_meta |>
  janitor::clean_names() |>
  mutate(
    diatom_dataset = str_replace(diatom_dataset, "\\.0", "")
  ) |>
  mutate(
    site_id_in_dataset = case_when(
      diatom_dataset == "9" ~ str_replace(site_id_in_dataset, "\\.0$", ""),
      .default = site_id_in_dataset
    ),
    diatom_dataset = str_to_lower(diatom_dataset)
  )

# check which sites/samples are in the diatom data
mardi_diatom |>
  anti_join(
    mardi_meta,
    by = join_by(sample == site_id_in_dataset, dataset == diatom_dataset)
  ) |>
  distinct(
    sample, .keep_all = TRUE
  ) |>
  select(
    dataset, sample
  )

View(mardi_diatom)


head(mardi_diatom_harmon)
View(mardi_diatom_harmon)

# Gavin's map code

# keep only the datasets with these 2 taxa
# map of relative abundance of some taxa
mardi_diatom_harmon_sf <- mardi_diatom_harmon |>
  filter(
    mardi_code %in% c("THA ARS", "FRS OCE", "NEO SEM", "CHA SPP", "THA GRA")
  ) |>
  pivot_wider(
    names_from = "mardi_code",
    values_from = "count",
    values_fn = \(x) sum(x, na.rm = TRUE),
    values_fill = 0
  ) |>
  # First left join based on 'sample' == 'site_id_in_dataset'
  left_join(
    mardi_meta |> select(site_id_in_dataset, alt_id_in_dataset, lat_dec, lon_dec, diatom_dataset),
    by = c("sample" = "site_id_in_dataset", "dataset" = "diatom_dataset")
  )


mardi_diatom_harmon_sf <- mardi_diatom_harmon_sf |>
  filter(!is.na(lon_dec) & !is.na(lat_dec)) |>
  st_as_sf(coords = c("lon_dec", "lat_dec"), crs = 4326)

write.csv(mardi_diatom_harmon, file="harmonised_MARDI_counts_Oct2025.csv")

world <- ne_countries(scale = "medium", returnclass = "sf")

mardi_diatom_harmon_sf |>
  ggplot() +
  geom_sf(aes(colour = `THA ARS`), size=2) +
  scale_colour_fermenter(type="seq", palette="RdBu", breaks=c(20,40,60,80,100,200,300))+
  geom_sf(data = world) +
  labs(title="Thalassiosira antarctica abundance")+
  coord_sf(crs=st_crs(3995), xlim=c(-6000000, 6000000), ylim=c(-6000000, 6000000))+
  theme_bw()

mardi_diatom_harmon_sf |>
  ggplot() +
  geom_sf(aes( colour= `FRS OCE`), size=2) +
  scale_colour_fermenter(type="seq", palette="RdBu", limits=c(0,400), breaks=c(0,20,40,60,80,100,150,200,400))+
  geom_sf(data = world) +
  labs(title="Fragilariopsis oceanica abundance")+
  coord_sf(crs=st_crs(3995), xlim=c(-6000000, 6000000), ylim=c(-6000000, 6000000))+
  theme_bw()

mardi_diatom_harmon_sf |>
  ggplot() +
  geom_sf(aes( colour= `NEO SEM`),size=2) +
  scale_colour_fermenter(type="seq", palette="RdBu", limits=c(0,100), breaks=c(seq(0,100, by=10)))+
  geom_sf(data = world) +
  labs(title="Neodenticula seminae abundance")+
  coord_sf(crs=st_crs(3995), xlim=c(-6000000, 6000000), ylim=c(-6000000, 6000000))+
  theme_bw()

mardi_diatom_harmon_sf |>
  ggplot() +
  geom_sf(aes( colour= `CHA SPP`)) +
  scale_colour_fermenter(type="seq", palette="RdBu", limits=c(0,200))+
  geom_sf(data = world) +
  coord_sf(crs=st_crs(3995), xlim=c(-6000000, 6000000), ylim=c(-6000000, 6000000))+
  theme_bw()

mardi_diatom_harmon_sf |>
  ggplot() +
  geom_sf(aes( colour= `THA GRA`)) +
  scale_colour_fermenter(type="seq", palette="RdBu", limits=c(0,300), breaks=c(0,20,40,60,80,100,150,200,300))+
  geom_sf(data = world) +
  coord_sf(crs=st_crs(3995), xlim=c(-6000000, 6000000), ylim=c(-6000000, 6000000))+
  theme_bw()

