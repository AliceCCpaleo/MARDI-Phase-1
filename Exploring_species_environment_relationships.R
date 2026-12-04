# Plotting Species abundance vs SST/Sea-ice concentrations

library("factoextra")
library("vegan")
library("ggvegan")
library("here")
library("corrplot")
library(gt)
library("dplyr")
library("tidyr")

absent2 <- mardi_diatom |>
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


# this assumes that we have already run and got into the environment the script ' add-mardi-code.R'
mardi_wide <-mardi_diatom_harmon |>
  select(
    -count
  ) %>%
  pivot_wider(
    names_from = "mardi_code",
    values_from = "percentage",
    values_fn = \(x) sum(x, na.rm = TRUE),
    values_fill = 0
  )


# First left join based on 'sample' == 'site_id_in_dataset'
mardi_locs <- mardi_wide %>%
  left_join(
    mardi_meta |> select(mardi_site_id, site_id_in_dataset, alt_id_in_dataset, lat_dec, lon_dec, diatom_dataset, waterdepth_reported_m),
    by = c("sample" = "site_id_in_dataset", "dataset" = "diatom_dataset")
  )

View(mardi_locs)

colnames(mardi_wide)
str(mardi_wide)

# lets just check that we've got all of our datasets by plotting them on a map
basemap <- basemap(
  limits = 40
)

map<- basemap +
  geom_spatial_point(data = mardi_locs, aes(x = lon_dec, y = lat_dec, color = dataset), size = 3) +
 labs(title = "Sample Locations by Dataset Source") +
  theme_minimal()+
  facet_wrap(~dataset)

map

# next i need to combine the diatom data with the environmental outputs (just SST, sea-ice and partial sea-ice at this point)
# first i need to attach MARDI_SiteID into the diatom datset so that i can do a left join


# load in mardi environment
MARDI_environment <- read_rds("MARDI_extracted_SSTs_SeaIce.rds")
head(MARDI_environment)

#now left join the environmental data
mardi_combined <- mardi_locs %>%
  left_join(MARDI_environment, by=c("mardi_site_id"="MARDI_SiteID", "lon_dec"="lon", "lat_dec"="lat"))

colnames(mardi_combined)
nrow(mardi_combined)

# this has the data for each decade and month all within the df, but which to use!
# the SST data is also in kelvin not deg C, so need to convert
# Create a new dataset to store the converted values
mardi_combined_celsius <- mardi_combined

# List of column names to be converted
columns_to_convert <- c(
  "avg_analysed_sst_1980_10", "avg_analysed_sst_1980_11", 
  "avg_analysed_sst_1980_12", "avg_analysed_sst_1980_1",
  "avg_analysed_sst_1980_2", "avg_analysed_sst_1980_3",
  "avg_analysed_sst_1980_4", "avg_analysed_sst_1980_5",
  "avg_analysed_sst_1980_6", "avg_analysed_sst_1980_7",
  "avg_analysed_sst_1980_8", "avg_analysed_sst_1980_9",
  "avg_analysed_sst_1990_1", "avg_analysed_sst_1990_2",
  "avg_analysed_sst_1990_3", "avg_analysed_sst_1990_4",
  "avg_analysed_sst_1990_5", "avg_analysed_sst_1990_6",
  "avg_analysed_sst_1990_7", "avg_analysed_sst_1990_8",
  "avg_analysed_sst_1990_9", "avg_analysed_sst_1990_10",
  "avg_analysed_sst_1990_11", "avg_analysed_sst_1990_12",
  "avg_analysed_sst_2000_1", "avg_analysed_sst_2000_2",
  "avg_analysed_sst_2000_3", "avg_analysed_sst_2000_4",
  "avg_analysed_sst_2000_5", "avg_analysed_sst_2000_6",
  "avg_analysed_sst_2000_7", "avg_analysed_sst_2000_8",
  "avg_analysed_sst_2000_9", "avg_analysed_sst_2000_10",
  "avg_analysed_sst_2000_11", "avg_analysed_sst_2000_12",
  "avg_analysed_sst_2010_1", "avg_analysed_sst_2010_2",
  "avg_analysed_sst_2010_3", "avg_analysed_sst_2010_4",
  "avg_analysed_sst_2010_5", "avg_analysed_sst_2010_6",
  "avg_analysed_sst_2010_7", "avg_analysed_sst_2010_8",
  "avg_analysed_sst_2010_9", "avg_analysed_sst_2010_10",
  "avg_analysed_sst_2010_11", "avg_analysed_sst_2010_12",
  "avg_analysed_sst_2020_1", "avg_analysed_sst_2020_2",
  "avg_analysed_sst_2020_3", "avg_analysed_sst_2020_4",
  "avg_analysed_sst_2020_5", "avg_analysed_sst_2020_6",
  "avg_analysed_sst_2020_7", "avg_analysed_sst_2020_8",
  "avg_analysed_sst_2020_9", "avg_analysed_sst_2020_10",
  "avg_analysed_sst_2020_11", "avg_analysed_sst_2020_12"
)

# Perform the conversion
mardi_combined_celsius[columns_to_convert] <- mardi_combined[columns_to_convert] - 273.15

# Verify the conversion
head(mardi_combined_celsius[columns_to_convert])
head(mardi_combined_celsius)
# Now we want to add in information about the datasets that we will use

# Create a named vector for mapping
dataset_names <- c(
  "1" = "Miettinen et al 2015",
  "10" = "Cremer, 1999",
  "3" = "Krawczyk et al 2017",
  "4a" = "Oksman , unpublished",
  "4b" = "Limoges et al., 2018; Weckström, unpublished",
  "5a" = "Sancetta, 1982",
  "5b" = "Caissie, unpublished",
  "5c" = "Nesterovich, unpublished",
  "6" = "Sancetta, 1982",
  "7" = "Lapointe, unpublished",
  "8" = "Sancetta, 1982",
  "9" = "Browaldh, 2022"
)

# Add the new column to your dataframe
mardi_combined_celsius$ds_name <- dataset_names[as.character(mardi_combined_celsius$dataset)]


# now lets try and plot an abundance vs SST for a dominant species
colnames(mardi_combined_celsius)
print(mardi_combined_celsius$ds_name)

# lets go NEO SEM first
ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_analysed_sst_1980_4, y=`NEO SEM`, colour=dataset))+
  scale_y_continuous(limits=c(0,75))+
  theme_bw()

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`NEO SEM`, colour=ds_name))+
  scale_y_continuous(limits=c(0,100))+
  theme_bw()

# now FRS OCE
ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_analysed_sst_1980_4, y=`FRS OCE`, colour=ds_name))+
  scale_y_continuous(limits=c(0,100))+
  theme_bw()+
  facet_wrap(~ds_name)

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`FRS OCE`, colour=ds_name))+
  scale_y_continuous(limits=c(0,75))+
  theme_bw()+
  geom_smooth(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`FRS OCE`, colour=ds_name), method="gam")+
  facet_wrap(~ds_name)

# THA ARS

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_analysed_sst_1980_4, y=`THA ARS`, colour=ds_name))+
  scale_y_continuous(limits=c(0,100))+
  theme_bw()+
  facet_wrap(~ds_name)

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`THA ARS`, colour=ds_name))+
  scale_y_continuous(limits=c(0,75))+
  theme_bw()+
  geom_smooth(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`THA ARS`, colour=ds_name), method="gam")+
  facet_wrap(~ds_name)


# THA ARS

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_analysed_sst_1980_4, y=`THA NOR`, colour=ds_name))+
  scale_y_continuous(limits=c(0,100))+
  theme_bw()+
  facet_wrap(~ds_name)

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`THA NOR`, colour=ds_name))+
  scale_y_continuous(limits=c(0,75))+
  theme_bw()+
  geom_smooth(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`THA NOR`, colour=ds_name), method="gam")+
  facet_wrap(~ds_name)

# CHA HYA

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_analysed_sst_1980_4, y=`CHA HYA`, colour=ds_name))+
  scale_y_continuous(limits=c(0,100))+
  theme_bw()+
  facet_wrap(~ds_name)

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`CHA HYA`, colour=ds_name))+
  scale_y_continuous(limits=c(0,75))+
  theme_bw()+
  geom_smooth(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`CHA HYA`, colour=ds_name), method="gam")+
  facet_wrap(~ds_name)

# FOS ARC

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_analysed_sst_1980_4, y=`FOS ARC`, colour=ds_name))+
  scale_y_continuous(limits=c(0,25))+
  theme_bw()+
  facet_wrap(~ds_name)

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`FOS ARC`, colour=ds_name))+
  scale_y_continuous(limits=c(0,30))+
  theme_bw()+
  geom_smooth(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`FOS ARC`, colour=ds_name), method="gam")+
  facet_wrap(~ds_name)


# FRS CYL

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_analysed_sst_1980_4, y=`FRS CYL`, colour=ds_name))+
  scale_y_continuous(limits=c(0,100))+
  theme_bw()+
  facet_wrap(~ds_name)

ggplot()+
  geom_point(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`FRS CYL`, colour=ds_name))+
  scale_y_continuous(limits=c(0,40))+
  theme_bw()+
  geom_smooth(data=mardi_combined_celsius, aes(x=avg_sea_ice_fraction_1980_4, y=`FRS CYL`, colour=ds_name), method="gam")+
  facet_wrap(~ds_name)

# any more that we want to look at?

# its hard to see if there's anything useful here because of the 0 values and range of data
# lets make a horrible ugly table of the correlations of just one species (FRS OCE) to everything else
colnames(mardi_combined)

# some of the columns only have 1 value, or are all NA, so lets filter out these
# Remove constant columns or columns with all NAs
valid_columns <- mardi_combined[c(3:450, 471, 473:607)] %>%
  select(where(~ var(.x, na.rm = TRUE) > 0))

# Compute correlation matrix
all_cors <- cor(valid_columns, use = "pairwise.complete.obs", method = "pearson")
all_cors_p <- cor.mtest(all_cors, conf.level=0.95)

# i dont like the scientific notation
options(scipen = 999)

# this is for FRS OCE, based on the column name
all_cors_signif <- tibble(Variable = colnames(all_cors), 
                                 correlations = all_cors[35,], # this is where you pick the species of interest
                                 significance = all_cors_p$p[35,], # as above
                                 significant = if_else(significance <=  0.01, "SIGN", "INSIG"))|>
  arrange(correlations)


gt(all_cors_signif)|>
  fmt_number(
    columns = significance,
    decimals = 3,
    use_seps = FALSE
  )

# we can see here, generally negative correlations between summer SSTs and FRS OCE
# and positive ones with averaged sea-ice fraction

#######################################################################
#
# grouping species together before we look at environment relationships

# lets group BAC BAT and BAC BAR first, as a test
# Bacterosira bathyomphala
head(mardi_combined)

mardi_combG <- mardi_combined %>%
  mutate(BacBatgroup = rowSums(select(., `BAC BAT`, `BAC BAR`), na.rm = TRUE))


# if we want to group our planktonic species and just use them for PCA for example
# we need to use the info from the mardi-names spreadsheet and then filter part of the wide
# dataset so that only the planktics are left - can then PCA/diversity

data_dir <- "data/processed"
if (!dir_exists(here(data_dir))) {
  dir_create(here(data_dir))
}

drive_download(
  "W3 mardi-names.xlsx",
  path = here(data_dir, "W3 mardi-names.xlsx")
)

mardi_names <- read_excel(here("data/processed/W3 mardi-names.xlsx"))
colnames(mardi_names)

# Filter `mardi_names` for planktonic species
planktonic_species <- mardi_names %>%
  filter(Planktonic == 1) %>%
  pull(mardi_code) # Extract the `mardi_code` column (species names)

# Check species not in mardi_wide
unmatched_species <- planktonic_species[!planktonic_species %in% colnames(mardi_combined)]
print(unmatched_species)
View(mardi_combined)

# there are some species that are in the mardi_names but not in mardi_wide, get rid
matching_species <- intersect(planktonic_species, colnames(mardi_combined))
print(matching_species)

# Select only the planktonic species columns from `mardi_wide`
# Ensure column names match exactly between `mardi_names$mardi_code` and `mardi_wide`

planktonic_df <- mardi_combined %>%
  select(all_of(c("mardi_site_id", "lat_dec", "lon_dec", matching_species)))

View(mardi_combined)
# check its worked 
head(planktonic_df)
head(mardi_combined)

# Check for duplicate rows
duplicate_rows <- planktonic_df[duplicated(planktonic_df), ]

# Print duplicate rows (if any)
if (nrow(duplicate_rows) > 0) {
  print("Duplicate rows found:")
  print(duplicate_rows)
} else {
  print("No duplicate rows found.")
}


# Remove duplicate rows from planktonic_df
planktonic_df <- planktonic_df %>%
  distinct() %>%
  mutate(across(everything(), ~replace(., is.na(.), 0)))

#check there are no NAs
sum(is.na(planktonic_df))
rowSums(is.na(planktonic_df))

################################################################################
#   now lets run a PCA just on the planktics

head(planktonic_df)

MARDIplank_pca<-prcomp(planktonic_df[4:153])

fviz_eig(MARDIplank_pca, addlabels = TRUE)

fviz_pca_var(MARDIplank_pca, scale=TRUE,
             col.var = "contrib", # Color by contributions to the PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"))


# this has a big range of variability in CHA HYA - is this what we expect?

# Get country outlines
world <- ne_countries(scale = "medium", returnclass = "sf")

planktic_df <- planktonic_df
# Create a spatial points object
coordinates(planktic_df) <- ~ lon_dec + lat_dec
proj4string(planktic_df) <- CRS("+proj=longlat +datum=WGS84")  # Define the coordinate reference system

# Transform to Polar Stereographic
planktic_data_sf <- spTransform(planktic_df, CRS("+proj=stere +lat_0=90 +lon_0=-45 +datum=WGS84"))  # Adjust lon_0 as needed

# Convert to an sf object
planktic_data_sf <- st_as_sf(planktic_data_sf)
head(planktic_data_sf)

ggplot() +
  geom_sf(data = world, fill = "lightgrey", color = "black") +  # Country outlines
  geom_sf(data = planktic_data_sf, aes(color = CHA.HYA), alpha = 0.7) + 
  scale_color_viridis(option = "C", name = "CHA.HYA", limits=c(0,50)) +  # Viridis color palette
  coord_sf(crs=st_crs(3995), xlim=c(-6000000, 6000000), ylim=c(-6000000, 6000000)) +  # Set limits for the map
  labs(
    title = "CHA HYA abundance",
    x = "Longitude",
    y = "Latitude"
  ) +
  theme_bw() +
  theme(legend.position = "right")

# this shows that CHA HYA is dominant in the Bering Sea but not really elsewhere, which
# might explain why it's such a driver of variability

# if we subset into Pacific and Atlantic ds, maybe we would get something different?


##########################################################################################
# Subset for Atlantic-Arctic
atlantic_arctic_data <- planktonic_df %>%
  filter(
    lon_dec >= -90 & lon_dec <= 90,  # Adjust longitude range for Atlantic-Arctic
    lat_dec >= 50                # Adjust latitude range
  )


Atlanticplank_pca<-prcomp(atlantic_arctic_data[4:153])

fviz_eig(Atlanticplank_pca, addlabels = TRUE)

fviz_pca_var(Atlanticplank_pca,
             col.var = "contrib", # Color by contributions to the PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"))

# this looks more equal in terms of contributions, with FRS OCE, THA ARS and THA GRA 
# most dominant

###########################################################################################

# Subset for Pacific-Arctic
pacific_arctic_data <- planktonic_df %>%
  filter(
    (lon_dec >= -180 & lon_dec <= -90 | lon_dec >= 90 & lon_dec <= 180) &  # Pacific region
      lat_dec >= 30 # this is lower because of the amount of data there is available                                              
  )

# Pacific equivalent
Pacificplank_pca <- prcomp(pacific_arctic_data[4:153])

fviz_eig(Pacificplank_pca, addlabels = T)

fviz_pca_var(Pacificplank_pca, 
             col.var = "contrib",
             gradient.cols=c("turquoise2", "gold", "red"))

# again this looks more equal, with NEO SEM, CHA HYA and FRS SPP the most variable

# do we want to Hellinger transform before running another PCA?
# or split into smaller regions?
# or try to input some of the environmental data?

# lets reduce the amount of environmental data by averaging and then maybe GAM loop
colnames(mardi_combined_celsius)


library(dplyr)

# Create a copy of the original dataframe
mardic_cond_env <- mardi_combined_celsius

# Define decades and months
decades <- c("1980", "1990", "2000", "2010", "2020")
months <- 1:12

# Create averaged SST and sea-ice fraction columns
for (month in months) {
  sst_cols <- paste0("avg_analysed_sst_", decades, "_", month)
  ice_cols <- paste0("avg_sea_ice_fraction_", decades, "_", month)
  
  mardic_cond_env[[paste0("avg_sst_month_", month)]] <- rowMeans(mardi_combined_celsius[, sst_cols], na.rm = TRUE)
  mardic_cond_env[[paste0("avg_ice_month_", month)]] <- rowMeans(mardi_combined_celsius[, ice_cols], na.rm = TRUE)
}

# Create averaged partial values
partial_prefixes <- c("partial_1_9", "partial_2_8", "partial_25_75")

for (prefix in partial_prefixes) {
  partial_cols <- paste0(prefix, "_", decades)
  mardic_cond_env[[paste0(prefix, "_avg")]] <- rowMeans(mardi_combined_celsius[, partial_cols], na.rm = TRUE)
}

# Remove original SST, sea-ice fraction, and partial columns
original_vars <- c(
  unlist(lapply(months, function(m) paste0("avg_analysed_sst_", decades, "_", m))),
  unlist(lapply(months, function(m) paste0("avg_sea_ice_fraction_", decades, "_", m))),
  unlist(lapply(partial_prefixes, function(p) paste0(p, "_", decades)))
)

# Drop those columns
mardic_cond_env <- mardic_cond_env %>% select(-all_of(original_vars))

# Remove any duplicated columns (just in case)
mardic_cond_env <- mardic_cond_env[, !duplicated(names(mardic_cond_env))]

# View the cleaned dataframe
glimpse(mardic_cond_env)

write_rds(mardic_cond_env, file=here("data/processed/mardi_env_condensed.rds"))

#####################################################################
# now i want to loop through a GAM of the key relationships between species and environmental variables.

library(ggplot2)
library(dplyr)
library(broom)
library(mgcv)
library(gratia)

# Create an empty list to store significant plots
significant_gam_plots <- list()

# Define species and environmental variable columns
species_cols <- names(mardic_cond_env)[3:450]
env_cols <- names(mardic_cond_env)[471:500]

# Loop through each species and environmental variable
for (species in species_cols) {
  for (env in env_cols) {
    # Prepare data
    temp_df <- mardic_cond_env %>%
      select(all_of(species), all_of(env)) %>%
      rename(species_value = all_of(species), env_value = all_of(env)) %>%
      filter(!is.na(species_value), !is.na(env_value))
    
    # Skip if too few observations
    if (nrow(temp_df) < 20) next
    
    # Fit GAM model with REML
    gam_model <- try(gam(species_value ~ s(env_value), data = temp_df, method = "REML"), silent = TRUE)
    
    # Check if model fit succeeded
    if (inherits(gam_model, "try-error")) next
    
    # Extract p-value for the smooth term
    p_val <- summary(gam_model)$s.table[1, "p-value"]
    
    # If significant, store the plot
    if (!is.na(p_val) && p_val < 0.05) {
      plot_obj <- draw(gam_model) +
        ggtitle(paste("Significant GAM:", species, "~ s(", env, ")"),
                subtitle = paste("p =", round(p_val, 4))) +
        theme_minimal()
      
      plot_name <- paste(species, env, sep = "_vs_")
      significant_gam_plots[[plot_name]] <- plot_obj
    }
  }
}

# Example: view one plot
 print(significant_gam_plots[[1]])

 
# want to also store and plot
 library(mgcv)
 library(gratia)
 library(dplyr)
 library(patchwork)
 library(tibble)
 
 # Create a list to store results
 gam_results <- list()
 
 # Define species and environmental variable columns
 species_cols <- names(mardic_cond_env)[3:450]
 env_cols <- names(mardic_cond_env)[471:500]
 
 # Loop through each species and environmental variable
 for (species in species_cols) {
   for (env in env_cols) {
     temp_df <- mardic_cond_env %>%
       select(all_of(species), all_of(env)) %>%
       rename(species_value = all_of(species), env_value = all_of(env)) %>%
       filter(!is.na(species_value), !is.na(env_value))
     
     if (nrow(temp_df) < 20) next
     
     gam_model <- try(gam(species_value ~ s(env_value), data = temp_df, method = "REML"), silent = TRUE)
     if (inherits(gam_model, "try-error")) next
     
     p_val <- summary(gam_model)$s.table[1, "p-value"]
     
     if (!is.na(p_val) && p_val < 0.05) {
       gam_results[[paste(species, env, sep = "_vs_")]] <- list(
         model = gam_model,
         p_value = p_val,
         species = species,
         env = env
       )
     }
   }
 }
 
 # Convert results to a dataframe for sorting
 gam_summary <- tibble(
   name = names(gam_results),
   species = sapply(gam_results, function(x) x$species),
   env = sapply(gam_results, function(x) x$env),
   p_value = sapply(gam_results, function(x) x$p_value)
 ) %>%
   arrange(p_value)
 
 # Select top 10
 top10 <- gam_summary %>% slice(1:10)
 
 # Create plots for top 10
 top10_plots <- lapply(top10$name, function(n) {
   draw(gam_results[[n]]$model) +
     ggtitle(paste("GAM:", gam_results[[n]]$species, "~ s(", gam_results[[n]]$env, ")"),
             subtitle = paste("p =", round(gam_results[[n]]$p_value, 4))) +
     theme_minimal()
 })
 
 # Combine plots into a panel
 panel_plot <- wrap_plots(top10_plots, ncol = 2)
 
 # Display the panel
 print(panel_plot)
 
 # View the summary table
 print(top10)
 
# THX LON looks relevant, 

