###############################################################################
#
#               
#                        CCA analysis on MARDI cores
#
#
###############################################################################
library("vegan")
library("dplyr")
library("ggplot2")
library("stringr")
library("ggrepel")


# load in the harmonised long format data from add-mardi-code.R script
mardi_diatom_harmon <- read_csv(file=here("data/processed/harmonised_mardi_percent_long.csv"))

# right now there is a ...1 column, delete it if it exists
if ("...1" %in% names(mardi_diatom_harmon)) {
  mardi_diatom_harmon <- mardi_diatom_harmon |>
    select(
      !`...1`
    )
}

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

# add in the mardi code to mardi_wide
mardi_wide <- mardi_wide %>%
  left_join(
    mardi_meta |> select(mardi_site_id, site_id_in_dataset, diatom_dataset),
    by = c("sample" = "site_id_in_dataset", "dataset" = "diatom_dataset")
  ) %>%
  relocate(mardi_site_id, .before = 1)



######################################
# lets quickly plot up some of the variables to see where the NAs are 
basemap <- basemap(
  limits = 40
)

map<- basemap +
  geom_spatial_point(data = mardi_env, aes(x = lon_dec, y = lat_dec, color = avg_sst_annual, size = 2)) +
  scale_colour_viridis(limits=c(0,5))+
  labs(title = "avg SSTs") +
  theme_minimal()

map


#plot where the environmental data is missing
basemap +
  geom_spatial_point(
    data = mardi_env %>% filter(is.na(p_an_phosphate_summer)),
    aes(x = lon_dec, y = lat_dec),
    color = "red", size = 2
  ) +
  labs(title = "Locations with Missing avg SSTs") +
  theme_minimal()


################################################################################

# load in mardi environment data
mardi_env <- read_rds("MARDI_environmental_vars_avg.RDS")

# remove unnecessary metadata columns
mardi_env <- mardi_env %>%
  select(!c(alt_id_in_dataset, lat_dec, lon_dec, ds_name, I_an_density_spring, I_an_density_summer))

View(mardi_wide)
# scale the species data
species_hell <- decostand(mardi_wide[4:471], method="hellinger")

# scale the environmental data
mardi_env_scaled <- data.frame(scale(mardi_env[2:44]))


# Remove columns with all NAs
mardi_env_scaled <- mardi_env_scaled[, colSums(!is.na(mardi_env_scaled)) > 0]


##################################################################
# now remove from mardi_env, anything that has more than 235 NA counts
# so this will contain ALL of the nutrient data that we have available, but only ~500 paired data points
# Combine the two data frames column-wise
# Combine species and environmental data
cca_input1 <- cbind(species_hell, mardi_env_scaled)

# Remove rows with any NAs - this will really reduce the paired data points to <500 but
cca_input_clean1 <- cca_input1[complete.cases(cca_input1), ]

# Separate species and env data again
species_clean1 <- cca_input_clean1[, colnames(species_hell)]
env_clean1 <- cca_input_clean1[, colnames(mardi_env_scaled)]

# Run CCA
mardi_cca1 <- cca(species_clean1 ~ ., data = env_clean1)

summary(mardi_cca1)

plot(mardi_cca1, scaling=1)

# Extract scores
env_scores1 <- scores(mardi_cca1, display = "bp", scaling = 2)
site_scores1 <- scores(mardi_cca1, display = "sites", scaling = 2)

# Prepare data frames
env_df1 <- as.data.frame(env_scores1)
env_df1$Variable <- rownames(env_scores1)
env_df1 <- env_df1 %>%
  mutate(Contribution = CCA1^2 + CCA2^2) %>%
  arrange(desc(Contribution)) %>%
  slice(1:20)

site_df1 <- as.data.frame(site_scores1)
site_df1$Site <- rownames(site_scores1)

# Plot
ggplot() +
  geom_point(data = site_df1, aes(x = CCA1, y = CCA2), color = "grey70", alpha = 0.6) +
  geom_segment(data = env_df1, aes(x = 0, y = 0, xend = CCA1, yend = CCA2, color = Contribution),
               arrow = arrow(length = unit(0.2, "cm")), size = 1) +
  geom_label_repel(data = env_df1, aes(x = CCA1*1.1, y = CCA2*1.1, label = Variable), size = 4, max.overlaps = 30) +
  scale_color_gradient(low = "blue", high = "red") +
  scale_x_continuous(limits=c(-1.5,2))+
  theme_minimal() +
  labs(title = "Top 10 Environmental Variable Contributions to CCA Axes",
       x = "CCA1", y = "CCA2", color = "Contribution")+
  geom_hline(yintercept = 0, color = "black", linewidth = 0.5) +  # horizontal axis
  geom_vline(xintercept = 0, color = "black", linewidth = 0.5)    # vertical axis


####################################################################################################################
na_counts <- sort(colSums(is.na(mardi_env)), decreasing = TRUE)
na_counts

# the worst culprits for missing data tend to be the nutrients, probably because there are quite a few coastal 
# samples which is probably not covered by WOA

#but there is still density that only has 25 samples missed which seems ok - include annual, spring, summer and winter
# also salinity annoyingly doesn't have enough real values for the wider DS.

# remove the variables that have too many NA vaules in - most of the nutrients
colnames(mardi_env_scaled)

mardi_env_res <- mardi_env_scaled %>%
  select(!c(p_an_phosphate_annual, p_an_phosphate_spring, p_an_phosphate_summer, p_an_phosphate_autumn, p_an_phosphate_winter,
           o_an_oxygen_annual, o_an_oxygen_spring, o_an_oxygen_summer, o_an_oxygen_autumn, o_an_oxygen_winter, 
           n_an_nitrate_annual, n_an_nitrate_spring, n_an_nitrate_summer, n_an_nitrate_autumn, n_an_nitrate_winter,
           i_an_silicate_annual, i_an_silicate_spring, i_an_silicate_summer, i_an_silicate_autumn, i_an_silicate_winter,
           s_an_salinity_annual, s_an_salinity_spring, s_an_salinity_summer, s_an_salinity_autumn, s_an_salinity_winter,
           I_an_density_autumn, waterdepth_reported_m))

# now that the problematic columns are removed, should not lose that much data when the nas are excluded
cca_input <- cbind(species_hell, mardi_env_res)

# Remove rows with any NAs
cca_input_clean <- cca_input[complete.cases(cca_input), ]

# Separate species and env data again
species_clean_res <- cca_input_clean[, colnames(species_hell)]
env_clean_res <- cca_input_clean[, colnames(mardi_env_res)]

# Run CCA with temperature, sea-ice and salinity mainly, rather than all of the nutrients, to get more coverage
mardi_cca <- cca(species_clean_res ~ ., data = env_clean_res)

# see how the CCA performs
summary(mardi_cca)

# look at the overall significance
anova(mardi_cca)

# look at the variance explained 
eigenvals(mardi_cca)

#plot
plot(mardi_cca, scaling=1) # 1 for species focused, 2 for site focused

plot(mardi_cca, scaling = 2)

# Species and site scores
scores(mardi_cca, display = "species")
scores(mardi_cca, display = "sites")

# Environmental vectors
scores(mardi_cca, display = "bp")  # biplot scores for env variables

# Top contributors
abs(scores(mardi_cca, display = "species")[, 1]) |> sort(decreasing = TRUE)
abs(scores(mardi_cca, display = "bp")[, 1]) |> sort(decreasing = TRUE)

# lets see this a bit nicer


# Extract scores
env_scores <- scores(mardi_cca, display = "bp", scaling = 2)
site_scores <- scores(mardi_cca, display = "sites", scaling = 2)

# Prepare data frames
env_df <- as.data.frame(env_scores)
env_df$Variable <- rownames(env_scores)
env_df <- env_df %>%
  mutate(Contribution = CCA1^2 + CCA2^2) %>%
  arrange(desc(Contribution)) %>%
  slice(1:20)

site_df <- as.data.frame(site_scores)
site_df$Site <- rownames(site_scores)

# Plot
ggplot() +
  geom_point(data = site_df, aes(x = CCA1, y = CCA2), color = "grey70", alpha = 0.6) +
  geom_segment(data = env_df, aes(x = 0, y = 0, xend = CCA1, yend = CCA2, color = Contribution),
               arrow = arrow(length = unit(0.2, "cm")), size = 1) +
  geom_label_repel(data = env_df, aes(x = CCA1*1.1, y = CCA2*1.1, label = Variable), size = 4) +
  scale_color_gradientn(colors = rainbow(7)) +  # rainbow color scheme
  scale_x_continuous(limits=c(-1.5,2))+
  scale_y_continuous(limits = c(-2,2.5))+
  theme_minimal() +
  labs(title = "Top 10 Environmental Variable Contributions to CCA Axes",
       x = "CCA1", y = "CCA2", color = "Contribution")+
  geom_hline(yintercept = 0, color = "black", linewidth = 0.5) +  # horizontal axis
  geom_vline(xintercept = 0, color = "black", linewidth = 0.5)    # vertical axis



##################################################
# Convert the % data to presence/absence data and run CCA

# this wont work because there are no ids in the environment data - could do complete cases in the full cbound ds
pa_input <- cbind(mardi_wide, mardi_env)

# Remove rows with any NAs
pa_input_clean <- pa_input[complete.cases(pa_input), ]

# Separate species and env data again
species_clean_pa <- pa_input_clean[, colnames(mardi_wide)]
env_clean_pa <- pa_input_clean[, colnames(mardi_env)]
env_clean_pa <- env_clean_pa[2:44]

species_pa <- species_clean_pa[4:472] > 0
species_pa <- as.data.frame(species_pa * 1)  # Convert logical to numeric

# Run the CCA with all available environmental variables
cca_pa <-  cca(species_pa ~., data=env_clean_pa)
                 
# Check the summary and significance
summary(cca_pa)

anova(cca_pa, by="term") # if you want to see the overall significance, remove by="term

anova(cca_pa) # if you want to see the overall significance, remove by="term

# Check the VIFs to see if any redundant environmental variables
vif_values <- vif.cca(cca_pa)
print(vif_values)

# remove variables with a VIF below 10
high_vif_vars <- names(vif_values[vif_values > 10])
env_data_reduced <- env_clean_pa[, !(names(env_clean_pa) %in% high_vif_vars)]


# run the CCA again
cca_pa_reduced <- cca(species_pa ~ ., data=env_data_reduced)

summary(cca_pa_reduced)

anova(cca_pa_reduced, by="term")

#########################################################################################
#
#
#                     now subset and see how much variation can be explained
#
#
########################################################################################

# run a CCA using only Pacific data
pacific_arctic_data <- mardi_wide %>%
  filter(
    (lon_dec >= -180 & lon_dec <= -90 | lon_dec >= 90 & lon_dec <= 180) &  # Pacific region
      lat_dec >= 30 # this is lower because of the amount of data there is available                                              
  )

# filter the environmental data so that it only includes the Pacific-Arctic data


# scale the species data
species_hell_res <- decostand(pacific_arctic_data[], method="hellinger")

# scale the environmental data - this needs to be subset as well in the same way that your pacific_arctic data is
mardi_env_scaled <- scale(mardi_env)

# run the CCA 
mardi_cca_res <- cca(species_hell_res ~ ., data=mardi_env_scaled)

# see how the CCA performs
summary(mardi_cca)

# look at the overall significance
anova(mardi_cca)

# look at the variance explained 
eigenvals(mardi_cca)

#plot
plot(mardi_cca, scaling=1) # 1 for species focused, 2 for site focused

# run a CCA using Atlantic data
