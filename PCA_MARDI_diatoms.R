#  Examine the primary drivers of change in the harmonised diatom dataset
library("factoextra")
library("vegan")
library("ggvegan")
library("codyn")
library("pangaear")

# load in the harmonised long format data from add-mardi-code.R script
mardi_diatom_harmon <- read_csv(file=here("data/processed/harmonised_mardi_percent_long.csv"))

# convert the long dataframe into a wide one, so each row = an observation
mardi_wide <-mardi_diatom_harmon |>
  select(
    -count
  ) |>
    pivot_wider(
    names_from = "mardi_code",
    values_from = "percentage",
    values_fn = \(x) sum(x, na.rm = TRUE),
    values_fill = 0
  )

# join in the location information
mardi_wide <- mardi_wide %>%  # First left join based on 'sample' == 'site_id_in_dataset'
  left_join(
    mardi_meta |> select(site_id_in_dataset, alt_id_in_dataset, lat_dec, lon_dec, diatom_dataset),
    by = c("sample" = "site_id_in_dataset", "dataset" = "diatom_dataset")
  )

head(mardi_wide)
colnames(mardi_wide[3:466])
str(mardi_wide)

# remove the NA values
sum(is.na(mardi_wide))
rowSums(is.na(mardi_wide))
sum(apply(mardi_wide, 1, function(x) any(is.na(x))))


mardi_wider<- mardi_wide %>%
  mutate(across(everything(), ~replace(., is.na(.), 0)))

mardi_wider <- mardi_wider[,3:466]

mardi_wider <- mardi_wider %>%
  select(-`NA`)


# lets Hellinger transform first and then plot the PCA
Hell_all <- decostand(mardi_wider, method = "hellinger")

#run the PCA
Hell_pca <- prcomp(Hell_all)

#view the scree plot for the PCA to see what the relative explained variance is like
fviz_eig(Hell_pca, addlabels = T)

# view the PCA biplot with the colours denoting the proportional contributions to each axis
fviz_pca_var(Hell_pca,
             col.var = "contrib", # Color by contributions to the PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"))


# lets instead try and plot only the most abundant (>1%, >3%, >5%) taxa
################################################################################

mardi_1percent <- mardi_wider %>%
  select(where(~ any(. > 1)))

mardi_1percent <- mardi_1percent %>%
  decostand(method="hellinger")

# run the PCA on >1% taxa
mardi_1percent_pca <- prcomp(mardi_1percent)

# look at the relative contributions of each axis to the variance
fviz_eig(mardi_1percent_pca, addlabels = TRUE)

# lets see which species drive the first 2 axes
fviz_pca_var(mardi_1percent_pca,
                col.var = "contrib", # Color by contributions to the PC
                gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
                repel = TRUE)

################################################################################
# lets instead try and plot only the most abundant (>3% first) taxa
mardi_3percent <- mardi_wider %>%
  select(where(~ any(. >= 3)))

mardi_3percent <- mardi_3percent %>%
  decostand(method="hellinger")

mardi_3percent_pca <- prcomp(mardi_3percent)

fviz_eig(mardi_3percent_pca, addlabels = TRUE)

fviz_pca_var(mardi_3percent_pca,
                col.var = "contrib", # Color by contributions to the PC
                gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
                repel = TRUE)

# lets instead try and plot only the most abundant (>5% first) taxa
################################################################################
mardi_5percent <- mardi_wider %>%
  select(where(~ any(. > 5)))

mardi_5percent <- mardi_5percent %>%
  decostand(method="hellinger")

mardi_5percent_pca <- prcomp(mardi_5percent)

fviz_eig(mardi_5percent_pca, addlabels = TRUE)

fviz_pca_var(mardi_5percent_pca,
                col.var = "contrib", # Color by contributions to the PC
                gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
                repel = TRUE)
################################################################################

# NEO SEM is a pacific sourced diatom, so lets just double check that this is not picking out the different datasets?
# will map NEO SEM to see where it is most abundant

# this is largely driven by species variations from the Pacific to the Atlantic

# Group the data and plot Pacific-Arctic PCA
pacific_arctic_data <- Hell_all %>%
  filter(
    (lon_dec >= -180 & lon_dec <= -90 | lon_dec >= 90 & lon_dec <= 180) &  # Pacific region
      lat_dec >= 30 # this is lower because of the amount of data there is available                                              
  )

# Pacific equivalent
Pacific_pca <- prcomp(pacific_arctic_data)

fviz_eig(Pacific_pca, addlabels = T)

fviz_pca_var(Pacific_pca, 
             col.var = "contrib",
             gradient.cols=c("turquoise2", "gold", "red"))

###################################
# Atlantic-Arctic PCA
atlantic_arctic_data <- mardi_wide %>%
  filter(
    lon_dec >= -90 & lon_dec <= 90,  # Adjust longitude range for Atlantic-Arctic
    lat_dec >= 50                # Adjust latitude range
  )

colnames(atlantic_arctic_data)

atlantic_arctic_data <- atlantic_arctic_data %>%
  mutate(across(everything(), ~replace(., is.na(.), 0)))%>%
  select(-c(dataset, sample, alt_id_in_dataset, lat_dec, lon_dec))

Hell_atl <- atlantic_arctic_data %>%
  decostand(method="hellinger")

# run the PCA
Atlantic_pca<-prcomp(Hell_atl)

# plot the scree
fviz_eig(Atlantic_pca, addlabels = TRUE)

#plot the PCA biplot axes 1,2
fviz_pca_var(Atlantic_pca,
             col.var = "contrib", # Color by contributions to the PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"))

#################################
# Even smaller subset - Baffin Bay-Labrador Sea
BB_data <- Hell_all %>%
  filter(
    lon_dec >=-90 & lon_dec <=30,
    lat_dec >=50 & lat_dec <=90
    )

BB_pca <- prcomp(BB_data)

fviz_eig(BB_pca, addlabels = TRUE)

fviz_pca_var(BB_pca,
             col.var = "contrib", # Color by contributions to the PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"))



################################################################################
# Lets start to combine species of diatoms and see what that does for the PCAs
# grouping species together before we look at environment relationships

# lets group a couple of different species together and see if this makes a difference
# Bacterosira bathyomphala
colnames(mardi_wide)

mardi_combG <- mardi_wide %>%
  mutate(BacBatgroup = rowSums(select(., `BAC BAT`, `BAC BAR`), na.rm = TRUE)) %>%
  mutate(FRS_FOSgroup = rowSums(select(., `FOS ARC`, `FRS SPP`, `FRS OCE`, `FRS R-J`), na.rm = TRUE))%>%
  mutate(across(everything(), ~replace(., is.na(.), 0)))%>%
  select(-`NA`)%>%
  select(-c(dataset, sample, alt_id_in_dataset, lat_dec, lon_dec, `BAC BAT`, `BAC BAR`, `FOS ARC`, `FRS SPP`, `FRS OCE`, `FRS R-J`))


# what about if we add in Chaetoceros grouping? or some Thalassiosiras?

Hell_combG <- mardi_combG %>%
  decostand(method="hellinger")

grouped_PCA <- prcomp(Hell_combG)


fviz_eig(grouped_PCA, addlabels = TRUE)

fviz_pca_var(grouped_PCA,
             col.var = "contrib", # Color by contributions to the PC
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"))

