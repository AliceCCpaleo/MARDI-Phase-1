# calculate which species are most abundant/appear in most samples


head(mardi_wide)

# Assuming your dataframe is called df
# Identify the taxa columns (everything after the first two metadata columns)
taxa_cols <- mardi_wide[, -c(1,2,451:472)]

# 1. Total abundance per taxon (column sums)
total_abundance <- colSums(taxa_cols, na.rm = TRUE)

# 2. Number of samples where each taxon is present (non-zero values)
presence_count <- colSums(taxa_cols > 0, na.rm = TRUE)

# Combine into a new dataframe
taxa_summary <- data.frame(
  Taxon = names(total_abundance),
  Total_Abundance = total_abundance,
  Presence_Count = presence_count
)

# View the result
print(taxa_summary)

# Sort by total abundance
taxa_summary_sorted <- taxa_summary[order(-taxa_summary$Total_Abundance), ]

print(taxa_summary_sorted)

# now lets look at the overall species numbers for each dataset
library(dplyr)

# Create a presence/absence matrix (1 if abundance > 0, else 0)
presence_matrix <- taxa_cols > 0

# Bind back to metadata
presence_df <- cbind(mardi_wide[, c(1:2, 451:472)], presence_matrix)

# Add ds_name column if not already present
presence_df$dataset <- mardi_wide$dataset

# Calculate number of taxa present per sample
presence_df$taxa_count <- rowSums(presence_matrix)

# Group by ds_name and calculate average number of taxa
avg_taxa_per_ds <- presence_df %>%
  group_by(dataset) %>%
  summarise(avg_taxa = mean(taxa_count, na.rm = TRUE))

# View result
print(avg_taxa_per_ds)

library(gt)

# Create a nice table using gt
avg_taxa_table <- avg_taxa_per_ds %>%
  gt() %>%
  tab_header(
    title = "Average Number of Taxa per Dataset",
    subtitle = "Based on presence (>0) across samples"
  ) %>%
  fmt_number(
    columns = vars(avg_taxa),
    decimals = 2
  ) %>%
  cols_label(
    dataset = "Dataset Source",
    avg_taxa = "Average Taxa per Sample"
  ) %>%
  opt_table_font(
    font = list(
      google_font("Roboto"),
      default_fonts()
    )
  )

# Display the table
avg_taxa_table

head(taxa_summary_sorted)

taxa_summary_table <- taxa_summary_sorted%>%
  slice_head(n=10)%>%
  gt() %>%
  tab_header(
    title = "Highest taxa abundance in all datasets",
    subtitle = "Based on total abundances (top 10)"
  ) %>%
  fmt_number(
    columns = vars(Presence_Count),
    decimals = 2
  ) %>%
  cols_label(
    Taxon = "Taxon",
    Total_Abundance = "Total abundance"
  ) %>%
  opt_table_font(
    font = list(
      google_font("Roboto"),
      default_fonts()
    )
  )

# Display the table
taxa_summary_table
