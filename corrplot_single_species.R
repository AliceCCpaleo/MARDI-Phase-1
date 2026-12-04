#####################################################################
#
#
#       Comparing different environments with diatoms - correlations
#
#
#####################################################################
library(corrplot)
View(mardi_combined)
colnames(mardi_combined[468:623])

# first lets corrplot a couple of the species with the environment data
# FRS OCE first
Frsoce <- mardi_combined[,c(37,489:623)]
head(Frsoce)
colnames(Frsoce)

# its just too many variables still, will sequentially compare them
FrsOce <- cor(Frsoce[,c(1,65:76)], method="pearson", use = "pairwise.complete.obs")
FrsOce_p <- cor.mtest(FrsOce, conf.level=0.95)

corrplot(FrsOce, method="ellipse", type="upper",col = COL2('RdBu', 10),
         addCoef.col = 'black', sig.level = 0.05, insig = "blank")

# this is not working, NAs are just coming up
# probably because lots of my data also has NAs, so i will clean them out by adding the use = "pairwise.complete.obs"

# its going to be too hard to visualise all of the correlations and their significance together, but lets try and have 
# some massive table of correlations for everything and what is significant
head(mardi_combined)
str(mardi_combined)

all_cors <- cor(mardi_combined[c(3:466, 487, 489:623)], use="pairwise.complete.obs", method="pearson")
all_cors_p <- cor.mtest(all_cors, conf.level=0.95)

# i dont like the scientific notation
options(scipen = 999)

# this is for FRS OCE, based on the column name
all_cors_signification <- tibble(Variable = colnames(all_cors), 
                                 correlations = all_cors[35,],
                                 significance = all_cors_p$p[35,],
                                 significant = if_else(significance <=  0.05, "SIGN", "INSIG"))|>
  arrange(correlations)

library(gt)

gt(all_cors_signification)|>
  fmt_number(
    columns = significance,
    decimals = 3,
    use_seps = FALSE
  )
