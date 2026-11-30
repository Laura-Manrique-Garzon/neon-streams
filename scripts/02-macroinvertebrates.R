#install.packages("vegan")
library(vegan)
library(tidyverse)

inv <- readRDS("data/raw/macroinvertebrates.rds")
names(inv)
# [1] "categoricalCodes_20120"      "citation_20120_RELEASE-2026"
# [3] "inv_fieldData"               "inv_persample"              
# [5] "inv_taxonomyProcessed"       "issueLog_20120"             
# [7] "readme_20120"                "validation_20120"           
# [9] "variables_20120"  

nrow(inv$inv_fieldData)
#> [1] 144
nrow(inv$inv_persample)
#> [1] 143
nrow(inv$inv_taxonomyProcessed)
#> [1] 6301

#It is expecting to correct by the benthic Area, it was sampled by several dates
inv$inv_fieldData |>
  select(siteID, sampleID, habitatType, samplerType, benthicArea) |>
  head()
#>   siteID               sampleID habitatType samplerType benthicArea
#> 1   HOPB   HOPB.20240422.CORE.3        pool        core       0.006
#> 2   HOPB HOPB.20240422.SURBER.4      riffle      surber       0.093
#> 3   HOPB   HOPB.20240422.CORE.2        pool        core       0.006
#> 4   HOPB HOPB.20240422.SURBER.1      riffle      surber       0.093
#> 5   HOPB   HOPB.20240422.CORE.1        pool        core       0.006
#> 6   HOPB HOPB.20240422.SURBER.3      riffle      surber       0.093


#We are creating a new table field, and a new variable 
field <- inv$inv_fieldData |>
  mutate(month = month(collectDate))

field |>
  count(siteID, month) |>
  pivot_wider(names_from = month, values_from = n)
#> # A tibble: 6 x 5
#>   siteID   `4`   `7`  `10`   `3`
#>   <chr>  <int> <int> <int> <int>
#> 1 HOPB       8     8     8    NA
#> 2 LECO      NA     8     8     8
#> 3 LEWI      NA     8     8     8
#> 4 MAYF       8     8     8    NA
#> 5 POSE      NA     8     8     8
#> 6 WALK      NA     8     8     8

#Here we are creating another field data that is cleaner

field <- inv$inv_fieldData |>
  mutate(
    month = month(collectDate),
    bout = case_when(
      month %in% c(3, 4) ~ "spring",
      month == 7 ~ "summer",
      month == 10 ~ "fall"
    )
  ) |>
  select(sampleID, siteID, bout, habitatType, samplerType, benthicArea)

#Here we are verifying that the code did what we want it to do
field |>
  count(siteID, bout) |>
  pivot_wider(names_from = bout, values_from = n)
#> # A tibble: 6 x 4
#>   siteID  fall spring summer
#>   <chr>  <int>  <int>  <int>
#> 1 HOPB       8      8      8
#> 2 LECO       8      8      8
#> 3 LEWI       8      8      8
#> 4 MAYF       8      8      8
#> 5 POSE       8      8      8
#> 6 WALK       8      8      8

sum(is.na(field$bout))
#> [1] 0

#Here to look our daTa
counts <- inv$inv_taxonomyProcessed |>
  select(sampleID, scientificName, taxonRank, estimatedTotalCount)

head(counts)
#>                 sampleID              scientificName    taxonRank
#> 1   HOPB.20240422.CORE.3   Polypedilum scalaenum gr. speciesGroup
#> 2 HOPB.20240422.SURBER.4 Cricotopus/Orthocladius sp. speciesGroup
#> 3 HOPB.20240422.SURBER.3                Agapetus sp.        genus
#> 4 HOPB.20240422.SURBER.5             Rheosmittia sp.        genus
#> 5   HOPB.20240422.CORE.1                Hexatoma sp.        genus
#> 6 HOPB.20240422.SURBER.5          Psephenus herricki      species
#>   estimatedTotalCount
#> 1                   2
#> 2                   1
#> 3                   6
#> 4                  29
#> 5                   1
#> 6                   1

#The rank of identification in descendent order
counts |>
  count(taxonRank, wt = estimatedTotalCount, sort = TRUE)
# taxonRank     n
# 1         genus 28873
# 2        family 12444
# 3     subfamily  6644
# 4       species  4591
# 5         class  3134
# 6         tribe  2173
# 7  speciesGroup  1871
# 8         order   535
# 9        phylum   399
# 10     suborder   218
# 11     subclass    81
# 12     subgenus    39
# 13  superfamily     6

#How much of those invertebrates is are, and how many taxon are
sum(counts$estimatedTotalCount)
#> [1] 61008

n_distinct(counts$scientificName)
#> [1] 378

#Some samples have more than one row for the same taxon, for example, because the laboratory recorded larvae and adults separately, or counted different size classes separately
counts |>
  count(sampleID, scientificName) |>
  filter(n > 1) |>
  nrow()
#> [1] 1215

#Exploring our data
taxon_counts <- counts |>
  group_by(sampleID, scientificName) |>
  summarise(count = sum(estimatedTotalCount), .groups = "drop")

nrow(taxon_counts)
#> [1] 4300

sum(taxon_counts$count)
#> [1] 61008

#We need to convert our data to densities

visit_area <- field |>
  group_by(siteID, bout) |>
  summarise(area = sum(benthicArea), .groups = "drop")

visit_area |> head(4)

#Now we are going to do some joins, to calculate the densities, with the counts/area
density_long <- taxon_counts |>
  left_join(field, by = "sampleID") |>
  group_by(siteID, bout, scientificName) |>
  summarise(count = sum(count), .groups = "drop") |>
  left_join(visit_area, by = c("siteID", "bout")) |>
  mutate(density = count / area)

head(density_long)
# siteID bout  scientificName  count  area density
# <chr>  <chr> <chr>           <dbl> <dbl>   <dbl>
#   1 HOPB   fall  Ablabesmyia sp.     1 0.483    2.07
# 2 HOPB   fall  Acerpenna sp.     683 0.483 1414.  
# 3 HOPB   fall  Aeolosoma sp.       5 0.483   10.4 
# 4 HOPB   fall  Agapetus sp.        2 0.483    4.14
# 5 HOPB   fall  Apatania sp.        3 0.483    6.21
# 6 HOPB   fall  Atractides sp.      1 0.483    2.07

#Now we are going to do our community matrix, to do 
wide <- density_long |>
  select(siteID, bout, scientificName, density) |>
  pivot_wider(names_from = scientificName, values_from = density, values_fill = 0)

dim(wide)
#> [1]  18 380

head(wide)
# A tibble: 6 × 380
# siteID bout   `Ablabesmyia sp.` `Acerpenna sp.` `Aeolosoma sp.` `Agapetus sp.`
# <chr>  <chr>              <dbl>           <dbl>           <dbl>          <dbl>
#   1 HOPB   fall                2.07         1414.              10.4           4.14
# 2 HOPB   spring              0               6.21             0            31.1 
# 3 HOPB   summer              0               0                0             0   
# 4 LECO   fall                0               0                0             0   
# 5 LECO   spring              0               0                0             0   
# 6 LECO   summer              0               0                0             0  
#Now we are going to do an NMDS, althpugh those columns of siteID and bout are not welcome, so we will removeit and put it there as the names of the rows as a dataframe

comm <- wide |>
  select(-siteID, -bout) |>
  as.data.frame()

rownames(comm) <- paste(wide$siteID, wide$bout, sep = "_")

comm[1:4, 1:4]
#>             Ablabesmyia sp. Acerpenna sp. Aeolosoma sp. Agapetus sp.
#> HOPB_fall          2.070393    1414.07867      10.35197     4.140787
#> HOPB_spring        0.000000       6.21118       0.00000    31.055901
#> HOPB_summer        0.000000       0.00000       0.00000     0.000000
#> LECO_fall          0.000000       0.00000       0.00000     0.000000

#We do this checks to see if everything works
#Here we'll check the range of values of the rows
range(rowSums(comm))
#> [1]  1579.71 28041.41

#And see if there are zeros
sum(colSums(comm) == 0)
#> [1] 0

#Run an NMDS
set.seed(42)#Only put a value here, it is not important
nmds <- metaMDS(comm, distance = "bray",#How we calculate that distance
                k = 2,#number of dimensions, can increase, but always began with 2
                trymax = 100,#number of repetitions that we wanted to do
                trace = 0)
nmds

# Call:
#   metaMDS(comm = comm, distance = "bray", k = 2, trymax = 100,      trace = 0) 
# 
# global Multidimensional Scaling using monoMDS
# 
# Data:     wisconsin(sqrt(comm)) #This is a transformation
# Distance: bray 
# 
# Dimensions: 2 
# Stress:     0.1361275 #Here this is good, we wanted below 1, or below 2 is usable
# Stress type 1, weak ties
# Best solution was repeated 2 times in 20 tries
# The best solution was from try 10 (random start)
# Scaling: centring, PC rotation, halfchange scaling 
# Species: expanded scores based on ‘wisconsin(sqrt(comm))’ 

#Now we are going to save our new datasets
saveRDS(comm, "data/processed/macroinvertebrate_community.rds")
saveRDS(wide[, c("siteID", "bout")], "data/processed/macroinvertebrate_labels.rds")
saveRDS(nmds, "data/processed/macroinvertebrate_nmds.rds")

#Mon_30_Nov
setwd("C:/Users/laura/Documents/PhD_Penn_State/Classes/Reproducible_Data/Week_13/neon-streams")
list.files()

library(tidyverse)
library(vegan)

comm <- readRDS("data/processed/macroinvertebrate_community.rds")
labels <- readRDS("data/processed/macroinvertebrate_labels.rds")
nmds <- readRDS("data/processed/macroinvertebrate_nmds.rds")

nmds$stress
# 0.1361275#Pretty good, ideal 0.2

stressplot(nmds)
#The plot needs to see as it is going up, and see the distribution about my nmds data

#Drawing the ordination
#Scores function, first argument is the data, and the other display we do sites because we are interested only in the sites.

scores_df <- as.data.frame(scores(nmds, display = "sites")) %>%
  mutate(site = labels$siteID, bout = labels$bout)#Here we are doing a new variable that is called site, and bout, that we are using from the labels data.

head(scores_df)
#>                  NMDS1      NMDS2 site   bout
#> HOPB_fall   -0.4004553 -0.0581663 HOPB   fall
#> HOPB_spring -0.5176004 -0.5591390 HOPB spring
#> HOPB_summer -0.2462934 -0.3542647 HOPB summer
#> LECO_fall   -0.5664272 -0.2869880 LECO   fall
#> LECO_spring -1.0246712 -0.2710125 LECO spring
#> LECO_summer -0.6646503 -0.1698956 LECO summer
#
# This is important for our community data
#Now we are going to plot it

p_inv <- ggplot(scores_df, aes(x = NMDS1, y = NMDS2, color = site, shape = bout)) +
  geom_point(size = 3) +
  coord_equal() +#This distribute the points equally in the coordinates
  theme_bw()

p_inv

#Saving the data - super useful for the publication
ggsave("output/figures/macroinvertebrate-nmds.png", p_inv,
       width = 6, height = 5, dpi = 300)
