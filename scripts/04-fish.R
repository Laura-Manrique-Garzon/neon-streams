library(tidyverse)
library(vegan)

fish <- readRDS("data/raw/fish.rds")
names(fish)
#>  [1] "categoricalCodes_20107"      "citation_20107_RELEASE-2026"
#>  [3] "fsh_bulkCount"               "fsh_fieldData"
#>  [5] "fsh_perFish"                 "fsh_perPass"
#>  [7] "issueLog_20107"              "readme_20107"
#>  [9] "validation_20107"            "variables_20107"
#>  
fish$fsh_perPass %>%
  count(eventID)
#>                            eventID  n
#> 1                   HOPB.2024.fall 12
#> 2                 HOPB.2024.spring  9
#> 3                   LECO.2024.fall 12
#> 4                 LECO.2024.spring  9
#> 5                   LEWI.2024.fall  8
#> 6                 LEWI.2024.spring  7
#> 7  LEWI.2024.spring.netCompromised  1
#> 8                   MAYF.2024.fall  4
#> 9                 MAYF.2024.spring  5
#> 10                 POSE.2024.fall  8
#> 11               POSE.2024.spring  8
#> 12                 WALK.2024.fall 12
#> 13               WALK.2024.spring 12
#> 

#To see the notes, to see if this is reliable or not we do: 

fish$fsh_perPass %>%
filter(eventID == "LEWI.2024.spring.netCompromised") %>%
  select(eventID, passNumber, netIntegrity)
#>eventID passNumber                          netIntegrity
#> 1 LEWI.2024.spring.netCompromised          1 >10% compromised, extent not recorded
#> 

#We decide that we don't wanted to use this data, but maintained only in case something happened
bad_event <- "LEWI.2024.spring.netCompromised"

#Now we wanted a one row per species rather in having a one round per individual, and excluding that data that is compromised
measured <- fish$fsh_perFish %>%
  filter(eventID != bad_event) %>%
  count(eventID, scientificName, name = "count")

head(measured, 4)
#>             eventID          scientificName count
#> 1    HOPB.2024.fall   Rhinichthys atratulus   225
#> 2    HOPB.2024.fall             Salmo salar    67
#> 3    HOPB.2024.fall   Salvelinus fontinalis    51
#> 4    HOPB.2024.fall Semotilus atromaculatus   197
#> 

# Now we are going to do the same for bulk count, that are the fishes that they see but not collected.
bulk <- fish$fsh_bulkCount %>%
  filter(eventID != bad_event) %>%
  select(eventID, scientificName, count = bulkFishCount)

head(bulk, 3)
#>            eventID     scientificName count
#> 1 HOPB.2024.spring Rhinichthys atratulus    24
#> 2 LEWI.2024.spring     Cottus girardi    79
#> 3 LEWI.2024.spring     Cottus girardi    68#This is different from me

sum(measured$count)
#> [1] 4335

sum(bulk$count)
#> [1] 1176
#> 
#> 

# Now to understand sample events and the different species in bulk data, we can use:

fish_counts <- bind_rows(measured, bulk) %>%
  group_by(eventID, scientificName) %>%
  summarise(count = sum(count), .groups = "drop")

nrow(fish_counts)
#> [1] 75

sum(fish_counts$count)
#> [1] 5511

n_distinct(fish_counts$scientificName)
#> [1] 35
#> 
#> 


#Catch per unit effort with the number of passes, excluding the bad event
passes <- fish$fsh_perPass %>%
  filter(eventID != bad_event) %>%
  count(eventID, name = "passes")

fish_long <- fish_counts %>%
  left_join(passes, by = "eventID") %>%
  mutate(per_pass = count / passes) %>%
  separate(eventID, into = c("siteID", "year", "bout"), sep = "\\.")#This is separating that variable to separate by period.

head(fish_long, 4)
#> # A tibble: 4 x 7
#>   siteID year  bout  scientificName          count passes per_pass
#>   <chr>  <chr> <chr> <chr>                   <int>  <int>    <dbl>
#> 1 HOPB   2024  fall  Rhinichthys atratulus     328     12    27.3
#> 2 HOPB   2024  fall  Salmo salar                67     12     5.58
#> 3 HOPB   2024  fall  Salvelinus fontinalis      51     12     4.25
#> 4 HOPB   2024  fall  Semotilus atromaculatus   214     12    17.8
#

#Fabrication of the Community dataset
wide <- fish_long %>%
  select(siteID, bout, scientificName, per_pass) %>%
  pivot_wider(names_from = scientificName, values_from = per_pass, values_fill = 0)#Values fill is avoiding NA's and instead of that being filled by 0

dim(wide)
#> [1] 12 37

comm <- wide %>%
  select(-siteID, -bout) %>%
  as.data.frame()

rownames(comm) <- paste(wide$siteID, wide$bout, sep = "_")

comm[1:4, 1:2]
#>             Rhinichthys atratulus Salmo salar
#> HOPB_fall                27.33333    5.583333
#> HOPB_spring              27.77778    3.111111
#> LECO_fall                27.08333    0.000000
#> LECO_spring              21.88889    0.000000
#> 

range(rowSums(comm))
#> [1] 17.83333 94.00000

sum(colSums(comm) == 0)
#> [1] 0
#> 
#Now we wanted to seed the nmds

set.seed(42)
nmds <- metaMDS(comm, distance = "bray", k = 2, trymax = 100, trace = 0)
#> Warning message:
#> In metaMDS(comm, distance = "bray", k = 2, trymax = 100, trace = 0) :
#>   stress is (nearly) zero: you may have insufficient data

nmds
#>
#> Call:
#> metaMDS(comm = comm, distance = "bray", k = 2, trymax = 100,      trace = 0)
#>
#> global Multidimensional Scaling using monoMDS
#>
#> Data:     wisconsin(sqrt(comm))
#> Distance: bray
#>
#> Dimensions: 2
#> Stress:     8.986448e-05  Super tiny stress
#> Stress type 1, weak ties
#> Best solution was repeated 2 times in 20 tries
#> The best solution was from try 10 (random start)
#> Scaling: centring, PC rotation, halfchange scaling
#> Species: expanded scores based on 'wisconsin(sqrt(comm))'
#> 
#Here we are observing a mistake

#So, we need to see the sites scores, and we need to see what happen
round(scores(nmds, display = "sites"), 1)
#>              NMDS1 NMDS2
#> HOPB_fall   -732.8 -22.5
#> HOPB_spring -732.7 -22.5
#> LECO_fall   -733.9 -22.1
#> LECO_spring -733.8 -22.3
#> LEWI_fall   -730.1  89.6
#> LEWI_spring -730.1  89.4
#> MAYF_fall   3662.7   0.0
#> MAYF_spring 3664.1  -0.1
#> POSE_fall   -732.9 -21.9
#> POSE_spring -732.9 -21.9
#> WALK_fall   -733.8 -22.9
#> WALK_spring -733.7 -22.9 # This data they are so different, so for that reason the results show that mistake
#> 


# With bray curtis we are going to create the distances that the NMDS have
d <- vegdist(wisconsin(sqrt(comm)), method = "bray")

round(summary(as.vector(d)), 2)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.
#>    0.25    0.74    0.81    0.81    0.98    1.00

sum(d >= 0.999)
#> [1] 8

#8 sites that are super different from each other 

length(d)
#> [1] 66#This is looking in the paired examples

#Now we are going yo see the pair of visits
rowSums(comm > 0)
#>   HOPB_fall HOPB_spring   LECO_fall LECO_spring   LEWI_fall LEWI_spring
#>           4           5           5           4           7           5
#>   MAYF_fall MAYF_spring   POSE_fall POSE_spring   WALK_fall WALK_spring
#>          15          17           5           4           2           2
#>          

#As this data is so different between them, that is not good for an NMDS
saveRDS(comm, "data/processed/fish_community.rds")
saveRDS(wide[, c("siteID", "bout")], "data/processed/fish_labels.rds")

