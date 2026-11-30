
# Windows
setwd("C:/Users/laura/Documents/PhD_Penn_State/Classes/Reproducible_Data/Week_13/neon-streams")

getwd()

#Creating the directories
dir.create("scripts")
dir.create(file.path("data", "raw"), recursive = TRUE)
dir.create(file.path("data", "processed"))
dir.create(file.path("output", "figures"), recursive = TRUE)

#We modify it to not pushing the huge databases all the time, ignoring this folder
file.edit(".gitignore")

#Copying the datafiles in 
file.copy(list.files("C:/Users/laura/Documents/PhD_Penn_State/Classes/Reproducible_Data/Week_13/raw", full.names = TRUE), "data/raw")
file.copy("C:/Users/laura/Documents/PhD_Penn_State/Classes/Reproducible_Data/Week_13/mon_nov_16.R", "scripts")

list.files("data/raw")
list.files("scripts")

neon_dir <- file.path("data", "raw")
