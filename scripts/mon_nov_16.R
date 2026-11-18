setwd("C:/Users/laura/Documents/PhD_Penn_State/Classes/Reproducible_Data/Week_13")
getwd()

install.packages("neonUtilities")
library(tidyverse)
library(neonUtilities)
packageVersion("neonUtilities")

#Here we are creating a file that have the token of NEON
file.edit("~/.Renviron")

#This is not working
token <- Sys.getenv("NEON_TOKEN")

inv_test <- loadByProduct(
  dpID = "DP1.20120.001",
  site = "HOPB",
  startdate = "2024-01",
  enddate = "2024-12",
  token = "eyJhbGciOiJFUzI1NiIsInR5cCI6IkpXVCJ9.eyJpc3MiOiJodHRwczovL2RhdGEubmVvbnNjaWVuY2Uub3JnLyIsImF1ZCI6Imh0dHBzOi8vZGF0YS5uZW9uc2NpZW5jZS5vcmcvYXBpL3YwLyIsImlhdCI6MTc5NDg0MzcwNCwiZXhwIjoxODI2Mzc5NzA0LCJzdWIiOiJsYXVyYW1hbnJpcXVlMTU0QGdtYWlsLmNvbSIsImVtYWlsIjoibGF1cmFtYW5yaXF1ZTE1NEBnbWFpbC5jb20iLCJzY29wZSI6InJhdGU6cHVibGljIn0.QuZr5TIWAiVgIH_Z89GHeKJ8E1WFngbYfdjvjzRYkwGs4a73sCumHuju_2wYzld21v-3Sli1hgvvKwSFs3afhw"
)
y#Here it is asking if I'm ok with download that file, so we say yes with y

class(inv_test)
length(inv_test)
names(inv_test)
head(inv_test$inv_fieldData)

#For the microtaxonomy extended one

#Solution of the token problem
token <-"eyJhbGciOiJFUzI1NiIsInR5cCI6IkpXVCJ9.eyJpc3MiOiJodHRwczovL2RhdGEubmVvbnNjaWVuY2Uub3JnLyIsImF1ZCI6Imh0dHBzOi8vZGF0YS5uZW9uc2NpZW5jZS5vcmcvYXBpL3YwLyIsImlhdCI6MTc5NDg0MzcwNCwiZXhwIjoxODI2Mzc5NzA0LCJzdWIiOiJsYXVyYW1hbnJpcXVlMTU0QGdtYWlsLmNvbSIsImVtYWlsIjoibGF1cmFtYW5yaXF1ZTE1NEBnbWFpbC5jb20iLCJzY29wZSI6InJhdGU6cHVibGljIn0.QuZr5TIWAiVgIH_Z89GHeKJ8E1WFngbYfdjvjzRYkwGs4a73sCumHuju_2wYzld21v-3Sli1hgvvKwSFs3afhw"

#Creating a loop for download all the data, we need to give it everything that is going to change
sites <- c("HOPB", "LEWI", "POSE", "WALK", "LECO", "MAYF")

#Here we creted a dataframe with tribble function of tiduverse (I think), and give the code everything that it needs.
plan <- tribble(
  ~name,                 ~dpID,           ~package,   ~timeIndex, ~provisional,
  "macroinvertebrates",  "DP1.20120.001", "basic",    "all",      FALSE,
  "fish",                "DP1.20107.001", "basic",    "all",      FALSE,
  "microbe_abundance",   "DP1.20277.001", "basic",    "all",      FALSE,
  "microbe_taxonomy",    "DP1.20086.002", "expanded", "all",      FALSE,
  "par",                 "DP1.20042.001", "basic",    "30",       FALSE,
  "habitat",             "DP1.20001.001", "basic",    "all",      TRUE,
  "riparian_cover",      "DP1.20191.001", "basic",    "all",      FALSE,
  "sediment",            "DP1.20194.001", "basic",    "all",      FALSE,
  "water_temperature",   "DP1.20053.001", "basic",    "30",       FALSE,
  "discharge",           "DP4.00130.001", "basic",    "15",       TRUE
)

getwd()

neon_dir <- "raw"#This is creating a folder
neon_dir

#Here I'm creating the folder raw
dir.create(neon_dir, recursive = TRUE, showWarnings = FALSE)


#Now the for loop
neon_data <- list()

for (i in seq_len(nrow(plan))) {
  product_name <- plan$name[i]
  file_path <- file.path(neon_dir, paste0(product_name, ".rds"))
  
  if (file.exists(file_path)) {
    print(paste(product_name, "was already downloaded"))
    neon_data[[product_name]] <- readRDS(file_path)
    next
  }
  
  print(paste("Downloading", product_name))
  downloaded <- try(
    loadByProduct(
      dpID = plan$dpID[i],
      site = sites,
      startdate = "2024-01",
      enddate = "2024-12",
      package = plan$package[i],
      timeIndex = plan$timeIndex[i],
      include.provisional = plan$provisional[i],
      check.size = FALSE,
      token = token
    ),
    silent = TRUE
  )
  
  if (inherits(downloaded, "try-error")) {
    print(paste("Could not download", product_name))
    cat(downloaded)
  } else if (is.null(downloaded)) {
    print(paste("No data came back for", product_name))
  } else {
    neon_data[[product_name]] <- downloaded
    saveRDS(downloaded, file_path)
  }
}

setdiff(plan$name, names(neon_data))
#microbe_taxonomy

#For loop to see if all of the sites have the same data
for(product_name in names (neon_data)) {
  for(table_name in names (neon_data[[product_name]])) {
    one_table <- neon_data [[product_name]][[table_name]]

    
    if (is.data.frame(one_table) && "siteID" %in% names(one_table))  {
      sites_found <- paste(sort(unique(one_table$siteID)), collapse = " ")
      print(paste(product_name, table_name, ":", sites_found))
    }
   }
}

#Wednesday 18-11-2026

#If statement
#We can put different conditions, and is alwys go in order
x <- 0

if (x > 3) {
  print("x is bigger than 3")
} else if (x > 0) {
  print("x is positive, but small")
} else {
  print("x is zero or negative")
}
#> [1] "x is zero or negative"
#> 

#To correct the error with the taxonomy taxa will run this code becasuse of the windows

#This is creating a folder 
if (!("microbe_taxonomy" %in% names(neon_data)) && .Platform$OS.type == "windows") {
  dir.create("C:/neon_zips", showWarnings = FALSE)
  
  zipsByProduct(
    dpID = "DP1.20086.002",
    site = sites,
    startdate = "2024-01",
    enddate = "2024-12",
    package = "expanded",
    check.size = FALSE,
    savepath = "C:/neon_zips",
    token = token
  )
  
  microbe_taxonomy <- stackByTable("C:/neon_zips/filesToStack20086", savepath = "envt")
  
  neon_data[["microbe_taxonomy"]] <- microbe_taxonomy
  saveRDS(microbe_taxonomy, file.path(neon_dir, "microbe_taxonomy.rds"))
}