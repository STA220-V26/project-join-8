library(targets)
library(tarchetypes) # For extra target archetypes
library(qs2)

#------ loading in interactive session----------------------------
pkgs <- c(
  "janitor", # data cleaning
  "labelled", # labeling data
  "pointblank", # data validation and exploration
  "rvest", # get data from web pages
  "tidyverse", # Data management
  "data.table", # fast data management
  "fs", # to work wit hthe file system
  "zip" # manipulate zip files
)

install.packages(setdiff(pkgs, row.names(installed.packages())))

invisible(lapply(pkgs, library, character.only = TRUE))

# Declare packages used in the pipeline
tar_option_set(packages = pkgs, format = "qs")  # Default storage format. qs (which is actually qs2) is fast.


# Check if file exists, if not, it will download
if (!fs::file_exists("data.zip")) {
  message("Downloading data.zip from GitHub")
  curl::curl_download(
    "https://github.com/STA220/cs/raw/refs/heads/main/data.zip",
    "data.zip",
    quiet = FALSE
  )
}

# List steps of your pipeline
list(
  # Step 1: Register the data
  tar_target(zipdata, "data.zip", format = "file"),

  # Step 2: unzip the data
  tar_target(csv_files, zip::unzip(zipdata)),

  # Step 3: Load patients file raw data
  tar_target(patients, data.table::fread("data-fixed/patients.csv")),

  # Step 4: Load immunizations file raw data
  tar_target(immunizations, data.table::fread("data-fixed/immunizations.csv")),

  # Step 5: Select data columns for use
  tar_target(patients_covered, patients[, .(id, healthcare_coverage = as.integer(healthcare_coverage > 0))])

  #tar_target(vaccinated, immunizations %>%
   # select(patient, description) %>%


)
