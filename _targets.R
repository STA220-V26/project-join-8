library(targets)
library(tarchetypes) # For extra target archetypes
library(qs2)

#------ loading in interactive session----------------------------
pkgs <- c(
  "janitor", 
  "labelled", 
  "pointblank", 
  "rvest", 
  "tidyverse", 
  "data.table", 
  "fs", 
  "zip",
  "broom"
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
  tar_target(patients_covered, 
    patients %>%
      group_by(id) %>%
      summarise(
        insured = as.integer(healthcare_coverage > 0),
        .groups = "drop"
      )
    ),

  tar_target(vaccinated,
    immunizations %>%
      group_by(patient) %>%
      summarise(
        vaccinated = as.integer(any(grepl("COVID-19", description))),
        .groups = "drop"
      )
  ),

  # Step 6: Join patient HC coverage and COVID-19 vaccination
  #merged data to create patient_data which includes patient id, whether they are insured and whether they received COVID-19 vaccine
  tar_target(patient_data, 
    patients_covered %>%
      left_join(vaccinated, by = c("id" = "patient"))%>%
      mutate(
        vaccinated = ifelse(is.na(vaccinated), 0, vaccinated),
        vaccinated = factor(vaccinated,
          levels = c(0, 1),
          labels = c("Not Vaccinated", "Vaccinated")),
        insured = factor(insured,
          levels = c(0, 1),
          labels = c("Not Insured", "Insured"))
        )
  ),

  # Step 7: #4 figures 1 table and 1 figure/graph
  tar_target(figure_one,
    patient_data %>%
      ggplot(aes(x = factor(vaccinated,
        levels = c(0,1),
        labels = c("Not Vaccinated", "Vaccinated")))) +
      geom_text(
      stat = "count",
      aes(label = scales::percent(after_stat(count / sum(count)))),
      vjust = -0.5) +
      geom_bar(fill = "skyblue") +
      labs(
        title = "Distribution of COVID-19 vaccination",
        x = NULL,
        y = "# of Patients") +
      theme_minimal()),

tar_target(figure_two,
  patient_data %>%
    ggplot(aes(x = factor(insured,
        levels = c(0,1),
        labels = c("Not Insured", "Insured")))) + 
    geom_text(
      stat = "count",
      aes(label = scales::percent(after_stat(count / sum(count)))),
      vjust = -0.5) +
    geom_bar(fill = "skyblue") +
    labs(
    title = "Distribution of Insured",
    x = "Coverage",
    y = "Count") +
    theme_minimal()),

  tar_target(model,glm(vaccinated ~ insured, family = binomial, data = patient_data)),

  tar_target(table_one, 
    broom::tidy(model,
    exponentiate = TRUE,
    conf.int = TRUE)
  )
  


)

   

