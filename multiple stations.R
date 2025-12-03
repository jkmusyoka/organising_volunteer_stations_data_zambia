########################################
# 0. Install and load required packages
########################################

# install.packages("readxl")   # run once if not installed
# install.packages("dplyr")
# install.packages("purrr")
# install.packages("stringr")
# install.packages("readr")
# install.packages("tools")    # usually comes with R, but just in case

library(readxl)   # for reading Excel .xls / .xlsx files
library(dplyr)    # for data manipulation (select, filter, mutate, etc.)
library(purrr)    # for functional programming (map over a list)
library(stringr)  # for working with file names and text (string operations)
library(readr)    # for writing the final data to CSV
library(tools)    # for working with file paths (e.g. remove extension)

########################################
# 1. User settings (you will edit these)
########################################

# Path to the folder where all your .xls files are stored.
# Change this to match your computer.
folder <- "C:/data/stations"

# How many rows at the top of each Excel file should be skipped BEFORE the header row.
# Example: if the real column names are on row 6, then you skip the first 5 rows.
SKIP_ROWS <- 5

# The exact column names in the Excel data table that contain the date and the reading.
# Open one file in Excel and check the header row to see what they are called.
DATE_COL    <- "Date"      # e.g. "Date", "DATE", "date", or "ObsDate", etc.
READING_COL <- "Rainfall"  # e.g. "Rainfall", "Reading", "Value", etc.

########################################
# 2. List all .xls files in the folder
########################################

# list.files() looks inside the folder and returns all file names that match a pattern.
# pattern = "\\.xls$" means: file names that end with ".xls"
# full.names = TRUE means: return the full path (folder + file name) for each file.
files <- list.files(
  path       = folder,      # where to look
  pattern    = "\\.xls$",   # only files ending with .xls
  full.names = TRUE         # include full path, not just the file name
)

# At this point, 'files' is a character vector like:
# c("C:/data/stations/080123 SINAZONGWE FARM.xls",
#   "C:/data/stations/080124 SOME OTHER STATION.xls", ...)

########################################
# 3. Function to read ONE file and clean it
########################################

# We define a function that:
# - Takes the path of ONE .xls file
# - Extracts station_code and station_name from the file name
# - Reads the data table (skipping header formatting rows)
# - Keeps only date and reading
# - Returns a clean data frame with:
#   station_code, station_name, date, reading

read_one_file <- function(path) {
  # ---- 3.1 Extract station code and name from the FILE NAME ----
  
  # basename(path) removes the folder and leaves just the file name
  # e.g. "C:/data/stations/080123 SINAZONGWE FARM.xls" -> "080123 SINAZONGWE FARM.xls"
  file_name_with_ext <- basename(path)
  
  # file_path_sans_ext() removes the ".xls" extension
  # e.g. "080123 SINAZONGWE FARM.xls" -> "080123 SINAZONGWE FARM"
  fname <- file_path_sans_ext(file_name_with_ext)
  
  # Here we assume the file name structure is:
  # "<station_code> <station_name>"
  # e.g. "080123 SINAZONGWE FARM"
  
  # str_extract() with "^[^ ]+" takes everything from the start of the string
  # up to (but not including) the first space. That is our station_code.
  # "080123 SINAZONGWE FARM" -> "080123"
  station_code <- str_extract(fname, "^[^ ]+")
  
  # str_remove() with "^[^ ]+\\s*" removes the first token (the code) and any spaces after it.
  # "080123 SINAZONGWE FARM" -> "SINAZONGWE FARM"
  # str_trim() then removes any extra leading/trailing spaces.
  station_name <- fname %>%
    str_remove("^[^ ]+\\s*") %>%  # remove code and the space after
    str_trim()                    # clean up spaces at the edges
  
  # ---- 3.2 Read the Excel data table ----
  
  # read_excel() reads the contents of the Excel file.
  # skip = SKIP_ROWS tells it to skip the first SKIP_ROWS rows, which are usually titles, notes, etc.
  # The next row after skipping becomes the header row (column names).
  raw_data <- read_excel(
    path,
    skip = SKIP_ROWS
  )
  
  # At this point:
  # - 'raw_data' is a data frame with all columns from the table (date, reading, maybe others).
  
  # ---- 3.3 Standardise and select the columns we need ----
  
  # We use dplyr verbs to clean things:
  clean_data <- raw_data %>%
    # rename() creates new names for columns.
    # all_of(DATE_COL) tells R "rename the column whose name equals DATE_COL to 'date'".
    # same for READING_COL -> "reading".
    rename(
      date    = all_of(DATE_COL),
      reading = all_of(READING_COL)
    ) %>%
    
    # select() keeps only the date and reading columns, and drops everything else.
    select(date, reading) %>%
    
    # filter() removes rows where date or reading is missing (NA).
    # This helps get rid of blank lines at the bottom or in between.
    filter(
      !is.na(date),
      !is.na(reading)
    ) %>%
    
    # mutate() adds two new columns: station_code and station_name.
    # These are the values we extracted from the file name earlier.
    mutate(
      station_code = station_code,
      station_name = station_name
    ) %>%
    
    # Finally, reorder the columns to match your desired structure.
    select(station_code, station_name, date, reading)
  
  # Return the cleaned data frame for this one file.
  return(clean_data)
}

########################################
# 4. Apply the function to ALL files
########################################

# map_dfr() from purrr:
# - Applies read_one_file() to each element of 'files'
# - 'dfr' means "row-bind all results into one big data frame".
#
# So for every file in 'files', R will:
#   1. Read and clean it using read_one_file()
#   2. Stack the resulting data frames on top of each other
#      into one big data frame called 'all_data'

all_data <- map_dfr(
  .x  = files,          # the list of file paths
  .f  = read_one_file   # the function to apply to each path
)

########################################
# 5. Save the merged result as a CSV
########################################

# write_csv() writes the data frame to a CSV file on disk.
# You can open this in Excel, R, Python, etc.
output_path <- "C:/data/all_stations_merged.csv"

write_csv(
  x    = all_data,   # the data frame to write
  file = output_path # where to save it
)

# After running this script, you should have a file:
# C:/data/all_stations_merged.csv
# with columns: station_code, station_name, date, reading
