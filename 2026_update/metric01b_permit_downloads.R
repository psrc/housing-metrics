library(readr)
library(dplyr)
library(stringr)
library(lubridate)
library(purrr)
library(readxl)

# Inputs ------------------------------------------------------------------
psrc_msas <- c("14740", "42660")

# Functions ---------------------------------------------------------------
## for current/partial year, update line 249 for the number of months availble
## current example is 2026 has data available for November so code is 1:11 for Jan to Nov

download_permit_data <- function(y) {
  
  # Data before November 2019 is in the text file format
  if (y < 2019) {
    
    mos <- str_pad(1:12, width = 2, pad = "0")
    base_url <- "https://www.census.gov/construction/bps/txt/tb3u"
    widths <- c(3,6,40,8,8,8,8,8,8,8)
    nms <-c("CSA", "CBSA", "Name", "Total", "1 Unit", "2 Units",
            "3 and 4 Units", "5 Units or More", 
            "Num of Structures With 5 Units or More", "Monthly Coverage Percent*")
    
    processed <- map_dfr(mos, function(m) {
      
      url <- paste0(base_url, y, m, ".txt")
      
      message(glue::glue("Downloading {y}-{m}"))
      
      Sys.sleep(0.7)
      
      tryCatch({
        
        d <- read_fwf(
          file = url,
          col_positions = fwf_widths(widths, nms),
          trim_ws = TRUE,
          show_col_types = FALSE,
          skip = 11
        )
        
        d |>
          filter(CBSA %in% psrc_msas) |>
          mutate(
            across(everything(), ~ ifelse(is.na(.), 0, .)),
            across(-Name, ~ suppressWarnings(as.numeric(.))),
            date = mdy(paste0(m,"-01-",y))
          )
        
      }, error = function(e) {
        
        message("Retrying after delay...")
        Sys.sleep(3)
        
        read_fwf(
          file = url,
          col_positions = fwf_widths(widths, nms),
          trim_ws = TRUE,
          show_col_types = FALSE,
          skip = 11
        )
        
      }) # end of try/catch loop
      
    }) #end of map function that combines data into one tibble
    
  } # end of if statement for downloading data pre-2019 when everything was still in text files
  
  # Data for 2019 changes in November from text to xls
  if (y == 2019) {
    
    # January through October
    mos <- str_pad(1:10, width = 2, pad = "0")
    base_url <- "https://www.census.gov/construction/bps/txt/tb3u"
    widths <- c(3,6,40,8,8,8,8,8,8,8)
    nms <-c("CSA", "CBSA", "Name", "Total", "1 Unit", "2 Units",
            "3 and 4 Units", "5 Units or More", 
            "Num of Structures With 5 Units or More", "Monthly Coverage Percent*")
    
    p1 <- map_dfr(mos, function(m) {
      
      url <- paste0(base_url, y, m, ".txt")
      
      message(glue::glue("Downloading {y}-{m}"))
      
      Sys.sleep(0.7)
      
      tryCatch({
        
        d <- read_fwf(
          file = url,
          col_positions = fwf_widths(widths, nms),
          trim_ws = TRUE,
          show_col_types = FALSE,
          skip = 11
        )
        
        d |>
          filter(CBSA %in% psrc_msas) |>
          mutate(
            across(everything(), ~ ifelse(is.na(.), 0, .)),
            across(-Name, ~ suppressWarnings(as.numeric(.))),
            date = mdy(paste0(m,"-01-",y))
          )
        
      }, error = function(e) {
        
        message("Retrying after delay...")
        Sys.sleep(3)
        
        read_fwf(
          file = url,
          col_positions = fwf_widths(widths, nms),
          trim_ws = TRUE,
          show_col_types = FALSE,
          skip = 11
        )
        
      }) # end of try/catch loop
      
    }) #end of map function that combines data into one tibble for Jan-Oct 2019
    
    # November & December
    mos <- str_pad(11:12, width = 2, pad = "0")
    base_url <- "https://www.census.gov/construction/bps/xls/msamonthly"
    
    p2 <- map_dfr(mos, function(m) {
      
      message(glue::glue("Downloading {y}-{m}"))
      tmp <- tempfile(fileext = ".xls")
      download.file(paste0(base_url,"_",y, m,".xls"), tmp, mode = "wb", quiet = TRUE)
      d <- read_excel(tmp, range = "A8:J1000")
      
      d <- d |>
        filter(CBSA %in% psrc_msas) |>
        mutate(
          across(everything(), ~ ifelse(is.na(.), 0, .)),
          across(-Name, ~ suppressWarnings(as.numeric(.))),
          date = mdy(paste0(m,"-01-",y)))
      
    }) #end of map function that combines data into one tibble for Nov-Dec 2019
    
    processed <- bind_rows(p1, p2)
    
  } # end of if statement for downloading data in 2019
  
  # Data between 2020 and 2023 is in Excel format but on msa
  if (y >2019 & y < 2024) {
    
    mos <- str_pad(1:12, width = 2, pad = "0")
    base_url <- "https://www.census.gov/construction/bps/xls/msamonthly"
    
    processed <- map_dfr(mos, function(m) {
      
      url <- paste0(base_url, y, m, ".txt")
      Sys.sleep(0.7)
      
      tryCatch({
        
        message(glue::glue("Downloading {y}-{m}"))
        tmp <- tempfile(fileext = ".xls")
        download.file(paste0(base_url,"_",y, m,".xls"), tmp, mode = "wb", quiet = TRUE)
        d <- read_excel(tmp, range = "A8:J1000")
        
        d <- d |>
          filter(CBSA %in% psrc_msas) |>
          mutate(
            across(everything(), ~ ifelse(is.na(.), 0, .)),
            across(-Name, ~ suppressWarnings(as.numeric(.))),
            date = mdy(paste0(m,"-01-",y)))
        
        
      }, error = function(e) {
        
        message("Retrying after delay...")
        Sys.sleep(3)
        
        tmp <- tempfile(fileext = ".xls")
        download.file(paste0(base_url,"_",y, m,".xls"), tmp, mode = "wb", quiet = TRUE)
        d <- read_excel(tmp, range = "A8:J1000")
        
        d <- d |>
          filter(CBSA %in% psrc_msas) |>
          mutate(
            across(everything(), ~ ifelse(is.na(.), 0, .)),
            across(-Name, ~ suppressWarnings(as.numeric(.))),
            date = mdy(paste0(m,"-01-",y)))
        
      }) # end of try/catch loop
      
    }) #end of map function that combines data into one tibble
    
  } # end of if statement for downloading data 2020 to 2023
  
  # Data from 2024 onward is in Excel format but on cbsa
  if (y >2023 & y < 2026) {
    
    mos <- str_pad(1:12, width = 2, pad = "0")
    base_url <- "https://www.census.gov/construction/bps/xls/cbsamonthly"
    
    processed <- map_dfr(mos, function(m) {
      
      url <- paste0(base_url, y, m, ".txt")
      Sys.sleep(0.7)
      
      tryCatch({
        
        message(glue::glue("Downloading {y}-{m}"))
        tmp <- tempfile(fileext = ".xls")
        download.file(paste0(base_url,"_",y, m,".xls"), tmp, mode = "wb", quiet = TRUE)
        d <- read_excel(tmp, range = "A8:J1000")
        
        d <- d |>
          filter(CBSA %in% psrc_msas) |>
          mutate(
            across(everything(), ~ ifelse(is.na(.), 0, .)),
            across(-Name, ~ suppressWarnings(as.numeric(.))),
            date = mdy(paste0(m,"-01-",y)))
        
        
      }, error = function(e) {
        
        message("Retrying after delay...")
        Sys.sleep(3)
        
        tmp <- tempfile(fileext = ".xls")
        download.file(paste0(base_url,"_",y, m,".xls"), tmp, mode = "wb", quiet = TRUE)
        d <- read_excel(tmp, range = "A8:J1000")
        
        d <- d |>
          filter(CBSA %in% psrc_msas) |>
          mutate(
            across(everything(), ~ ifelse(is.na(.), 0, .)),
            across(-Name, ~ suppressWarnings(as.numeric(.))),
            date = mdy(paste0(m,"-01-",y)))
        
      }) # end of try/catch loop
      
    }) #end of map function that combines data into one tibble
    
  } # end of if statement for downloading data from 2024 onward
  
  # update for partial years - check https://www.census.gov/construction/bps/msamonthly.html to see the most recent month released
  if (y == 2026) {
    
    mos <- str_pad(1:11, width = 2, pad = "0")
    base_url <- "https://www.census.gov/construction/bps/xls/cbsamonthly"
    
    processed <- map_dfr(mos, function(m) {
      
      url <- paste0(base_url, y, m, ".txt")
      Sys.sleep(0.7)
      
      tryCatch({
        
        message(glue::glue("Downloading {y}-{m}"))
        tmp <- tempfile(fileext = ".xls")
        download.file(paste0(base_url,"_",y, m,".xls"), tmp, mode = "wb", quiet = TRUE)
        d <- read_excel(tmp, range = "A8:J1000")
        
        d <- d |>
          filter(CBSA %in% psrc_msas) |>
          mutate(
            across(everything(), ~ ifelse(is.na(.), 0, .)),
            across(-Name, ~ suppressWarnings(as.numeric(.))),
            date = mdy(paste0(m,"-01-",y)))
        
        
      }, error = function(e) {
        
        message("Retrying after delay...")
        Sys.sleep(3)
        
        tmp <- tempfile(fileext = ".xls")
        download.file(paste0(base_url,"_",y, m,".xls"), tmp, mode = "wb", quiet = TRUE)
        d <- read_excel(tmp, range = "A8:J1000")
        
        d <- d |>
          filter(CBSA %in% psrc_msas) |>
          mutate(
            across(everything(), ~ ifelse(is.na(.), 0, .)),
            across(-Name, ~ suppressWarnings(as.numeric(.))),
            date = mdy(paste0(m,"-01-",y)))
        
      }) # end of try/catch loop
      
    }) #end of map function that combines data into one tibble
    
  } # end of if statement for downloading data from 2026/partial year
  
  processed <- processed |>
    select("date", 
           "CBSA", 
           "Name", 
           "Total", 
           "1 Unit", 
           "2 Units", 
           "3 and 4 Units",
           "5 Units or More", 
           "Num of Structures With 5 Units or More")
  
  return(processed)  
}

# Process Permit Data: 2010 to 2026 most recent available-------------------------------------------------
building_permits <- map_dfr(2010:2026, download_permit_data)
saveRDS(building_permits, "building_permit_data_by_msa.rds")
