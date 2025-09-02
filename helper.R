library(shiny)
library(shinyjs) 
library(tibble)
library(magick)
library(shiny)
library(magick)
library(shinyjs)
library(readr)
library(tidyverse)
library(shiny)
library(shinyjs)
library(shinyWidgets)
library(ggplot2)
library(magick)
library(shiny)
library(magick)
library(dplyr)
library(purrr)
library(ggplot2)


save_to_nextcloud <- function(file_path, cloud_folder, file_name, username, password) {
  
  print(paste("Local file path:", file_path))
  print(paste("File name:", file_name))
  
  url <- paste0("insert_path/", cloud_folder, "/", URLencode(file_name))
  print(paste("Nextcloud URL:", url))
  
  result <- httr::PUT(
    url,
    httr::authenticate(username, password),
    body = httr::upload_file(file_path)
  )
  
  if (httr::status_code(result) == 201) {
    print("File uploaded successfully.")
  } else {
    print(httr::content(result))
  }
}


load_from_next_cloud <- function(cloud_folder, file_name, username, password) {
  url <- paste0("insert_path", cloud_folder, "/", URLencode(file_name))
  print(paste("Nextcloud URL:", url))
  
  result <- httr::GET(
    url,
    httr::authenticate(username, password)
  )
  
  if (httr::status_code(result) == 200) {
    counter <- as.numeric(rawToChar(result$content))
  } else {
    print("Failed to load counter from Nextcloud.")
    print(httr::content(result))
    counter <- 1  
  }
  
  return(counter)
}

