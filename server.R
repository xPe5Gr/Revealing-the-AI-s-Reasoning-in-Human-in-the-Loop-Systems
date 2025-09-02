library(shiny)
library(shinyjs)
library(tibble)
library(magick)
library(readr)
library(tidyverse)
library(shinyWidgets)
library(dplyr)
library(purrr)
library(ggplot2)

options(shiny.trace = FALSE)

source("helper.R")

server <- function(input, output, session) {
  username <- "username"
  password <- "password"
  
  rand_folder <- "r"
  random_number <- sample(0:1, 1)
  random_number <- load_from_next_cloud(rand_folder, "rand.txt", username, password)
  print(paste("Control or Treatment:", random_number))
  
  if(random_number == 1){
    csv_attention_cloud_folder <- "t/t_ac_csv"
    img_attention_cloud_folder <- "t/t_ac_img"
    csv_cloud_folder <- "t/t_csv"
    fail_folder <- "t/t_f"
    img_cloud_folder <- "t/t_img"
    question_folder <- "t/t_q"
    csv_uebung_cloud_folder <- "t/t_u_csv"
    img_uebung_cloud_folder <- "t/t_u_img"
    time_cloud_folder <- "t/t_t"
    count_folder <- "t/t_count"
  } else if(random_number == 0){
    csv_attention_cloud_folder <- "c/c_ac_csv"
    img_attention_cloud_folder <- "c/c_ac_img"
    csv_cloud_folder <- "c/c_csv"
    fail_folder <- "c/c_f"
    img_cloud_folder <- "c/c_img"
    question_folder <- "c/c_q"
    csv_uebung_cloud_folder <- "c/c_u_csv"
    img_uebung_cloud_folder <- "c/c_u_img"
    time_cloud_folder <- "c/c_t"
    count_folder <- "c/c_count"
  }
  
  counter <- load_from_next_cloud(count_folder, "counter.txt", username, password)

  if(random_number == 1) {
    img_dir <- "data_t/retrain_random"
  } else if(random_number == 0) {
    img_dir <- "data_c/retrain_random"
  }
  
  all_images <- list.files(img_dir, pattern = "\\.png$", full.names = TRUE)
  
  selected_indices <- (counter:(counter + 4))
  
  selected_images_from_folder <- all_images[selected_indices]
  selected_images <- selected_images_from_folder
  
  print(selected_images)

  if(random_number == 1) {
   random_number_new <- 0
  } else if(random_number == 0) {
    random_number_new <- 1
  }
  rand_temp_path <- tempfile(fileext = ".txt")
  write(random_number_new, file = rand_temp_path)
  save_to_nextcloud(rand_temp_path, rand_folder, "rand.txt", username, password)

  closeAllConnections()
  shinyjs::useShinyjs()

  time_data <- reactiveValues(log = data.frame(Tab = character(), Time = numeric(), stringsAsFactors = FALSE))

  if(random_number == 1){
    loaded_image <- image_read("insert_path/attentioncheck_1.png")
  } else if(random_number == 0){
    loaded_image <- image_read("insert_path/attentioncheck_0.jpg")
  }
  
  loaded_image_ueb <- image_read("ubung.png")
  
  img_info <- image_info(loaded_image)
  img_width <- img_info$width
  img_height <- img_info$height
  
  img_info_ueb <- image_info(loaded_image_ueb)
  img_width_ueb  <- img_info_ueb$width
  img_height_ueb  <- img_info_ueb$height
  
  if(random_number == 1){
    save_name = "t_"
  } else if(random_number == 0){
    save_name = "c_"
  }

  user_id <- reactiveVal("")
  q1_response <- reactiveVal(NULL)
  q2_response <- reactiveVal(NULL)
  
  selected_confidence <- reactiveVal(rep("", 6))
  selected_city_6 <- reactiveVal(NULL)
  confidence_level_6 <- reactiveVal(NULL)
  
  extract_class_from_filename <- function(filename) {
    parts <- strsplit(basename(filename), "_")[[1]]
    class_name <- parts[length(parts)]
    class_name <- gsub("\\.png", "", class_name)
    return(class_name)
  }
  
  page <- reactiveVal(1)
  coords <- reactiveVal(tibble(
    x = numeric(),
    y = numeric(),
    polygon_id = integer(),
    name = character(),
    is_complete = logical()
  ))
  polygon_id <- reactiveVal(1)
  
  selected_city <- reactiveVal(rep("", 6))
  
  step <- reactiveVal(1)

  output$page_content <- renderUI({
    current_page <- page()
    if (current_page == 1) {
      tagList(
        div(style = "font-size: 18px; text-align: center; margin: 0 auto; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            h2("Welcome! We're Glad to Have You Here!", style = "color: #003366; font-weight: bold; text-align: center;"),
            
            p("We aim to explore effective collaboration between ", strong("ARTIFICIAL INTELLIGENCE"), "and " , strong("HUMANS"),
              style = "font-size: 18px; text-align: center; margin-bottom: 40px; margin-top: 20px; margin-bottom: -5 px;"),
            
            div(style = "display: flex; flex-direction: column; align-items: center; max-width: 400px; margin-top: -50px; margin: 0 auto; padding: 15px; border-radius: 5px; border: 1px solid #ddd;",
                textInput("user_id_input", 
                          label = div(style = "font-size: 18px; font-weight: bold; color: #003366; text-align: center; margin-bottom: 10px;", "Please enter your Prolific ID:"),
                          placeholder = "Prolific ID", width = '100%'),
                
                div(style = "font-size: 14px; color: #666; text-align: center;",
                    "The Prolific ID is required to track your work.")
            ),
            
            p("If a disconnection occurs, ", strong("please do not repeat"), " the study.",
              style = "font-size: 18px; text-align: center; margin-bottom: 40px; margin-top: 40px; margin-bottom: -5 px;"),
            
            
            div(style = "display: flex; justify-content: center; margin-top: 50px;",
                actionButton("next_page", "Continue to Introduction", icon = icon("arrow-right"), class = "btn-primary btn-lg",
                             style = "background-color: #007bff; color: white; border: none; border-radius: 5px;")
            )
        )
      )
    } else if (current_page == 2) {
      tagList(
        div(style = "font-size: 18px;  text-align: left; margin: 0 auto; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            h2("Prolific Introduction", style = "color: #003366; font-weight: bold; text-align: left;"),
            
            p("Thank you for your interest in participating in our study on 'Human-AI Collaboration'. Before beginning the study, please carefully read the following consent form and general information.",
              style = "font-size: 18px; text-align: left; margin-top: 20px; margin-bottom: 40px;"),
          
            strong("What Are the Study Conditions?", style = "font-size: 18px; text-align: left; margin-top: 20px;font-size: 18px;"), 
            p(style = "font-size: 18px;", "The study will take ", strong("approximately 15 minutes"), " to complete. Please complete all tasks and answer all questions as accurately and precisely as possible. You are free to withdraw from the study at any time by closing your browser window."),
            p("Please note that ", strong("attention checks"), " will be conducted throughout the study. Failure to pass the checks will result in no compensation being paid to you.",
              style = "font-size: 18px; text-align: left; margin-bottom: 40px;"),
            
            strong("How Is Data Collected?", style = "font-size: 18px; text-align: left; margin-bottom: 40px; font-size: 18px;"),
            p("Data collection and analysis are conducted exclusively in an anonymized and strictly confidential manner, ensuring that your data cannot be linked to your identity. The anonymized data will be used solely by the ------. The data collected will be used as part of our research project and will contribute to scientific presentations and publications. You may withdraw your consent for data collection and analysis at any time after the study, without providing a reason.", 
              style = "font-size: 18px; text-align: left; margin-bottom: 40px;"),
            
            div(style = "width: 100%; display: flex; align-items: left;",
                checkboxInput("consent_checkbox", 
                              label = strong(style = "font-size: 18px;", "I have read and understood the information above and consent to participate in the study."),
                              value = FALSE, 
                              width = '100%')
            ),

            div(style = "display: flex; justify-content: center; margin-top: 20px;",
                actionButton("next_page", "Continue to Introduction", icon = icon("arrow-right"), class = "btn-primary btn-lg",
                             style = "background-color: #007bff; color: white; border: none; border-radius: 5px;")
            )
        )
      )
    } else if (current_page == 3) {
      tagList(

        div(id = "intro1", style = "font-size: 18px; text-align: left; margin: 0 auto; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            h2("Introduction to the Study", style = "color: #003366; font-weight: bold; text-align: left;"),

            p("You will be shown  ", strong("Google Maps images") , " - each depicting a random location from one of four cities: ", 
              style="font-size: 18px text-align: left; margin-top: 20px;"),
            p(HTML("<span style='font-weight: bold;'>Berlin, Hamburg, Jerusalem, or Tel Aviv</span>."),
              style = "font-size: 18px; text-align: left;"),
            
            if(random_number == 1){
              p("The Artificial Intelligence (AI) model has already analyzed these images, predicted the city, and highlighted important areas that influenced its decision.",
                style = "font-size: 18px; text-align: left;")
            } else if(random_number == 0){
              p("The Artificial Intelligence (AI) model has already analyzed these images and predicted the city.",
                style = "font-size: 18px; text-align: left;")
            },
      
            div(style = "margin-top: 40px; ",
              div(style = "margin-left: 0px; margin-top: 10px; font-size: 20px",
                  if(random_number == 1){
                    HTML("<b>&#8594; Your task is to improve the performance of the AI by reviewing its predictions, highlighted areas and providing feedback.</b>")
                  } else if(random_number == 0){
                    HTML("<b>&#8594; Your task is to improve the performance of the AI by reviewing its predictions and providing feedback.</b>")
                  }
                )
            ),

            actionButton("next_page_step_1", "Continue", icon = icon("arrow-down"), class = "btn-primary", style = "margin-top: 40px; margin bottom: 60px;")
            
        ), 
        
        div(id = "intro2", style = "font-size: 18px;  text-align: left; margin: 0 auto; margin-top: 10px; margin bottom: 60px; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            strong("You will have three tasks for each image:", style = "text-align: left; margin-bottom: 40px; font-size: 18px;"),
        
            tags$ol(style = "list-style-type: none; padding-left: 2; margin-top: 20px;",
                    div(style = "text-align: left;",
                        tags$li(p(strong("1. Choose a City: "), "Look at the image and decide which city you think it shows. Use the AI’s prediction as a guide, but remember that it might be wrong."))
                    ),
                    div(style = "text-align: left;",
                        tags$li(p(strong("2. Mark Important Areas on the Image: "), "Mark the areas on the image where the AI should focus in the future.")),
                        
                        if(random_number == 1){
                          tags$ul(style = "margin-top: -10px;", 
                                  tags$li("Highlight areas where you agree with the AI’s suggestions."),
                                  tags$li("Add any areas you consider important but were not highlighted by the AI.")
                          )                        
                        }
                    ),
                    
                    div(style = "text-align: left; margin-top: 5px;",
                        tags$li(p(strong("3. Choose a Confidence Level: "), "Indicate how confident you are in your choice, from 'Very Unsure' to 'Very Sure.'"))
                    )
                    
            ),
            
            actionButton("next_page_step_2", "Continue",  icon = icon("arrow-down"), class = "btn-primary", style = "margin-top: 40px; margin bottom: 60px;")
            
        ),
        
        div(id = "intro3", style = "font-size: 18px; text-align: left; margin: 0 auto; margin-top: 10px; margin bottom: 60px; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            strong("Bonus Opportunity", style = "text-align: left; margin-bottom: 40px; font-size: 18px;"),
           
            p("Your feedback will help us improve the accuracy of our AI model. If you carefully identify the cities and precisely mark the relevant areas on the images, you can earn a ", strong("bonus payment of 1£"), " in addition to your fixed reward.",
              style = "font-size: 18px; text-align: left; margin-top: 10px;"),
            
            strong("Attention Checks", style = "font-size: 18px; text-align: left; margin-bottom: 40px; color: #FF0000; font-size: 18px;"),
            
            p("To ensure quality, your responses will be evaluated through attention checks.",
              style = "font-size: 18px; text-align: left; margin-top: 10px; color: #FF0000"
            ),
          
            p("Failure to pass these checks will result in no payment.",
              style = "font-size: 18px; font-weight: bold; text-align: left; margin-top: 10px; color: #FF0000"
            )
            ,
            
            div(style = "font-size: 18px; text-align: center; margin-top: 20px;",
                actionButton("next_page", "Continue to Marking Instructions", icon = icon("arrow-right"), class = "btn-primary btn-lg",
                             style = "background-color: #007bff; color: white; border: none; border-radius: 5px;")
            )
        )
      )
    } else if (current_page == 4){
      
      tagList(
        div(style = "font-size: 18px; text-align: center; margin: 0 auto; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            
          div(
            h2("Marking Instructions", style = "color: #003366; font-weight: bold; text-align: center; margin-bottom: -30px")
          ), 
          
          div(
            style = "display: flex; flex-direction: column; gap: 10px; width: 100%; margin: 0 auto;",
            div(
              class = "highlight-container",
              style = "background-color: #e0e0e0; border-radius: 8px; display: flex; padding: 10px; width: 100%; max-width: 1400px; margin-bottom: 2px;",  
              div(
                class = "flex-container", 
                style = "display: flex; gap: 20px; width: 100%; align-items: stretch;",
                div(
                  style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; padding: 15px; min-height: 10px;",  
                  div(
                    style = "display: flex; flex-direction: column; text-align: left; width: 100%;",
                    strong("How to Use the Marking Tool:"),
                    p("Watch the video to learn how to use the marking tool.")
                  )
                ),
                div(
                  style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; padding: 15px; min-height: 10px;",  
                  div(
                    style = "display: flex; flex-direction: column; text-align: left; width: 100%;",
                    strong("Now it's your turn!"),
                    p("Please mark the shapes as shown in the video. The result will be used as an attention check.")
                  )
                )
              )
            )
          )
          ,
            
            div(class = "decision-container",
                style = "background-color: #e0e0e0; border-radius: 8px; display: flex; padding: 10px; width: 100%; max-width: 1400px; margin-top: 2px;",  
                div(class = "flex-container", 
                    style = "display: flex; gap: 20px; width: 100%; align-items: stretch;",  
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 50%; padding: 15px; flex-direction: column;",  
                        div(style = "display: flex; flex-direction: column; width: 100%; height: 100%; gap: 25px;",  
                            div(style = "text-align: center;",
                                tags$img(src = "examples/gif_final.gif", width = "auto", height = "448px")
                            ),
                        ),
                    ),
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 50%; padding: 15px; flex-direction: column; align-items: center; position: relative;",  
                        div(style = paste("margin-top: 10px; display: flex; justify-content: center; align-items: center; width:", img_width_ueb, "px; height:", img_height_ueb, "px; padding: 0; margin: 0;"),
                            plotOutput("imagePlot_uebung", click = "image_click_uebung", 
                                       width = paste0(img_width_ueb, "px"), height = paste0(img_height_ueb, "px"))
                        ),
                        
                        div(style = "display: flex; gap: 10px; margin-top: 15px; justify-content: center; margin-bottom: 70px;",  
                            actionButton("delete_last_polygon_uebung", "Delete Last Shape", icon = icon("trash"), 
                                         class = "btn-secondary", style = "color: #8B0000; padding: 5px 7px; font-size: 18px;"),  
                            actionButton("delete_last_corner", "Delete Last Corner", icon = icon("trash"),
                                         class = "btn-secondary", style = "color: red; padding: 5px 7px; font-size: 18px;"),
                            actionButton("end_polygon_uebung", "Complete Shape", icon = icon("check"), 
                                         class = "btn-secondary", style = "color: green; padding: 5px 7px; font-size: 18px;")
                        ),
                        
                        div(style = "position: absolute; bottom: 15px; right: 15px; display: flex; justify-content: flex-end; align-items: flex-end;", 
                            actionButton("next_page", "Start Study", icon = icon("arrow-right"), 
                                         class = "btn-primary", style = "padding: 5px 7px; font-size: 18px;")  
                        )
                    ), 
                  )
                )
           )
        )
    } else if (current_page == 9) {
      coords(tibble(x = numeric(), y = numeric(), polygon_id = integer(), name = character()))
      polygon_id(1)
      if(random_number == 1){
        image_path <- "attentioncheck_1.png"
      } else if(random_number == 0){
        image_path <- "attentioncheck_0.jpg"
      }
      
      loaded_image <- image_read(image_path)
      
      img_info <- image_info(loaded_image)
      img_width <- img_info$width
      img_height <- img_info$height
      
      tagList(
        div(style = "font-size: 18px; text-align: center; margin: 0 auto; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            div(class = "highlight-container",
                style = "margin-top: 5px; background-color: #e0e0e0; border-radius: 8px; display: flex; padding: 10px; width: 100%; max-width: 1400px; margin-bottom: 10px;",  
                h4(style="font-size: 20px", "AI Decision"),
                div(class = "flex-container", 
                    style = "display: flex; gap: 20px; width: 100%; Your task is to improve the performance of the AI by reviewing its predictions and providing feedback.",
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 28%; padding: 15px; min-height: 15px;",  
                        div(style = "display: flex; text-align: left; width: 100%; margin-top: 10px",  
                            p("AI classification: ", 
                              span(style = "color: #800080; font-weight: bold;", "Hamburg"))
                        )
                    ),
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 72%; padding: 15px; min-height: 15px;",  
                        div(style = "display: flex; text-align: left; width: 100%;  margin-top: 10px",  
                            if(random_number == 1){
                              p("The ", span(style = "color: #800080; font-weight: bold;", "highlighted areas"), 
                              " shown below were highly relevant for the AI’s decision.")
                            } else if(random_number == 0){
                              p("The image is shown below.")
                            }
                        )
                    )
                )
            ),
            div(class = "decision-container",
                style = "font-size: 18px; background-color: #e0e0e0; border-radius: 8px; display: flex; padding: 10px; width: 100%; max-width: 1400px; margin-top: 10px;",  
                h4(style="font-size: 20px", "Your Decision"),
                div(class = "flex-container", 
                    style = "display: flex; gap: 20px; width: 100%; align-items: stretch;",  
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 28%; padding: 15px; flex-direction: column;",  
                        div(style = "display: flex; flex-direction: column; width: 100%; height: 100%; gap: 30px;  margin-top: 10px",  
                            p("This is an attention Check. Please ", strong(style = "color: #FFA500;", "select Berlin"), " below. If you select another city you will fail the attention check."),
                            div(class = "btn-group-container", style = "display: flex; flex-wrap: wrap; justify-content: center; gap: 10px; margin-top: 20px;",
                                actionButton("class_6_tel_aviv", label = "Tel Aviv", class = "btn", style = "width: 150px; text-align: center; font-size: 20px;"),
                                actionButton("class_6_jerusalem", label = "Jerusalem", class = "btn", style = "width: 150px; text-align: center;font-size: 20px;"),
                                actionButton("class_6_hamburg", label = "Hamburg", class = "btn", style = "width: 150px; text-align: center;font-size: 20px;"),
                                actionButton("class_6_berlin", label = "Berlin", class = "btn", style = "width: 150px; text-align: center;font-size: 20px;")
                            )
                        ),
                        div(
                          style = "display: flex; flex-direction: column; width: 100%; height: 100%; gap: 2px; margin-top: 2px; text-align: center; align-items: center;",
                          selectInput(
                            "confidence_6", 
                            label = "How confident are you in your decision?",
                            choices = c("", "Very unsure", "Unsure", "Neutral", "Sure", "Very sure"),
                            selected = ""
                          )
                        )
                    ),
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 72%; padding: 15px; flex-direction: column; align-items: center;",  
                        div(style = " margin-top: 10px; width: 100%; text-align: left; margin-bottom: 10px;",
                            if(random_number == 1){
                              p(span(style = "color: #FFA500; font-weight: bold;", "Mark the sign"), " that says 'Berlin'. This is an ", strong("attention check"), ". If you agree with the ", strong("AI's current focus"),  " , ", span(style = "color: #800080; font-weight: bold;", "highlighted in purple")  , ", confirm those areas by marking them as well.")
                            } else if(random_number == 0){
                              p(span(style = "color: #FFA500; font-weight: bold;", "Mark the sign"), " that says 'Berlin'. This is an ", strong("attention check"), ".")
                            }
                            
                        ),
                        div(style = paste("display: flex; justify-content: center; align-items: center; width:", img_width, "px; height:", img_height, "px; padding: 0; margin: 0;"),
                            plotOutput("imagePlot_6", click = "image_click_6", 
                                       width = paste0(img_width, "px"), height = paste0(img_height, "px"))
                        ),
                        div(style = "display: flex; gap: 10px; margin-top: 10px; justify-content: center; margin-bottom: 70px;",  
                            actionButton("delete_last_polygon_6", "Delete Last Shape", icon = icon("trash"), 
                                         class = "btn-secondary", style = "padding: 5px 7px; font-size: 18px;color: #8B0000;"),  
                            actionButton("delete_last_corner", "Delete Last Corner", icon = icon("trash"),
                                         class = "btn-secondary", style = "padding: 5px 7px; font-size: 18px; color: red;"),
                            actionButton("end_polygon_6", "Complete Shape", icon = icon("check"), 
                                         class = "btn-secondary", style = "padding: 5px 7px; font-size: 18px; color: green;"),  
                        ),
                        
                        div(style = "padding: 10px; position: absolute; bottom: 15px; right: 15px; display: flex; justify-content: flex-end; align-items: flex-end;", 
                            actionButton("next_page", "Next", icon = icon("arrow-right"), 
                                       class = "btn-primary", style = "padding: 5px 7px; font-size: 18px;")    
                        )
                    )
                )
            )
        )
      )
    } else if (current_page >= 5 && current_page <= 10 && current_page != 9) {
      coords(tibble(x = numeric(), y = numeric(), polygon_id = integer(), name = character()))
      polygon_id(1)  
      
      if (current_page == 10){
        i <- current_page - 5
      } else {
        i <- current_page - 4
      }
      
      class_number <- extract_class_from_filename(selected_images[i])
      image <- image_read(selected_images[i])
      
      img_info <- image_info(image)
      img_width <- img_info$width
      img_height <- img_info$height
      
      tagList(
        div(style = "font-size: 18px; text-align: center; margin: 0 auto; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            div(class = "highlight-container",
                style = "margin-top: 5px; background-color: #e0e0e0; border-radius: 8px; display: flex; padding: 10px; width: 100%; max-width: 1400px; margin-bottom: 10px;",
                h4(style="font-size: 20px", "AI Decision"),
                div(class = "flex-container", 
                    style = "font-size: 18px; display: flex; gap: 20px; width: 100%; align-items: stretch;",
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 28%; padding: 15px; min-height: 15px;",  
                        div(style = "display: flex; text-align: left; width: 100%; margin-top: 10px",  
                            p("AI classification: ", 
                              span(style = "color: #800080; font-weight: bold;", class_number))
                        )
                    ),
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 72%; padding: 15px; min-height: 15px;",  
                        div(style = "display: flex; text-align: left; width: 100%;  margin-top: 10px",  
                            if(random_number == 1){
                              p("The ", span(style = "color: #800080; font-weight: bold;", "highlighted areas"), 
                                " shown below were highly relevant for the AI’s decision.")
                            } else if(random_number == 0){
                              p("The image is shown below.")
                            }
                        )
                    )
                )
            ),
            div(class = "decision-container",
                style = "font-size: 18px; background-color: #e0e0e0; border-radius: 8px; display: flex; padding: 10px; width: 100%; max-width: 1400px; margin-top: 10px;",
                h4(style="font-size: 20px", "Your Decision"),
                div(class = "flex-container", 
                    style = "display: flex; gap: 20px; width: 100%; align-items: stretch;",  
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 28%; padding: 15px; flex-direction: column;",  
                        div(style = "display: flex; flex-direction: column; width: 100%; height: 100%; gap: 30px;  margin-top: 10px",  
                            p("Do you agree with the AI’s classification? Please ", strong(style = "color: #FFA500;", "select your choice"), " below."),
                            div(class = "btn-group-container", style = "display: flex; flex-wrap: wrap; justify-content: center; gap: 10px; margin-top: 20px;",
                                actionButton(inputId = paste0("class_", i, "_tel_aviv"), label = "Tel Aviv", class = "btn", style = "width: 150px; text-align: center; font-size: 20px;"),
                                actionButton(inputId = paste0("class_", i, "_jerusalem"), label = "Jerusalem", class = "btn", style = "width: 150px; text-align: center; font-size: 20px;"),
                                actionButton(inputId = paste0("class_", i, "_hamburg"), label = "Hamburg", class = "btn", style = "width: 150px; text-align: center; font-size: 20px;"),
                                actionButton(inputId = paste0("class_", i, "_berlin"), label = "Berlin", class = "btn", style = "width: 150px; text-align: center; font-size: 20px;")
                            )
                        ),
                        div(
                          style = "display: flex; flex-direction: column; width: 100%; height: 100%; gap: 2px; margin-top: 2px; text-align: center; align-items: center;",
                          selectInput(
                            inputId = paste0("confidence_", i), 
                            label = "How confident are you in your decision?",
                            choices = c("", "Very unsure", "Unsure", "Neutral", "Sure", "Very sure"),
                            selected = ""
                          )
                        ),
                        
                    ),
                    div(style = "background-color: #ffffff; border-radius: 8px; display: flex; flex: 1; flex-basis: 72%; padding: 15px; flex-direction: column; align-items: center;",  
                        div(style = "margin-top: 10px; width: 100%; text-align: left; margin-bottom: 10px;",
                            if(random_number == 1){
                              p(span(style = "color: #FFA500; font-weight: bold;", "Mark the areas"), "in this image where the ", strong("AI should focus"),  " its attention in future tasks. If you agree with the ", strong("AI's current focus"),  " , ", span(style = "color: #800080; font-weight: bold;", "highlighted in purple")  , ", confirm those areas by marking them as well.")

                            } else if(random_number == 0){
                              p(span(style = "color: #FFA500; font-weight: bold;", "Mark the areas"), "in this image where the ", strong("AI should focus"),  " its attention in future tasks.")
                            }
                        ),
                        div(style = paste("display: flex; justify-content: center; align-items: center; width:", img_width, "px; height:", img_height, "px; padding: 0; margin: 0;"),
                            plotOutput(paste0("imagePlot", i), click = paste0("image_click_", i),
                                       width = paste0(img_width, "px"), height = paste0(img_height, "px"))
                        ),
                        div(style = "display: flex; gap: 10px; margin-top: 10px; justify-content: center; margin-bottom: 70px;",  
                            actionButton(paste0("delete_last_polygon", i), "Delete Last Shape", icon = icon("trash"), 
                                         class = "btn-secondary", style = "padding: 5px 7px; font-size: 18px; color: #8B0000;"),  
                            actionButton("delete_last_corner", "Delete Last Corner", icon = icon("trash"),
                                         class = "btn-secondary", style = "padding: 5px 7px; font-size: 18px; color: red;"),
                            actionButton(paste0("end_polygon_", i), "Complete Shape", icon = icon("check"), 
                                         class = "btn-secondary", style = "padding: 5px 7px; font-size: 18px; color: green; ")
                        ),
                        div(style = "padding: 10px; position: absolute; bottom: 15px; right: 15px; display: flex; justify-content: flex-end; align-items: flex-end;", 
                            actionButton("next_page", "Next", icon = icon("arrow-right"), 
                                       class = "btn-primary", style = "padding: 5px 7px; font-size: 18px;")  
                        )
                    )
                    )
                )
            )
        )
    } else if (current_page == 11) {
      tagList(
        div(style = "font-size: 18px; text-align: center; margin: 0 auto; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            h3("Almost There! Answer the Final Two Questions to Finish!"),
            
            div(style = "font-size: 18px; margin-bottom: 20px;",
                p("In which of the following Cities have you ever ", strong("lived"), " ?"),
                checkboxGroupInput("q1", label = NULL, choices = c("Berlin", "Hamburg", "Tel Aviv", "Jerusalem", "None"), selected = character(0), inline = TRUE)
            ),
            
            div(style = "font-size: 18px; margin-bottom: 20px;",
                p("Which of the following Cities have you ever ", strong("visited"), " ?"),
                checkboxGroupInput("q2", label = NULL, choices = c("Berlin", "Hamburg", "Tel Aviv", "Jerusalem", "None"), selected = character(0), inline = TRUE)
            ),
            
            div(style = "text-align: center; margin-top: 20px;",
                actionButton("next_page", "Last Page", icon = icon("arrow-right"), class = "btn-primary btn-lg")
            )
        )
      )
    } else {
      tagList(
        div(style = "font-size: 18px; text-align: center; margin: 0 auto; max-width: 1400px; padding: 20px; background-color: #f4f6f9; border-radius: 10px; box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);",
            
            h3("🎉 Study Complete! Thank You for Your Contribution! 🎉", 
               style = "font-weight: bold; color: #4CAF50; margin-bottom: 20px;"),
            
            p("We appreciate your time and effort in participating. All marked images have been saved successfully.", 
              style = "font-size: 18px; color: #555; margin-bottom: 15px;"),
            
            p("Your responses will be reviewed shortly, and we’ll confirm your participation. Thank you for contributing to this research!", 
              style = "font-size: 18px; color: #555;"),
            
            p("Your Prolific Completion Code is: ", strong("------"), style = "font-size: 18px; color: #0000FF;"),
            p("You may now close this window and continue in Prolific!",  style = "font-size: 18px; color: #0000FF;"), 

        )
      )
    }
  })

  output$imagePlot_6 <- renderPlot({
    img_raster <- as.raster(loaded_image)
    par(bg = NA, mar = c(0, 0, 0, 0))
    plot(img_raster, xlab = "", ylab = "", bty = "n", asp = img_height / img_width)
    
    all_polygons <- coords() %>% filter(name == "polygon_6")
    
    for (poly_id in unique(all_polygons$polygon_id)) {
      polygon_coords <- all_polygons %>% filter(polygon_id == poly_id)
      if (nrow(polygon_coords) > 0) {
        is_complete <- polygon_coords$is_complete[1]
      } else {
        is_complete <- FALSE
      }      
      
      color <- if (!is.na(is_complete) && is_complete) {
        rgb(1, 0.4, 0, alpha = 0.7)
      } else {
        rgb(1, 0.65, 0, alpha = 0.5)
      }
      
      if (nrow(polygon_coords) >= 1) {
        points(polygon_coords$x, polygon_coords$y, col = color, pch = 15, cex = 1.5)
      }
      if (nrow(polygon_coords) >= 2) {
        lines(polygon_coords$x, polygon_coords$y, col = color, lwd = 2)
      }
      if (nrow(polygon_coords) > 2) {
        polygon(polygon_coords$x, polygon_coords$y, border = color, col = color)
      }
    }
  })
  
  output$imagePlot_uebung <- renderPlot({
    img_raster <- as.raster(loaded_image_ueb)
    par(bg = NA, mar = c(0, 0, 0, 0))
    plot(img_raster, xlab = "", ylab = "", bty = "n", asp = img_height_ueb / img_width_ueb)
    
    all_polygons <- coords() %>% filter(name == "polygon_uebung")
    
    for (poly_id in unique(all_polygons$polygon_id)) {
      polygon_coords <- all_polygons %>% filter(polygon_id == poly_id)
      if (nrow(polygon_coords) > 0) {
        is_complete <- polygon_coords$is_complete[1]
      } else {
        is_complete <- FALSE
      }      
      color <- if (!is.na(is_complete) && is_complete) {
        rgb(1, 0.4, 0, alpha = 0.7)
      } else {
        rgb(1, 0.65, 0, alpha = 0.5)
      }      
      if (nrow(polygon_coords) >= 1) {
        points(polygon_coords$x, polygon_coords$y, col = color, pch = 15, cex = 1.5)
      }
      if (nrow(polygon_coords) >= 2) {
        lines(polygon_coords$x, polygon_coords$y, col = color, lwd = 2)
      }
      if (nrow(polygon_coords) > 2) {
        polygon(polygon_coords$x, polygon_coords$y, border = color, col = color)
      }
    }
    
  })
  
  observeEvent(input$image_click_6, {
    current_coords <- coords()
    if (!"is_complete" %in% colnames(current_coords)) {
      current_coords <- current_coords %>% mutate(is_complete = FALSE)
      coords(current_coords)
    }
    
    polygon_id_val <- polygon_id()
    adjusted_x <- input$image_click_6$x
    adjusted_y <- input$image_click_6$y
    
    current_coords <- add_row(
      current_coords,
      x = adjusted_x,
      y = adjusted_y,
      polygon_id = polygon_id_val,
      name = "polygon_6",
      is_complete = FALSE
    )
    coords(current_coords)
  })
  
  observeEvent(input$image_click_uebung, {
    current_coords <- coords()
    if (!"is_complete" %in% colnames(current_coords)) {
      current_coords <- current_coords %>% mutate(is_complete = FALSE)
      coords(current_coords)
    }
    polygon_id_val <- polygon_id()
    
    adjusted_x <- input$image_click_uebung$x
    adjusted_y <- input$image_click_uebung$y
    
    current_coords <- add_row(
      current_coords,
      x = adjusted_x,
      y = adjusted_y,
      polygon_id = polygon_id_val,
      name = "polygon_uebung",
      is_complete = FALSE
    )
    coords(current_coords)
  })
  
  observeEvent(input$clear_6, {
    coords(coords() %>% filter(name != "polygon_6"))
  })
  
  observeEvent(input$clear_uebung, {
    coords(coords() %>% filter(name != "polygon_uebung"))
  })

  observeEvent(input$delete_last_polygon_6, {
    current_coords <- coords()
    max_polygon_id <- max(current_coords %>% filter(name == "polygon_6") %>% pull(polygon_id), na.rm = TRUE)
    
    updated_coords <- current_coords %>% filter(!(name == "polygon_6" & polygon_id == max_polygon_id))
    coords(updated_coords)
  })
  
  observeEvent(input$delete_last_polygon_uebung, {
    current_coords <- coords()
    max_polygon_id <- max(current_coords %>% filter(name == "polygon_uebung") %>% pull(polygon_id), na.rm = TRUE)
    
    updated_coords <- current_coords %>% filter(!(name == "polygon_uebung" & polygon_id == max_polygon_id))
    coords(updated_coords)
  })
  
  
  
  observeEvent(input$end_polygon_6, {
    current_coords <- coords()
    current_polygon_id <- polygon_id()
    
    current_coords <- current_coords %>%
      mutate(is_complete = if_else(polygon_id == current_polygon_id & name == "polygon_6", TRUE, is_complete))
    
    coords(current_coords)
    
    polygon_id(polygon_id() + 1)
  })

  observeEvent(input$end_polygon_uebung, {
    current_coords <- coords()
    current_polygon_id <- polygon_id()
    
    current_coords <- current_coords %>%
      mutate(is_complete = if_else(polygon_id == current_polygon_id & name == "polygon_uebung", TRUE, is_complete))
    
    coords(current_coords)
    
    polygon_id(polygon_id() + 1)
  })

  observeEvent(input$class_6_tel_aviv, { selected_city_6("Tel Aviv") })
  observeEvent(input$class_6_jerusalem, { selected_city_6("Jerusalem") })
  observeEvent(input$class_6_hamburg, { selected_city_6("Hamburg") })
  observeEvent(input$class_6_berlin, { selected_city_6("Berlin") })
  
  observeEvent(input$confidence_6, { confidence_level_6(input$confidence_6) })

  lapply(1:6, function(i) {
    observeEvent(input[[paste0("class_", i, "_tel_aviv")]], {
      city_list <- selected_city()
      city_list[i] <- "Tel Aviv"
      selected_city(city_list)
    })
    observeEvent(input[[paste0("class_", i, "_jerusalem")]], {
      city_list <- selected_city()
      city_list[i] <- "Jerusalem"
      selected_city(city_list)
    })
    observeEvent(input[[paste0("class_", i, "_hamburg")]], {
      city_list <- selected_city()
      city_list[i] <- "Hamburg"
      selected_city(city_list)
    })
    observeEvent(input[[paste0("class_", i, "_berlin")]], {
      city_list <- selected_city()
      city_list[i] <- "Berlin"
      selected_city(city_list)
    })

    lapply(1:6, function(i) {
      observeEvent(input[[paste0("class_", i, "_tel_aviv")]], {
        shinyjs::removeClass(selector = paste0("#class_", i, "_jerusalem"), class = "selected")
        shinyjs::removeClass(selector = paste0("#class_", i, "_hamburg"), class = "selected")
        shinyjs::removeClass(selector = paste0("#class_", i, "_berlin"), class = "selected")
        shinyjs::addClass(selector = paste0("#class_", i, "_tel_aviv"), class = "selected")
      })
      
      observeEvent(input[[paste0("class_", i, "_jerusalem")]], {
        shinyjs::removeClass(selector = paste0("#class_", i, "_tel_aviv"), class = "selected")
        shinyjs::removeClass(selector = paste0("#class_", i, "_hamburg"), class = "selected")
        shinyjs::removeClass(selector = paste0("#class_", i, "_berlin"), class = "selected")
        shinyjs::addClass(selector = paste0("#class_", i, "_jerusalem"), class = "selected")
      })
      
      observeEvent(input[[paste0("class_", i, "_hamburg")]], {
        shinyjs::removeClass(selector = paste0("#class_", i, "_tel_aviv"), class = "selected")
        shinyjs::removeClass(selector = paste0("#class_", i, "_jerusalem"), class = "selected")
        shinyjs::removeClass(selector = paste0("#class_", i, "_berlin"), class = "selected")
        shinyjs::addClass(selector = paste0("#class_", i, "_hamburg"), class = "selected")
      })
      
      observeEvent(input[[paste0("class_", i, "_berlin")]], {
        shinyjs::removeClass(selector = paste0("#class_", i, "_tel_aviv"), class = "selected")
        shinyjs::removeClass(selector = paste0("#class_", i, "_jerusalem"), class = "selected")
        shinyjs::removeClass(selector = paste0("#class_", i, "_hamburg"), class = "selected")
        shinyjs::addClass(selector = paste0("#class_", i, "_berlin"), class = "selected")
      })
    })
    
    lapply(1:6, function(i) {
      observeEvent(input[[paste0("confidence_", i)]], {
        confidence_list <- selected_confidence()
        confidence_list[i] <- input[[paste0("confidence_", i)]]
        selected_confidence(confidence_list)
      })
    })
    
    observeEvent(input[[paste0("image_click_", i)]], {
      current_coords <- coords()
      if (!"is_complete" %in% colnames(current_coords)) {
        current_coords <- current_coords %>% mutate(is_complete = FALSE)
        coords(current_coords)
      }
      
      polygon_id_val <- polygon_id()
      
      adjusted_x <- input[[paste0("image_click_", i)]]$x
      adjusted_y <- input[[paste0("image_click_", i)]]$y
      
      current_coords <- add_row(
        current_coords,
        x = adjusted_x,
        y = adjusted_y,
        polygon_id = polygon_id_val,
        name = paste("polygon", i),
        is_complete = FALSE
      )
      coords(current_coords)
    })

    output[[paste0("imagePlot", i)]] <- renderPlot({
      img <- image_read(selected_images[i])
      img_raster <- as.raster(img)
      
      img_info <- image_info(img)
      img_width <- img_info$width
      img_height <- img_info$height
      
      par(bg = NA, mar = c(0, 0, 0, 0))
      
      plot(img_raster, xlab = "", ylab = "", bty = "n", asp = img_height / img_width)
      
      all_polygons <- coords() %>% filter(name == paste("polygon", i))
      for (poly_id in unique(all_polygons$polygon_id)) {
        polygon_coords <- all_polygons %>% filter(polygon_id == poly_id)
        
        if (nrow(polygon_coords) > 0) {
          is_complete <- polygon_coords$is_complete[1]
        } else {
          is_complete <- FALSE
        }
        
        color <- if (!is.na(is_complete) && is_complete) {
          rgb(1, 0.4, 0, alpha = 0.7)
        } else {
          rgb(1, 0.65, 0, alpha = 0.5)
        }
        
        if (nrow(polygon_coords) >= 1) {
          points(polygon_coords$x, polygon_coords$y, col = color, pch = 15, cex = 1.5)
        }
        if (nrow(polygon_coords) >= 2) {
          lines(polygon_coords$x, polygon_coords$y, col = color, lwd = 2)
        }
        if (nrow(polygon_coords) > 2) {
          polygon(polygon_coords$x, polygon_coords$y, border = color, col = color)
        }
      }
      
    })

    observeEvent(input[[paste0("clear_", i)]], {
      coords(coords() %>% filter(name != paste("polygon", i)))
    })
    
    observeEvent(input[[paste0("delete_last_polygon", i)]], {
      current_coords <- coords()
      
      max_polygon_id <- max(current_coords %>% filter(name == paste("polygon", i)) %>% pull(polygon_id), na.rm = TRUE)
      
      updated_coords <- current_coords %>%
        filter(!(name == paste("polygon", i) & polygon_id == max_polygon_id))
      
      coords(updated_coords)
    })
    
    observeEvent(input[[paste0("end_polygon_", i)]], {
      current_coords <- coords()
      current_polygon_id <- polygon_id()
      
      current_coords <- current_coords %>%
        mutate(is_complete = if_else(polygon_id == current_polygon_id & name == paste("polygon", i), TRUE, is_complete))
      coords(current_coords)
      polygon_id(polygon_id() + 1)
    })
  })
  
  observeEvent(input$delete_last_corner, {
    current_page <- page()
    current_coords <- coords()
    current_polygon_id <- polygon_id()
    
    if (current_page == 9) {
      latest_polygon_points <- current_coords %>% filter(name == "polygon_6", polygon_id == current_polygon_id)
    } else {
      latest_polygon_points <- current_coords %>% filter(polygon_id == current_polygon_id)
    }
    
    if (nrow(latest_polygon_points) > 0) {
      last_point_index <- tail(which(current_coords$polygon_id == current_polygon_id), 1)
      
      updated_coords <- current_coords[-last_point_index, ]
      
      coords(NULL)
      Sys.sleep(0.1)
      
      coords(updated_coords)
    }
  })
  
  observeEvent(input$user_id_input, {
    user_id(input$user_id_input)
  })
  
  # Store responses to the questions
  observeEvent(input$q1, {
    q1_response(input$q1)
  })
  observeEvent(input$q2, {
    q2_response(input$q2)
  })

  observeEvent(input$next_page_step_1, {
    current_step <- step()
    step(current_step + 1)
    session$sendCustomMessage("showNextDiv", step())
  })
  
  observeEvent(input$next_page_step_2, {
    current_step <- step()
    step(current_step + 1)
    session$sendCustomMessage("showNextDiv", step())
  })
  
  observeEvent(input$next_page_step_3, {
    current_step <- step()
    step(current_step + 1)
    session$sendCustomMessage("showNextDiv", step())
  })
  
  
  observeEvent(input$next_page_step_1, {
    shinyjs::hide("next_page_step_1")
  })
  
  observeEvent(input$next_page_step_2, {
    shinyjs::hide("next_page_step_2")
  })
  
  observeEvent(input$next_page_step_3, {
    shinyjs::hide("next_page_step_3")
  })

  observeEvent(input$next_page, {
    current_page <- page()
    
    if (current_page == 9) {
      polygon_coords <- coords() %>% filter(name == paste("polygon_6"))
      annotation_missing <- nrow(polygon_coords) < 3  
      city_not_selected <- selected_city_6() == ""
      confidence_level_missing <- confidence_level_6() == ""
      
      if (annotation_missing && city_not_selected) {
        showModal(modalDialog(
          title = "Please choose a city and markt the image!",
          "Make sure to select a city and mark the image before proceeding.",
          easyClose = TRUE
        ))
      } else if (annotation_missing) {
        showModal(modalDialog(
          title = "Please mark the image!",
          "Make sure to mark the image before proceeding.",
          easyClose = TRUE
        ))
      } else if (confidence_level_missing) {
        showModal(modalDialog(
          title = "Please choose a confidence level!",
          "Make sure to select a confidence level before proceeding.",
          easyClose = TRUE
        ))
      } else if (city_not_selected) {
        showModal(modalDialog(
          title = "Please choose a city!",
          "Make sure to select a city before proceeding.",
          easyClose = TRUE
        ))
      } else {
        if (selected_city_6() != "Berlin") {
          fail_text_path <- tempfile(fileext = ".txt")
          writeLines(paste("User ID:", user_id(), "\nStatus: Failed Attention Check"), fail_text_path)
          
          save_to_nextcloud(fail_text_path, fail_folder, paste0(save_name, user_id(), ".txt"), username, password)
        }
        
        selected_class <- selected_city_6()
        confidence_level <- confidence_level_6()
        input_filename <- "test"
        
        showModal(modalDialog(
          title = "Saving, this might take a moment...",
          progressBar(id = "save_progress", value = 0, display_pct = TRUE),
          footer = NULL,
          easyClose = FALSE
        ))
        
        polygon_coords <- coords() %>% filter(name == "polygon_6")
        
        for (progress in seq(0, 100, by = 20)) {
          Sys.sleep(0.2)
          updateProgressBar(session, id = "save_progress", value = progress)
        }
        
        if(random_number == 1){
          img <- image_read("attentioncheck_1")
        } else if(random_number == 0){
          img <- image_read("attentioncheck_0")
        }
        img_height <- image_info(img)$height
        save_coords <- polygon_coords %>% mutate(y = img_height - y)
        
        csv_temp_path <- tempfile(fileext = ".csv")
        write.csv(save_coords, csv_temp_path, row.names = FALSE)
        save_to_nextcloud(csv_temp_path, csv_attention_cloud_folder, paste0(save_name, user_id(), "_", input_filename, "_", selected_class, "_", confidence_level, ".csv"), username, password)
        
        img <- image_draw(img)
        for (poly_id in unique(save_coords$polygon_id)) {
          poly_coords <- save_coords %>% filter(polygon_id == poly_id)
          polygon(poly_coords$x, poly_coords$y, border = "orange", col = rgb(1, 0.65, 0, alpha = 0.5))
        }
        dev.off()
        
        img_temp_path <- tempfile(fileext = ".png")
        image_write(img, path = img_temp_path, format = "png")
        save_to_nextcloud(img_temp_path, img_attention_cloud_folder, paste0(save_name , user_id(), "_", input_filename, "_", selected_class, "_", confidence_level, ".png"), username, password)
        
        removeModal()
        page(current_page + 1)
        
        session$sendCustomMessage("scrollTop", list())
      }
    }
    else if (current_page == 4) {
      input_filename <- "uebung"
      
      polygon_coords <- coords() %>% filter(name == "polygon_uebung")
      
      img <- image_read("www/anno4.png")
      img_height <- image_info(img)$height
      save_coords <- polygon_coords %>% mutate(y = img_height - y)
      
      annotation_missing <- nrow(polygon_coords) < 3  
      
      if (annotation_missing) {
        showModal(modalDialog(
          title = "Please mark the image!",
          "Make sure to mark the image before proceeding.",
          easyClose = TRUE
        ))
        return()
      }
      
      img <- image_draw(img)
      for (poly_id in unique(save_coords$polygon_id)) {
        poly_coords <- save_coords %>% filter(polygon_id == poly_id)
        polygon(poly_coords$x, poly_coords$y, border = "orange", col = rgb(1, 0.65, 0, alpha = 0.5))
      }
      dev.off()
      
      showModal(modalDialog(
        title = "Saving, this might take a moment...",
        progressBar(id = "save_progress", value = 0, display_pct = TRUE),
        footer = NULL,
        easyClose = FALSE
      ))
      
      for (progress in seq(0, 100, by = 20)) {
        Sys.sleep(0.2)
        updateProgressBar(session, id = "save_progress", value = progress)
      }
      
      csv_temp_path <- tempfile(fileext = ".csv")
      write.csv(save_coords, csv_temp_path, row.names = FALSE)
      save_to_nextcloud(csv_temp_path, csv_uebung_cloud_folder, paste0(save_name, user_id(), "_", input_filename, ".csv"), username, password)

      img_temp_path <- tempfile(fileext = ".png")
      image_write(img, path = img_temp_path, format = "png")
      save_to_nextcloud(img_temp_path, img_uebung_cloud_folder, paste0(save_name, user_id(), "_", input_filename, ".png"), username, password)
      
      removeModal()
      
      
      page(current_page + 1)
      
      session$sendCustomMessage("scrollTop", list())
      
    } else if (current_page >= 5 && current_page <= 10 && current_page != 9) {
      
      if (current_page == 10){
        i <- current_page - 5
      } else {
        i <- current_page - 4
      }
      
      selected_class <- selected_city()[i]
      confidence_level <- selected_confidence()[i]
      
      input_filename <- tools::file_path_sans_ext(basename(selected_images[i]))
      class_AI <- extract_class_from_filename(selected_images[i])
      
      polygon_coords <- coords() %>% filter(name == paste("polygon", i))
      annotation_missing <- nrow(polygon_coords) < 3  
      city_not_selected <- selected_class == ""
      confidence_level_missing <- confidence_level == ""
      
      if (annotation_missing && city_not_selected) {
        showModal(modalDialog(
          title = "Please choose a city and mark the image!",
          "Make sure to select a city and mark the image before proceeding.",
          easyClose = TRUE
        ))
      } else if (annotation_missing) {
        showModal(modalDialog(
          title = "Please mark the image!",
          "Make sure to mark the image before proceeding.",
          easyClose = TRUE
        ))
      } else if (confidence_level_missing) {
        showModal(modalDialog(
          title = "Please choose a confidence level!",
          "Make sure to select a confidence level before proceeding.",
          easyClose = TRUE
        ))
      } else if (city_not_selected) {
        showModal(modalDialog(
          title = "Please choose a city!",
          "Make sure to select a city before proceeding.",
          easyClose = TRUE
        ))
      } else {
        showModal(modalDialog(
          title = "Saving, this might take a moment...",
          progressBar(id = "save_progress", value = 0, display_pct = TRUE),
          footer = NULL,
          easyClose = FALSE
        ))
        
        for (progress in seq(0, 100, by = 20)) {
          Sys.sleep(0.2)
          updateProgressBar(session, id = "save_progress", value = progress)
        }
        
        img <- image_read(selected_images[i])
        img_height <- image_info(img)$height
        save_coords <- polygon_coords %>% mutate(y = img_height - y)
        
        csv_temp_path <- tempfile(fileext = ".csv")
        write.csv(save_coords, csv_temp_path, row.names = FALSE)
        save_to_nextcloud(csv_temp_path, csv_cloud_folder, paste0(save_name, user_id(), "_", input_filename, "_", selected_class,  "_",  confidence_level, ".csv"), username, password)
        
        img <- image_draw(img)
        for (poly_id in unique(save_coords$polygon_id)) {
          poly_coords <- save_coords %>% filter(polygon_id == poly_id)
          polygon(poly_coords$x, poly_coords$y, border = "orange", col = rgb(1, 0.65, 0, alpha = 0.5))
        }
        dev.off()
        
        img_temp_path <- tempfile(fileext = ".png")
        image_write(img, path = img_temp_path, format = "png")
        save_to_nextcloud(img_temp_path, img_cloud_folder, paste0(save_name, user_id(), "_", input_filename, "_", selected_class, "_",  confidence_level, ".png"), username, password)
        
        removeModal()
        
        page(current_page + 1)
      }
      
      session$sendCustomMessage("scrollTop", list())
      
    } else if  (page() == 1) {
      if (input$user_id_input == "") {
        showModal(modalDialog(
          title = "User ID Required",
          "Please enter your User ID to proceed.",
          easyClose = TRUE
        ))
      } else {
        user_id(input$user_id_input)
        page(2)
      }
      
      session$sendCustomMessage("scrollTop", list())
      
    } else if (current_page == 2) {
      if (is.null(input$consent_checkbox) || !input$consent_checkbox) {
        showModal(modalDialog(
          title = "Consent Required",
          "You must check the consent box to proceed.",
          easyClose = TRUE
        ))
        return()
      } else {
        page(current_page + 1)
      }
      
      session$sendCustomMessage("scrollTop", list())
      
    } else if (current_page == 11) {
      
      counter <- counter + 5
      counter_temp_path <- tempfile(fileext = ".txt")
      write(counter, file = counter_temp_path)
      save_to_nextcloud(counter_temp_path, count_folder, "counter.txt", username, password)
      
      if (is.null(input$q1) || length(input$q1) == 0 ||
          is.null(input$q2) || length(input$q2) == 0) {
        print("Both questions not answered")
        showModal(modalDialog(
          title = "Please answer both questions",
          "Make sure to select at least one option for both questions before proceeding.",
          easyClose = TRUE
        ))
      } else {
        q1_responses <- paste(input$q1, collapse = ", ")
        q2_responses <- paste(input$q2, collapse = ", ")
        
        response_data <- tibble(
          user_id = user_id(),
          q1_responses = q1_responses,
          q2_responses = q2_responses
        )
        
        csv_temp_path <- tempfile(fileext = ".csv")
        write_csv(response_data, csv_temp_path)
        
        save_to_nextcloud(
          csv_temp_path, 
          question_folder, 
          paste0(save_name, user_id(), "_questions.csv"), 
          username, 
          password
        )
        
        page(12)
        session$sendCustomMessage("scrollTop", list())
        
      }
    } else {
      page(current_page + 1)
      session$sendCustomMessage("scrollTop", list())
      
    }
  })
  
  observeEvent(input$close_app, {
    session$sendCustomMessage(type = "jsCode", list(code = "closeWindow()"))
  })
  
  observeEvent(input$next_page, {
    current_page <- page()
    new_page <- current_page + 0
    page(new_page)
    
    updateTabsetPanel(session, "main_tab", selected = paste0("tab_", new_page))
  })
  
  user_id_value <- NULL
  
  observe({
    user_id_value <<- user_id()
  })
  
  observeEvent(input$time_spent, {
    new_entry <- data.frame(Tab = input$time_spent$tab, Time = input$time_spent$time)
    time_data$log <- rbind(time_data$log, new_entry)
    print(time_data$log)
  })
  
  session$onSessionEnded(function() {
    final_log <- isolate(time_data$log)
    
    if (nrow(final_log) > 0) {
      file_name <- paste0("time_spent_log_", Sys.Date(), ".csv")
      
      temp_file <- tempfile(fileext = ".csv")
      write.csv(final_log, file = temp_file, row.names = FALSE)
      
      save_to_nextcloud(temp_file, time_cloud_folder, paste0(save_name, user_id_value, ".csv"), username, password)
      
      unlink(temp_file)
    } else {
      message("No data to save in time_data$log.")
    }
  })
  
  
}
