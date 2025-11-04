
################################################################################
# Created by: Kyle Maher
# Class: STAT 442
# Description: Runs a shiny app on crash data that allows users to select
#   variables and shows a collapsible tree of how those variables impact
#   survivability.
# App Link: https://kylemaher.shinyapps.io/KyleMaher_Assignment10/
################################################################################

# To add?

# Was Driver?
# Road Condition
# State & County

library(shiny)
library(shinyWidgets)
library(tidyverse)
library(collapsibleTree)
library(sortable)

# Temp
# setwd("[1] Classes/STAT 442/Shiny/Assignment 10")

df <- readRDS("data/joined_years.rds")

tree_df <- df %>%
  select(
    "Date" = DATE,
    "Death_Type" = DOANAME,
    "Injury_Type" = INJ_SEVNAME,
    "Seatbelt_Use" = REST_USENAME,
    "Ejection_Type" = EJECTIONNAME,
    "Seat_Position" = SEAT_POSNAME,
    "Collision_Type" = MAN_COLLNAME,
    "Alcohol_Use" = DRINKINGNAME,
    "Drug_Use" = DRUGSNAME
  ) %>%
  mutate(
    Death_Type = recode(Death_Type,
      "Not Applicable" = NA_character_,
      "Unknown" = NA_character_,
    ),
    Fatality_Type = recode(Injury_Type,
      "Fatal Injury (K)" = "Died",
      "No Apparent Injury (O)" = "Survived",
      "Suspected Minor Injury (B)" = "Survived",
      "Suspected Serious Injury (A)" = "Survived",
      "Possible Injury (C)" = "Survived",
      "Unknown/Not Reported" = NA_character_,
      "Injured, Severity Unknown" = "Survived",
      "Died Prior to Crash*" = NA_character_,
      "Died Prior to Crash" = NA_character_
    ),
    Injury_Type = recode(Injury_Type,
      "Fatal Injury (K)" = "Fatal Injury",
      "No Apparent Injury (O)" = "No Injury",
      "Suspected Minor Injury (B)" = "Minor Injury",
      "Suspected Serious Injury (A)" = "Serious Injury",
      "Possible Injury (C)" = "Possible Injury",
      "Unknown/Not Reported" = NA_character_,
      "Injured, Severity Unknown" = "Injured - Unknown Severity",
      "Died Prior to Crash*" = NA_character_,
      "Died Prior to Crash" = NA_character_
    ),
    Seatbelt_Use = recode(Seatbelt_Use,
      "Shoulder and Lap Belt Used" = "Used Seatbelt",
      "None Used/Not Applicable" = "Seatbelt Not Used",
      "Not a Motor Vehicle Occupant" = NA_character_,
      "Reported as Unknown" = NA_character_,
      "Not Reported" = NA_character_,
      "Child Restraint System - Forward Facing" = "Used Seatbelt",
      "Child Restraint Type Unknown" = "Used Seatbelt",
      "Restraint Used - Type Unknown" = "Used Seatbelt",
      "Lap Belt Only Used" = "Lab Belt Only",
      "Shoulder Belt Only Used" = "Sholder Belt Only",
      "Child Restraint System - Rear Facing" = "Used Seatbelt",
      "Booster Seat" = "Used Seatbelt",
      "Other" = "Used Seatbelt",
      "Racing-Style Harness Used" = "Used Seatbelt"
    ),
    Ejection_Type = recode(Ejection_Type,
      "Ejected - Unknown Degree" = "Ejected",
      "Not Applicable" = "Not Ejected",
      "Not Ejected" = "Not Ejected",
      "Not Reported" = NA_character_,
      "Partially Ejected" = "Ejected",
      "Reported as Unknown if Ejected" = NA_character_,
      "Totally Ejected" = "Ejected"
    ),
    Seat_Position = recode(Seat_Position,
      "Front Seat, Left Side" = "Front Left",
      "Front Seat, Right Side" = "Front Right",
      "Second Seat, Right Side" = "Back Right",
      "Second Seat, Left Side" = "Back Left",
      "Second Seat, Middle" = "Back Middle",
      "Reported as Unknown" = NA_character_,
      "Other Passenger in enclosed passenger or cargo area" = "Other",
      "Not Reported" = NA_character_,
      "Third Seat, Right Side" = "Other",
      "Third Seat, Left Side" = "Other",
      "Front Seat, Middle" = "Other",
      "Second Seat, Unknown" = "Other",
      "Sleeper Section of Cab (Truck)" = "Other",
      "Third Seat, Middle" = "Other",
      "Other Passenger in unenclosed passenger or cargo area" = "Other",
      "Riding on Exterior of Vehicle" = "Other",
      "Second Seat, Other" = "Other",
      "Front Seat, Unknown" = "Other",
      "Trailing Unit" = "Other",
      "Third Seat, Unknown" = "Other",
      "Other Passenger in passenger or cargo area, unknown whether or not enclosed" = "Other",
      "Front Seat, Other" = "Other",
      "Fourth Seat, Right Side" = "Other",
      "Third Seat, Other" = "Other",
      "Fourth Seat, Left Side" = "Other",
      "Fourth Seat, Middle" = "Other",
      "Fourth Seat, Unknown" = "Other",
      "Appended to a Motor Vehicle for Motion" = "Other",
      "Fourth Seat, Other" = "Other"
    ),
    Collision_Type = recode(Collision_Type,
      "The First Harmful Event was Not a Collision with a Motor Vehicle in Transport" = "Not Vehicle to Vehicle",
      "Angle" = "Angle",
      "Front-to-Front" = "Front-to-Front",
      "Front-to-Rear" = "Front-to-Rear",
      "Sideswipe - Same Direction" = "Sideswipe - Same Direction",
      "Sideswipe - Opposite Direction" = "Sideswipe - Opposite Direction",
      "Other" = "Other",
      "Not Reported" = NA_character_,
      "Reported as Unknown" = NA_character_,
      "Rear-to-Side" = "Rear-to-Side",
      "Rear-to-Rear" = "Rear-to-Rear"
    ),
    Alcohol_Use = recode(Alcohol_Use,
      "No (Alcohol Not Involved)" = "Alcohol Not Involved",
      "Not Reported" = "Unknown",
      "Yes (Alcohol Involved)" = "Alcohol Involved",
      "Reported as Unknown" = "Unknown"
    ),
    Drug_Use = recode(Drug_Use,
      "Not Reported" = "Unknown",
      "No (drugs not involved" = "Drugs Not Involved",
      "Reported as Unknown" = "Unknown",
      "Yes (drugs involved)" = "Drugs Involved"
    )
  ) %>%
  mutate(
    Seat_Position = factor(
      Seat_Position,
      levels = c("Front Left", "Front Right", "Back Left", "Back Middle", "Back Right", "Other")
    )
  ) %>%
  filter(!is.na(Fatality_Type), !is.na(Date))

tree_var_choices <- c(
  "Seatbelt_Use",
  "Ejection_Type",
  "Seat_Position",
  "Collision_Type",
  "Alcohol_Use",
  "Drug_Use",

  "Injury_Type"
)

tree_df %>%
  count(Drug_Use) %>%
  arrange(desc(n)) %>%
  print(n = 50)

# UI
ui <- navbarPage(
  "Automotive Vehicle Crashes Resulting in Fatalities",

  # PAGE 1 Fatailty Tree

  tabPanel(
    "Fatality Tree",
    sidebarLayout(
      sidebarPanel(
        # Ask for Years
        sliderInput(
          inputId = "date_range",
          label = "Select Date Range",
          min = min(tree_df$Date),
          max = max(tree_df$Date),
          value = c(min(tree_df$Date), max(tree_df$Date))
        ),

        # Ask for Tree Variables
        selectInput(
          inputId = "tree_vars",
          label = "Choose Variables:",
          choices = tree_var_choices,
          multiple = TRUE
        ),
      ),
      # For ordering Tree Variables (see server)
      uiOutput("tree_ranked_list_ui")
    ),
    mainPanel(
      collapsibleTreeOutput("tree", height = "600px", width = "110%")
    )
  )
)

# SERVER
server <- function(input, output) {

  # Create ranked list for ordering Tree Variables
  output$tree_ranked_list_ui <- renderUI({
    req(input$tree_vars)
    rank_list(
      labels = input$tree_vars,
      input_id = "ordered_tree_vars"
    )
  })

  output$tree <- renderCollapsibleTree({
    req(input$ordered_tree_vars)

    # Summarize counts dynamically
    tree_summary_df <- tree_df %>%
      filter(Date >= input$date_range[1], Date <= input$date_range[2]) %>%
      filter(across(all_of(input$ordered_tree_vars), ~ !is.na(.x))) %>%
      count(across(all_of(input$ordered_tree_vars)), Fatality_Type) %>%
      rename(Count = n) %>%  # <-- rename n to Count
      group_by(across(all_of(input$ordered_tree_vars))) %>%
      mutate(
        Percent = Count / sum(Count) * 100,
        Fatality_Label = paste0(Fatality_Type, "\n", Count, " (", sprintf("%.1f%%", Percent), ")")
      )

    hierarchy_cols <- c(input$ordered_tree_vars, "Fatality_Label")

    collapsibleTree(
      tree_summary_df,
      hierarchy = hierarchy_cols,
      root = "Individuals",
      attribute = "Count",   # <-- use Count here
      fill = "lightblue",
      tooltip = TRUE
    )
  })
}

# Run App
shinyApp(ui, server)
