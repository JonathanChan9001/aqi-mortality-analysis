######################################################################################
# Author: Jonathan Chan Jia Hao
# Student ID: 30146631
# Date: 08 June 2025
# Project Title: Assessing the Impact of Air Quality on Mortality Rates in ACT and NSW
######################################################################################

##### Required Libraries #####
# All libraries below should run without issue in most standard R environments.
# However, first-time users may need to manually install the following:
# - shinyWidgets
# - plotly
##############################

# Required libraries
library(shiny)
library(leaflet)
library(ggplot2)
library(dplyr)
library(readr)
library(tidyr)
library(lubridate)
library(shinyWidgets)
library(plotly)

# Load datasets with error handling
tryCatch({
  act <- read_csv("ACT_AQ_Cleaned.csv")
  nsw <- read_csv("NSW_AQ_Cleaned.csv")
}, error = function(e) {
  stop("Error loading CSV files. Please check file paths.")
})

# Data preparation
act$State <- "ACT"
nsw$State <- "NSW"

# Convert dates with error handling
act <- act %>% mutate(Date = dmy(Date))
nsw <- nsw %>% mutate(Date = dmy(Date))

# Combine data and handle all years available
combined <- bind_rows(act, nsw) %>%
  filter(!is.na(Date)) %>%
  filter(year(Date) >= 2015)  # Use all available years

# Add date features
combined <- combined %>%
  mutate(
    Month = month(Date, label = TRUE, abbr = FALSE),
    MonthNum = month(Date),
    Year = year(Date),
    Season = case_when(
      Month %in% c("December", "January", "February") ~ "Summer",
      Month %in% c("March", "April", "May") ~ "Autumn", 
      Month %in% c("June", "July", "August") ~ "Winter",
      Month %in% c("September", "October", "November") ~ "Spring"
    )
  )

# Coordinates for regions
region_coords <- data.frame(
  Name = c("Civic", "Monash", "Florey", 
           "Newcastle", "Liverpool", "Prospect", "Wyong", "Tamworth", "Goulburn", 
           "Wollongong", "Bargo", "ParramattaNorth", "Alexandria"),
  Lat = c(-35.281, -35.415, -35.215,
          -32.928, -33.918, -33.800, -33.282, -31.092, -34.754,
          -34.4278, -34.289, -33.801, -33.906),
  Lon = c(149.128, 149.091, 149.045,
          151.781, 150.927, 150.935, 151.429, 150.931, 149.720,
          150.893, 150.584, 151.003, 151.200)
)

combined <- left_join(combined, region_coords, by = "Name")

# Check original column names and rename safely
if("PM2.5_Daily_Average" %in% names(combined)) {
  combined <- combined %>% rename("PM2.5 Daily Average" = PM2.5_Daily_Average)
}
if("PM10_Daily_Average" %in% names(combined)) {
  combined <- combined %>% rename("PM10 Daily Average" = PM10_Daily_Average)
}

# UI with dark gradient theme
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
        body {
          background: linear-gradient(135deg, #2d2d2d 0%, #1a1a1a 50%, #0d0d0d 100%);
          color: #ffffff;
          font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif;
          min-height: 100vh;
        }
        
        .container-fluid {
          background: rgba(45, 45, 45, 0.3);
          backdrop-filter: blur(10px);
          border-radius: 15px;
          padding: 20px;
          margin: 10px;
          border: 1px solid rgba(255, 255, 255, 0.1);
        }
        
        .title-panel {
          background: linear-gradient(45deg, #ff6b35, #f7931e, #9b59b6, #3498db);
          -webkit-background-clip: text;
          -webkit-text-fill-color: transparent;
          background-clip: text;
          font-size: 2.5rem;
          font-weight: bold;
          text-align: center;
          margin-bottom: 30px;
          letter-spacing: 2px;
        }
        
        .well {
          background: rgba(255, 255, 255, 0.05);
          border: 1px solid rgba(255, 255, 255, 0.1);
          border-radius: 12px;
          backdrop-filter: blur(5px);
        }
        
        .form-control, .selectize-input {
          background: rgba(255, 255, 255, 0.1) !important;
          border: 1px solid rgba(255, 255, 255, 0.2) !important;
          color: #ffffff !important;
          border-radius: 8px !important;
        }
        
        .form-control:focus, .selectize-input.focus {
          background: rgba(255, 255, 255, 0.15) !important;
          border-color: #ff6b35 !important;
          box-shadow: 0 0 0 0.2rem rgba(255, 107, 53, 0.25) !important;
        }
        
        .plot-container {
          background: rgba(255, 255, 255, 0.05);
          border-radius: 12px;
          padding: 15px;
          margin: 10px 0;
          border: 1px solid rgba(255, 255, 255, 0.1);
          backdrop-filter: blur(5px);
        }
        
        label {
          color: #ffffff;
          font-weight: 500;
          margin-bottom: 8px;
        }
        
        .nav-tabs > li > a {
          background: rgba(255, 255, 255, 0.1);
          border: 1px solid rgba(255, 255, 255, 0.2);
          color: #ffffff;
        }
        
        .nav-tabs > li.active > a {
          background: linear-gradient(45deg, #ff6b35, #f7931e);
          border-color: #ff6b35;
          color: #ffffff;
        }
        
        /* Custom styling for seasonal controls */
        .seasonal-control {
          background: rgba(255, 255, 255, 0.05);
          border-radius: 12px;
          padding: 15px;
          margin-bottom: 20px;
          border: 1px solid rgba(255, 255, 255, 0.1);
        }
        
        /* Button styling */
        .btn-sm {
          font-size: 11px;
          padding: 5px 10px;
          border-radius: 6px;
          transition: all 0.3s ease;
        }
        
        .btn-sm:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 8px rgba(0,0,0,0.3);
        }
        
        /* Enhanced play button styling */
        .shiny-input-container .btn-group .btn {
          font-size: 16px !important;
          padding: 10px 15px !important;
          background: linear-gradient(45deg, #ff6b35, #f7931e) !important;
          border: 2px solid #ff6b35 !important;
          color: #ffffff !important;
          border-radius: 8px !important;
          font-weight: bold !important;
          box-shadow: 0 4px 8px rgba(255, 107, 53, 0.3) !important;
          transition: all 0.3s ease !important;
        }
        
        .shiny-input-container .btn-group .btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 6px 12px rgba(255, 107, 53, 0.4) !important;
          background: linear-gradient(45deg, #f7931e, #ff6b35) !important;
        }
        
        /* Map title styling */
        .map-title {
          color: #ffffff !important;
          font-size: 1.8rem;
          font-weight: bold;
          text-align: center;
          margin-bottom: 20px;
          letter-spacing: 1px;
        }
        
        /* Re-center button styling */
        .recenter-btn {
          background: linear-gradient(45deg, #3498db, #9b59b6) !important;
          border: none !important;
          color: white !important;
          padding: 8px 16px !important;
          border-radius: 8px !important;
          font-weight: 500 !important;
          transition: all 0.3s ease !important;
          margin-top: 10px !important;
          width: 100% !important;
        }
        
        .recenter-btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 4px 8px rgba(52, 152, 219, 0.3) !important;
          background: linear-gradient(45deg, #9b59b6, #3498db) !important;
        }
        
        /* Description box styling */
        .description-box {
          background: linear-gradient(135deg, rgba(255, 107, 53, 0.1), rgba(247, 147, 30, 0.1));
          border: 1px solid rgba(255, 107, 53, 0.3);
          border-radius: 12px;
          padding: 30px;
          margin: 25px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
          min-height: auto;
        }
        
        .description-title {
          color: #ff6b35;
          font-size: 2.7rem;
          font-weight: bold;
          margin-bottom: 20px;
          text-align: center;
          line-height: 1.2;
        }
        
        .description-text {
          color: #ffffff;
          font-size: 1.9rem;
          line-height: 1.8;
          text-align: justify;
          margin-bottom: 0;
          letter-spacing: 0.5px;
        }
        
        .analysis-box {
          background: linear-gradient(135deg, rgba(52, 152, 219, 0.1), rgba(155, 89, 182, 0.1));
          border: 1px solid rgba(52, 152, 219, 0.3);
          border-radius: 12px;
          padding: 28px;
          margin: 20px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.15);
          min-height: auto;
          height: auto;
        }
        
        .analysis-title {
          color: #3498db;
          font-size: 2.1rem;
          font-weight: bold;
          margin-bottom: 18px;
          display: flex;
          align-items: center;
          line-height: 1.3;
        }
        
        .analysis-text {
          color: #e8e8e8;
          font-size: 1.8rem;
          line-height: 1.7;
          margin-bottom: 0;
          letter-spacing: 0.3px;
        }
        
        .nav-tabs > li > a {
          background: rgba(255, 255, 255, 0.1);
          border: 1px solid rgba(255, 255, 255, 0.2);
          color: #ffffff;
        }
        
        .nav-tabs > li.active > a {
          background: linear-gradient(45deg, #ff6b35, #f7931e);
          border-color: #ff6b35;
          color: #ffffff;
        }
        
        /* Custom styling for seasonal controls */
        .seasonal-control {
          background: rgba(255, 255, 255, 0.05);
          border-radius: 12px;
          padding: 15px;
          margin-bottom: 20px;
          border: 1px solid rgba(255, 255, 255, 0.1);
        }
        
        /* Button styling */
        .btn-sm {
          font-size: 11px;
          padding: 5px 10px;
          border-radius: 6px;
          transition: all 0.3s ease;
        }
        
        .btn-sm:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 8px rgba(0,0,0,0.3);
        }
        
        /* Enhanced play button styling */
        .shiny-input-container .btn-group .btn {
          font-size: 16px !important;
          padding: 10px 15px !important;
          background: linear-gradient(45deg, #ff6b35, #f7931e) !important;
          border: 2px solid #ff6b35 !important;
          color: #ffffff !important;
          border-radius: 8px !important;
          font-weight: bold !important;
          box-shadow: 0 4px 8px rgba(255, 107, 53, 0.3) !important;
          transition: all 0.3s ease !important;
        }
        
        .shiny-input-container .btn-group .btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 6px 12px rgba(255, 107, 53, 0.4) !important;
          background: linear-gradient(45deg, #f7931e, #ff6b35) !important;
        }
        
        /* Map title styling */
        .map-title {
          color: #ffffff !important;
          font-size: 1.8rem;
          font-weight: bold;
          text-align: center;
          margin-bottom: 20px;
          letter-spacing: 1px;
        }
        
        /* Re-center button styling */
        .recenter-btn {
          background: linear-gradient(45deg, #3498db, #9b59b6) !important;
          border: none !important;
          color: white !important;
          padding: 8px 16px !important;
          border-radius: 8px !important;
          font-weight: 500 !important;
          transition: all 0.3s ease !important;
          margin-top: 10px !important;
          width: 100% !important;
        }
        
        .recenter-btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 4px 8px rgba(52, 152, 219, 0.3) !important;
          background: linear-gradient(45deg, #9b59b6, #3498db) !important;
        }
        
        /* Description box styling */
        .description-box {
          background: linear-gradient(135deg, rgba(255, 107, 53, 0.1), rgba(247, 147, 30, 0.1));
          border: 1px solid rgba(255, 107, 53, 0.3);
          border-radius: 12px;
          padding: 30px;
          margin: 25px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
          min-height: auto;
        }
        
        .description-title {
          color: #ff6b35;
          font-size: 2.7rem;
          font-weight: bold;
          margin-bottom: 20px;
          text-align: center;
          line-height: 1.2;
        }
        
        .description-text {
          color: #ffffff;
          font-size: 1.9rem;
          line-height: 1.8;
          text-align: justify;
          margin-bottom: 0;
          letter-spacing: 0.5px;
        }
        
        .analysis-box {
          background: linear-gradient(135deg, rgba(52, 152, 219, 0.1), rgba(155, 89, 182, 0.1));
          border: 1px solid rgba(52, 152, 219, 0.3);
          border-radius: 12px;
          padding: 28px;
          margin: 20px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.15);
          min-height: auto;
          height: auto;
        }
        
        .analysis-title {
          color: #3498db;
          font-size: 2.1rem;
          font-weight: bold;
          margin-bottom: 18px;
          display: flex;
          align-items: center;
          line-height: 1.3;
        }
        
        .analysis-text {
          color: #e8e8e8;
          font-size: 1.8rem;
          line-height: 1.7;
          margin-bottom: 0;
          letter-spacing: 0.3px;
        }
        
        .nav-tabs > li > a {
          background: rgba(255, 255, 255, 0.1);
          border: 1px solid rgba(255, 255, 255, 0.2);
          color: #ffffff;
        }
        
        .nav-tabs > li.active > a {
          background: linear-gradient(45deg, #ff6b35, #f7931e);
          border-color: #ff6b35;
          color: #ffffff;
        }
        
        /* Custom styling for seasonal controls */
        .seasonal-control {
          background: rgba(255, 255, 255, 0.05);
          border-radius: 12px;
          padding: 15px;
          margin-bottom: 20px;
          border: 1px solid rgba(255, 255, 255, 0.1);
        }
        
        /* Button styling */
        .btn-sm {
          font-size: 11px;
          padding: 5px 10px;
          border-radius: 6px;
          transition: all 0.3s ease;
        }
        
        .btn-sm:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 8px rgba(0,0,0,0.3);
        }
        
        /* Enhanced play button styling */
        .shiny-input-container .btn-group .btn {
          font-size: 16px !important;
          padding: 10px 15px !important;
          background: linear-gradient(45deg, #ff6b35, #f7931e) !important;
          border: 2px solid #ff6b35 !important;
          color: #ffffff !important;
          border-radius: 8px !important;
          font-weight: bold !important;
          box-shadow: 0 4px 8px rgba(255, 107, 53, 0.3) !important;
          transition: all 0.3s ease !important;
        }
        
        .shiny-input-container .btn-group .btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 6px 12px rgba(255, 107, 53, 0.4) !important;
          background: linear-gradient(45deg, #f7931e, #ff6b35) !important;
        }
        
        /* Map title styling */
        .map-title {
          color: #ffffff !important;
          font-size: 1.8rem;
          font-weight: bold;
          text-align: center;
          margin-bottom: 20px;
          letter-spacing: 1px;
        }
        
        /* Re-center button styling */
        .recenter-btn {
          background: linear-gradient(45deg, #3498db, #9b59b6) !important;
          border: none !important;
          color: white !important;
          padding: 8px 16px !important;
          border-radius: 8px !important;
          font-weight: 500 !important;
          transition: all 0.3s ease !important;
          margin-top: 10px !important;
          width: 100% !important;
        }
        
        .recenter-btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 4px 8px rgba(52, 152, 219, 0.3) !important;
          background: linear-gradient(45deg, #9b59b6, #3498db) !important;
        }
        
        /* Description box styling */
        .description-box {
          background: linear-gradient(135deg, rgba(255, 107, 53, 0.1), rgba(247, 147, 30, 0.1));
          border: 1px solid rgba(255, 107, 53, 0.3);
          border-radius: 12px;
          padding: 30px;
          margin: 25px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
          min-height: auto;
        }
        
        .description-title {
          color: #ff6b35;
          font-size: 2.7rem;
          font-weight: bold;
          margin-bottom: 20px;
          text-align: center;
          line-height: 1.2;
        }
        
        .description-text {
          color: #ffffff;
          font-size: 1.9rem;
          line-height: 1.8;
          text-align: justify;
          margin-bottom: 0;
          letter-spacing: 0.5px;
        }
        
        .analysis-box {
          background: linear-gradient(135deg, rgba(52, 152, 219, 0.1), rgba(155, 89, 182, 0.1));
          border: 1px solid rgba(52, 152, 219, 0.3);
          border-radius: 12px;
          padding: 28px;
          margin: 20px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.15);
          min-height: auto;
          height: auto;
        }
        
        .analysis-title {
          color: #3498db;
          font-size: 2.1rem;
          font-weight: bold;
          margin-bottom: 18px;
          display: flex;
          align-items: center;
          line-height: 1.3;
        }
        
        .analysis-text {
          color: #e8e8e8;
          font-size: 1.8rem;
          line-height: 1.7;
          margin-bottom: 0;
          letter-spacing: 0.3px;
        }
        
        .nav-tabs > li > a {
          background: rgba(255, 255, 255, 0.1);
          border: 1px solid rgba(255, 255, 255, 0.2);
          color: #ffffff;
        }
        
        .nav-tabs > li.active > a {
          background: linear-gradient(45deg, #ff6b35, #f7931e);
          border-color: #ff6b35;
          color: #ffffff;
        }
        
        /* Custom styling for seasonal controls */
        .seasonal-control {
          background: rgba(255, 255, 255, 0.05);
          border-radius: 12px;
          padding: 15px;
          margin-bottom: 20px;
          border: 1px solid rgba(255, 255, 255, 0.1);
        }
        
        /* Button styling */
        .btn-sm {
          font-size: 11px;
          padding: 5px 10px;
          border-radius: 6px;
          transition: all 0.3s ease;
        }
        
        .btn-sm:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 8px rgba(0,0,0,0.3);
        }
        
        /* Enhanced play button styling */
        .shiny-input-container .btn-group .btn {
          font-size: 16px !important;
          padding: 10px 15px !important;
          background: linear-gradient(45deg, #ff6b35, #f7931e) !important;
          border: 2px solid #ff6b35 !important;
          color: #ffffff !important;
          border-radius: 8px !important;
          font-weight: bold !important;
          box-shadow: 0 4px 8px rgba(255, 107, 53, 0.3) !important;
          transition: all 0.3s ease !important;
        }
        
        .shiny-input-container .btn-group .btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 6px 12px rgba(255, 107, 53, 0.4) !important;
          background: linear-gradient(45deg, #f7931e, #ff6b35) !important;
        }
        
        /* Map title styling */
        .map-title {
          color: #ffffff !important;
          font-size: 1.8rem;
          font-weight: bold;
          text-align: center;
          margin-bottom: 20px;
          letter-spacing: 1px;
        }
        
        /* Re-center button styling */
        .recenter-btn {
          background: linear-gradient(45deg, #3498db, #9b59b6) !important;
          border: none !important;
          color: white !important;
          padding: 8px 16px !important;
          border-radius: 8px !important;
          font-weight: 500 !important;
          transition: all 0.3s ease !important;
          margin-top: 10px !important;
          width: 100% !important;
        }
        
        .recenter-btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 4px 8px rgba(52, 152, 219, 0.3) !important;
          background: linear-gradient(45deg, #9b59b6, #3498db) !important;
        }
        
        /* Description box styling */
        .description-box {
          background: linear-gradient(135deg, rgba(255, 107, 53, 0.1), rgba(247, 147, 30, 0.1));
          border: 1px solid rgba(255, 107, 53, 0.3);
          border-radius: 12px;
          padding: 30px;
          margin: 25px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
          min-height: auto;
        }
        
        .description-title {
          color: #ff6b35;
          font-size: 2.7rem;
          font-weight: bold;
          margin-bottom: 20px;
          text-align: center;
          line-height: 1.2;
        }
        
        .description-text {
          color: #ffffff;
          font-size: 1.9rem;
          line-height: 1.8;
          text-align: justify;
          margin-bottom: 0;
          letter-spacing: 0.5px;
        }
        
        .analysis-box {
          background: linear-gradient(135deg, rgba(52, 152, 219, 0.1), rgba(155, 89, 182, 0.1));
          border: 1px solid rgba(52, 152, 219, 0.3);
          border-radius: 12px;
          padding: 28px;
          margin: 20px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.15);
          min-height: auto;
          height: auto;
        }
        
        .analysis-title {
          color: #3498db;
          font-size: 2.1rem;
          font-weight: bold;
          margin-bottom: 18px;
          display: flex;
          align-items: center;
          line-height: 1.3;
        }
        
        .analysis-text {
          color: #e8e8e8;
          font-size: 1.8rem;
          line-height: 1.7;
          margin-bottom: 0;
          letter-spacing: 0.3px;
        }
        
        .nav-tabs > li > a {
          background: rgba(255, 255, 255, 0.1);
          border: 1px solid rgba(255, 255, 255, 0.2);
          color: #ffffff;
        }
        
        .nav-tabs > li.active > a {
          background: linear-gradient(45deg, #ff6b35, #f7931e);
          border-color: #ff6b35;
          color: #ffffff;
        }
        
        /* Custom styling for seasonal controls */
        .seasonal-control {
          background: rgba(255, 255, 255, 0.05);
          border-radius: 12px;
          padding: 15px;
          margin-bottom: 20px;
          border: 1px solid rgba(255, 255, 255, 0.1);
        }
        
        /* Button styling */
        .btn-sm {
          font-size: 11px;
          padding: 5px 10px;
          border-radius: 6px;
          transition: all 0.3s ease;
        }
        
        .btn-sm:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 8px rgba(0,0,0,0.3);
        }
        
        /* Enhanced play button styling */
        .shiny-input-container .btn-group .btn {
          font-size: 16px !important;
          padding: 10px 15px !important;
          background: linear-gradient(45deg, #ff6b35, #f7931e) !important;
          border: 2px solid #ff6b35 !important;
          color: #ffffff !important;
          border-radius: 8px !important;
          font-weight: bold !important;
          box-shadow: 0 4px 8px rgba(255, 107, 53, 0.3) !important;
          transition: all 0.3s ease !important;
        }
        
        .shiny-input-container .btn-group .btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 6px 12px rgba(255, 107, 53, 0.4) !important;
          background: linear-gradient(45deg, #f7931e, #ff6b35) !important;
        }
        
        /* Map title styling */
        .map-title {
          color: #ffffff !important;
          font-size: 1.8rem;
          font-weight: bold;
          text-align: center;
          margin-bottom: 20px;
          letter-spacing: 1px;
        }
        
        /* Re-center button styling */
        .recenter-btn {
          background: linear-gradient(45deg, #3498db, #9b59b6) !important;
          border: none !important;
          color: white !important;
          padding: 8px 16px !important;
          border-radius: 8px !important;
          font-weight: 500 !important;
          transition: all 0.3s ease !important;
          margin-top: 10px !important;
          width: 100% !important;
        }
        
        .recenter-btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 4px 8px rgba(52, 152, 219, 0.3) !important;
          background: linear-gradient(45deg, #9b59b6, #3498db) !important;
        }
        
        /* Description box styling */
        .description-box {
          background: linear-gradient(135deg, rgba(255, 107, 53, 0.1), rgba(247, 147, 30, 0.1));
          border: 1px solid rgba(255, 107, 53, 0.3);
          border-radius: 12px;
          padding: 30px;
          margin: 25px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
          min-height: auto;
        }
        
        .description-title {
          color: #ff6b35;
          font-size: 2.7rem;
          font-weight: bold;
          margin-bottom: 20px;
          text-align: center;
          line-height: 1.2;
        }
        
        .description-text {
          color: #ffffff;
          font-size: 1.9rem;
          line-height: 1.8;
          text-align: justify;
          margin-bottom: 0;
          letter-spacing: 0.5px;
        }
        
        .analysis-box {
          background: linear-gradient(135deg, rgba(52, 152, 219, 0.1), rgba(155, 89, 182, 0.1));
          border: 1px solid rgba(52, 152, 219, 0.3);
          border-radius: 12px;
          padding: 28px;
          margin: 20px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.15);
          min-height: auto;
          height: auto;
        }
        
        .analysis-title {
          color: #3498db;
          font-size: 2.1rem;
          font-weight: bold;
          margin-bottom: 18px;
          display: flex;
          align-items: center;
          line-height: 1.3;
        }
        
        .analysis-text {
          color: #e8e8e8;
          font-size: 1.8rem;
          line-height: 1.7;
          margin-bottom: 0;
          letter-spacing: 0.3px;
        }
        
        .nav-tabs > li > a {
          background: rgba(255, 255, 255, 0.1);
          border: 1px solid rgba(255, 255, 255, 0.2);
          color: #ffffff;
        }
        
        .nav-tabs > li.active > a {
          background: linear-gradient(45deg, #ff6b35, #f7931e);
          border-color: #ff6b35;
          color: #ffffff;
        }
        
        /* Custom styling for seasonal controls */
        .seasonal-control {
          background: rgba(255, 255, 255, 0.05);
          border-radius: 12px;
          padding: 15px;
          margin-bottom: 20px;
          border: 1px solid rgba(255, 255, 255, 0.1);
        }
        
        /* Button styling */
        .btn-sm {
          font-size: 11px;
          padding: 5px 10px;
          border-radius: 6px;
          transition: all 0.3s ease;
        }
        
        .btn-sm:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 8px rgba(0,0,0,0.3);
        }
        
        /* Enhanced play button styling */
        .shiny-input-container .btn-group .btn {
          font-size: 16px !important;
          padding: 10px 15px !important;
          background: linear-gradient(45deg, #ff6b35, #f7931e) !important;
          border: 2px solid #ff6b35 !important;
          color: #ffffff !important;
          border-radius: 8px !important;
          font-weight: bold !important;
          box-shadow: 0 4px 8px rgba(255, 107, 53, 0.3) !important;
          transition: all 0.3s ease !important;
        }
        
        .shiny-input-container .btn-group .btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 6px 12px rgba(255, 107, 53, 0.4) !important;
          background: linear-gradient(45deg, #f7931e, #ff6b35) !important;
        }
        
        /* Map title styling */
        .map-title {
          color: #ffffff !important;
          font-size: 1.8rem;
          font-weight: bold;
          text-align: center;
          margin-bottom: 20px;
          letter-spacing: 1px;
        }
        
        /* Re-center button styling */
        .recenter-btn {
          background: linear-gradient(45deg, #3498db, #9b59b6) !important;
          border: none !important;
          color: white !important;
          padding: 8px 16px !important;
          border-radius: 8px !important;
          font-weight: 500 !important;
          transition: all 0.3s ease !important;
          margin-top: 10px !important;
          width: 100% !important;
        }
        
        .recenter-btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 4px 8px rgba(52, 152, 219, 0.3) !important;
          background: linear-gradient(45deg, #9b59b6, #3498db) !important;
        }
        
        /* Description box styling */
        .description-box {
          background: linear-gradient(135deg, rgba(255, 107, 53, 0.1), rgba(247, 147, 30, 0.1));
          border: 1px solid rgba(255, 107, 53, 0.3);
          border-radius: 12px;
          padding: 30px;
          margin: 25px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
          min-height: auto;
        }
        
        .description-title {
          color: #ff6b35;
          font-size: 2.7rem;
          font-weight: bold;
          margin-bottom: 20px;
          text-align: center;
          line-height: 1.2;
        }
        
        .description-text {
          color: #ffffff;
          font-size: 1.9rem;
          line-height: 1.8;
          text-align: justify;
          margin-bottom: 0;
          letter-spacing: 0.5px;
        }
        
        .analysis-box {
          background: linear-gradient(135deg, rgba(52, 152, 219, 0.1), rgba(155, 89, 182, 0.1));
          border: 1px solid rgba(52, 152, 219, 0.3);
          border-radius: 12px;
          padding: 28px;
          margin: 20px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.15);
          min-height: auto;
          height: auto;
        }
        
        .analysis-title {
          color: #3498db;
          font-size: 2.1rem;
          font-weight: bold;
          margin-bottom: 18px;
          display: flex;
          align-items: center;
          line-height: 1.3;
        }
        
        .analysis-text {
          color: #e8e8e8;
          font-size: 1.8rem;
          line-height: 1.7;
          margin-bottom: 0;
          letter-spacing: 0.3px;
        }
        
        .nav-tabs > li > a {
          background: rgba(255, 255, 255, 0.1);
          border: 1px solid rgba(255, 255, 255, 0.2);
          color: #ffffff;
        }
        
        .nav-tabs > li.active > a {
          background: linear-gradient(45deg, #ff6b35, #f7931e);
          border-color: #ff6b35;
          color: #ffffff;
        }
        
        /* Custom styling for seasonal controls */
        .seasonal-control {
          background: rgba(255, 255, 255, 0.05);
          border-radius: 12px;
          padding: 15px;
          margin-bottom: 20px;
          border: 1px solid rgba(255, 255, 255, 0.1);
        }
        
        /* Button styling */
        .btn-sm {
          font-size: 11px;
          padding: 5px 10px;
          border-radius: 6px;
          transition: all 0.3s ease;
        }
        
        .btn-sm:hover {
          transform: translateY(-2px);
          box-shadow: 0 4px 8px rgba(0,0,0,0.3);
        }
        
        /* Enhanced play button styling */
        .shiny-input-container .btn-group .btn {
          font-size: 16px !important;
          padding: 10px 15px !important;
          background: linear-gradient(45deg, #ff6b35, #f7931e) !important;
          border: 2px solid #ff6b35 !important;
          color: #ffffff !important;
          border-radius: 8px !important;
          font-weight: bold !important;
          box-shadow: 0 4px 8px rgba(255, 107, 53, 0.3) !important;
          transition: all 0.3s ease !important;
        }
        
        .shiny-input-container .btn-group .btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 6px 12px rgba(255, 107, 53, 0.4) !important;
          background: linear-gradient(45deg, #f7931e, #ff6b35) !important;
        }
        
        /* Map title styling */
        .map-title {
          color: #ffffff !important;
          font-size: 1.8rem;
          font-weight: bold;
          text-align: center;
          margin-bottom: 20px;
          letter-spacing: 1px;
        }
        
        /* Re-center button styling */
        .recenter-btn {
          background: linear-gradient(45deg, #3498db, #9b59b6) !important;
          border: none !important;
          color: white !important;
          padding: 8px 16px !important;
          border-radius: 8px !important;
          font-weight: 500 !important;
          transition: all 0.3s ease !important;
          margin-top: 10px !important;
          width: 100% !important;
        }
        
        .recenter-btn:hover {
          transform: translateY(-2px) !important;
          box-shadow: 0 4px 8px rgba(52, 152, 219, 0.3) !important;
          background: linear-gradient(45deg, #9b59b6, #3498db) !important;
        }
        
        /* Description box styling */
        .description-box {
          background: linear-gradient(135deg, rgba(255, 107, 53, 0.1), rgba(247, 147, 30, 0.1));
          border: 1px solid rgba(255, 107, 53, 0.3);
          border-radius: 12px;
          padding: 30px;
          margin: 25px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
          min-height: auto;
        }
        
        .description-title {
          color: #ff6b35;
          font-size: 2.7rem;
          font-weight: bold;
          margin-bottom: 20px;
          text-align: center;
          line-height: 1.2;
        }
        
        .description-text {
          color: #ffffff;
          font-size: 1.9rem;
          line-height: 1.8;
          text-align: justify;
          margin-bottom: 0;
          letter-spacing: 0.5px;
        }
        
        .analysis-box {
          background: linear-gradient(135deg, rgba(52, 152, 219, 0.1), rgba(155, 89, 182, 0.1));
          border: 1px solid rgba(52, 152, 219, 0.3);
          border-radius: 12px;
          padding: 28px;
          margin: 20px 0;
          backdrop-filter: blur(10px);
          box-shadow: 0 4px 8px rgba(0, 0, 0, 0.15);
          min-height: auto;
          height: auto;
        }
        
        .analysis-title {
          color: #3498db;
          font-size: 2.1rem;
          font-weight: bold;
          margin-bottom: 18px;
          display: flex;
          align-items: center;
          line-height: 1.3;
        }
        
        .analysis-text {
          color: #e8e8e8;
          font-size: 1.8rem;
          line-height: 1.7;
          margin-bottom: 0;
          letter-spacing: 0.3px;
        }
      "))
  ),
  
  div(class = "container-fluid",
      div(class = "title-panel", "AIR QUALITY AND DISEASES ANALYTICS DASHBOARD (2023)"),
      
      tabsetPanel(
        type = "tabs",
        id = "main_tabs",
        
        # Geographic View with sidebar
        tabPanel("ACT & NSW Air Quality Mapping 2023",
                 sidebarLayout(
                   sidebarPanel(
                     width = 3,
                     
                     h4("Map Control Panel", style = "color: #ff6b35; margin-bottom: 25px; font-size: 18px;"),
                     
                     sliderTextInput("month_slider", 
                                     "Select Month:",
                                     choices = month.name,
                                     selected = "January",
                                     grid = TRUE, 
                                     animate = animationOptions(interval = 800)),
                     
                     br(),
                     
                     selectInput("pollutant", 
                                 "Pollutant Type:", 
                                 choices = c("PM2.5 Daily Average", "PM10 Daily Average"),
                                 selected = "PM2.5 Daily Average"),
                     
                     br(),
                     
                     checkboxGroupInput("regions", 
                                        "Regions for Analysis:", 
                                        choices = c("ACT", "NSW"), 
                                        selected = c("ACT", "NSW")),
                     
                     br(),
                     
                     actionButton("recenter_map", "Re-center Map", 
                                  class = "recenter-btn",
                                  icon = icon("crosshairs"))
                   ),
                   
                   mainPanel(
                     width = 9,
                     
                     # Main Title Description Box at Top
                     div(class = "description-box",
                         div(class = "description-title", "Interactive Air Quality Monitoring Dashboard"),
                         p(class = "description-text", 
                           "This interactive map visualizes particulate matter concentrations (PM2.5 and PM10) across monitoring stations in the Australian Capital Territory (ACT) and New South Wales (NSW). The circular markers represent real-time air quality data, with colors indicating pollution levels from blue (good) to red (hazardous). Use the animation controls to observe seasonal patterns and temporal variations throughout 2023."
                         )
                     ),
                     
                     # Map Container
                     div(class = "plot-container",
                         leafletOutput("map", height = "500px")
                     ),
                     
                     # Analysis Boxes at Bottom
                     fluidRow(
                       column(6,
                              div(class = "analysis-box",
                                  div(class = "analysis-title", 
                                      icon("chart-line"), 
                                      " ", # Added space
                                      "Seasonal Patterns"),
                                  p(class = "analysis-text",
                                    "Winter months typically show ", span("higher PM2.5 concentrations", class = "highlight"), 
                                    " due to increased domestic heating and reduced atmospheric mixing. Summer bushfire seasons can cause dramatic spikes in air pollution levels."
                                  )
                              )
                       ),
                       column(6,
                              div(class = "analysis-box",
                                  div(class = "analysis-title", 
                                      icon("map-marker-alt"), 
                                      " ", # Added space
                                      "Regional Differences"),
                                  p(class = "analysis-text",
                                    "Urban areas in NSW generally experience ", span("higher baseline pollution", class = "highlight"), 
                                    " compared to ACT due to population density and industrial activity. Coastal regions may show different patterns due to sea breeze effects."
                                  )
                              )
                       )
                     )
                   )
                 )
        ),
        
        # Trend Analysis with enhanced control panel
        tabPanel("ACT & NSW Trend Analysis 2023", 
                 # Main Description Box - moved to top
                 div(class = "description-box",
                     div(class = "description-title", "Temporal Analysis Dashboard"),
                     p(class = "description-text", 
                       "This comprehensive dashboard is able to examine air quality trends and seasonal patterns across ACT and NSW regions. The temporal visualization suite provides insights into monthly progression and seasonal distribution of PM2.5 concentrations, enabling identification of pollution hotspots, seasonal variations, and regional differences in air quality management effectiveness."
                     )
                 ),
                 
                 # Enhanced Control Panel with centered layout
                 div(class = "seasonal-control",
                     style = "text-align: center; padding: 25px;",
                     
                     # Main Controls Row - Centered
                     fluidRow(
                       style = "justify-content: center; display: flex; align-items: flex-start;",
                       
                       # Region Control Section
                       column(4,
                              style = "background: rgba(255, 255, 255, 0.03); border-radius: 10px; padding: 20px; margin: 0 15px; border: 1px solid rgba(255, 255, 255, 0.1);",
                              h4("Region Control", style = "color: #ff6b35; margin-bottom: 20px; text-align: center;"),
                              checkboxGroupInput("selected_regions", 
                                                 "Select Regions:",
                                                 choices = c("ACT", "NSW"),
                                                 selected = c("ACT", "NSW"),
                                                 inline = TRUE),
                              # Quick Region Buttons
                              div(style = "margin-top: 15px; text-align: center;",
                                  actionButton("select_act_only", "ACT Only", 
                                               class = "btn-sm", 
                                               style = "background: #ff6b35; border: none; color: white; margin: 3px;"),
                                  br(),
                                  actionButton("select_nsw_only", "NSW Only", 
                                               class = "btn-sm", 
                                               style = "background: #3498db; border: none; color: white; margin: 3px;"),
                                  br(),
                                  actionButton("select_both_regions", "Both Regions", 
                                               class = "btn-sm", 
                                               style = "background: #27ae60; border: none; color: white; margin: 3px;")
                              )
                       ),
                       
                       # Season Control Section  
                       column(4,
                              style = "background: rgba(255, 255, 255, 0.03); border-radius: 10px; padding: 20px; margin: 0 15px; border: 1px solid rgba(255, 255, 255, 0.1);",
                              h4("Seasonal Control", style = "color: #9b59b6; margin-bottom: 20px; text-align: center;"),
                              checkboxGroupInput("selected_seasons", 
                                                 "Select Seasons:",
                                                 choices = c("Summer", "Autumn", "Winter", "Spring"),
                                                 selected = c("Summer", "Autumn", "Winter", "Spring"),
                                                 inline = TRUE),
                              # Quick Season Buttons
                              div(style = "margin-top: 15px; text-align: center;",
                                  actionButton("select_summer_winter", "Summer & Winter", 
                                               class = "btn-sm", 
                                               style = "background: #e74c3c; border: none; color: white; margin: 3px;"),
                                  br(),
                                  actionButton("select_spring_autumn", "Spring & Autumn", 
                                               class = "btn-sm", 
                                               style = "background: #f39c12; border: none; color: white; margin: 3px;"),
                                  br(),
                                  actionButton("select_all_seasons", "All Seasons", 
                                               class = "btn-sm", 
                                               style = "background: #9b59b6; border: none; color: white; margin: 3px;")
                              )
                       )
                     )
                 ),
                 
                 # Canvas-style plot containers with fixed title positioning
                 div(class = "plot-canvas",
                     style = "background: rgba(0,0,0,0.1); border-radius: 15px; padding: 30px; margin: 30px 0; border: 2px solid rgba(255,255,255,0.1);",
                     
                     # Line Chart Canvas
                     div(class = "plot-container",
                         style = "margin-bottom: 40px; padding: 20px;",
                         plotlyOutput("trend_plot", height = "450px")
                     ),
                     
                     # Line Chart Analysis Boxes
                     fluidRow(
                       column(6,
                              div(class = "analysis-box",
                                  div(class = "analysis-title", 
                                      icon("line-chart"), 
                                      " ",
                                      "Monthly Trend Insights"),
                                  p(class = "analysis-text",
                                    "The line chart reveals ", span("distinct monthly patterns", class = "highlight"), 
                                    " with peak concentrations typically occurring during winter months (June-August) due to increased heating activities and reduced atmospheric dispersion. Notable spikes may indicate bushfire events or industrial activities."
                                  )
                              )
                       ),
                       column(6,
                              div(class = "analysis-box",
                                  div(class = "analysis-title", 
                                      icon("exchange-alt"), 
                                      " ",
                                      "Regional Comparisons"),
                                  p(class = "analysis-text",
                                    "Cross-regional analysis shows ", span("NSW generally higher concentrations", class = "highlight"), 
                                    " compared to ACT, reflecting differences in population density, industrial activity, and geographic factors. The trend lines help identify synchronous pollution events affecting both regions."
                                  )
                              )
                       )
                     ),
                     
                     # Violin Plot Canvas  
                     div(class = "plot-container",
                         style = "padding: 20px; margin-top: 30px;",
                         plotlyOutput("seasonal_plot", height = "450px")
                     ),
                     
                     # Violin Plot Analysis Boxes
                     fluidRow(
                       column(6,
                              div(class = "analysis-box",
                                  div(class = "analysis-title", 
                                      icon("chart-area"), 
                                      " ",
                                      "Distribution Analysis"),
                                  p(class = "analysis-text",
                                    "Violin plots reveal the ", span("complete distribution shape", class = "highlight"), 
                                    " of PM2.5 concentrations for each season. The width indicates frequency of occurrence at different concentration levels, while the central box shows median and quartile ranges for robust statistical comparison."
                                  )
                              )
                       ),
                       column(6,
                              div(class = "analysis-box",
                                  div(class = "analysis-title", 
                                      icon("snowflake"), 
                                      " ",
                                      "Seasonal Variability"),
                                  p(class = "analysis-text",
                                    "Winter seasons typically show ", span("wider distributions and higher medians", class = "highlight"), 
                                    " indicating more variable and elevated pollution levels. Summer distributions are often narrower, suggesting more consistent air quality conditions with occasional extreme events."
                                  )
                              )
                       )
                     )
                 )
        ),
        
        # Comparative Analysis with enhanced control panel
        tabPanel("ACT & NSW Disease Types Comparative Analysis 2023",
                 # Dynamic Description Box - moved to top
                 uiOutput("dynamic_description"),
                 
                 # Control Panel for Comparative Analysis - moved below description
                 div(class = "seasonal-control",
                     style = "text-align: center; padding: 25px;",
                     
                     # Main Controls Row - Centered
                     fluidRow(
                       style = "justify-content: center; display: flex; align-items: flex-start;",
                       
                       # Region Selection Section
                       column(4,
                              style = "background: rgba(255, 255, 255, 0.03); border-radius: 10px; padding: 25px; margin: 0 20px; border: 1px solid rgba(255, 255, 255, 0.1);",
                              h4("Region Selection", style = "color: #ff6b35; margin-bottom: 20px; text-align: center;"),
                              div(style = "text-align: center;",
                                  actionButton("comp_select_act", "ACT Only", 
                                               class = "btn-sm", 
                                               style = "background: #ff6b35; border: none; color: white; margin: 5px; padding: 8px 15px;"),
                                  br(),
                                  actionButton("comp_select_nsw", "NSW Only", 
                                               class = "btn-sm", 
                                               style = "background: #3498db; border: none; color: white; margin: 5px; padding: 8px 15px;"),
                                  br(),
                                  actionButton("comp_select_both", "Both Regions", 
                                               class = "btn-sm", 
                                               style = "background: #27ae60; border: none; color: white; margin: 5px; padding: 8px 15px;")
                              )
                       ),
                       
                       # Disease Filter Section
                       column(4,
                              style = "background: rgba(255, 255, 255, 0.03); border-radius: 10px; padding: 25px; margin: 0 20px; border: 1px solid rgba(255, 255, 255, 0.1);",
                              h4("Disease Filter", style = "color: #9b59b6; margin-bottom: 20px; text-align: center;"),
                              div(style = "text-align: center;",
                                  actionButton("filter_top10", "Top 10", 
                                               class = "btn-sm", 
                                               style = "background: #e74c3c; border: none; color: white; margin: 5px; padding: 8px 20px;"),
                                  br(), br(),
                                  actionButton("filter_bottom10", "Bottom 10", 
                                               class = "btn-sm", 
                                               style = "background: #f39c12; border: none; color: white; margin: 5px; padding: 8px 20px;")
                              )
                       )
                     )
                 ),
                 
                 # Enhanced plot container with additional bottom margin
                 div(class = "plot-container",
                     style = "background: rgba(0,0,0,0.1); border-radius: 15px; padding: 30px; margin: 30px 0 50px 0; border: 2px solid rgba(255,255,255,0.1);",
                     plotlyOutput("comparison_plot", height = "600px")
                 ),
                 
                 # Dynamic Analysis Boxes with additional top margin
                 div(style = "margin-top: 40px;",
                     uiOutput("dynamic_analysis")
                 )
        ),
        
        # Dataset Sources & Information Panel
        tabPanel("Dataset Sources & Information",
                 # Main Description Box
                 div(class = "description-box",
                     div(class = "description-title", "Data Sources & Methodology"),
                     p(class = "description-text", 
                       "This dashboard integrates comprehensive air quality monitoring data and respiratory disease mortality statistics from official Australian government sources. The data combines real-time environmental monitoring with epidemiological records to provide insights into the relationship between air pollution and public health outcomes across the ACT and NSW regions during 2023."
                     )
                 ),
                 
                 # Dataset Sources Section
                 div(style = "margin-top: 40px; padding: 30px; background: rgba(255, 255, 255, 0.05); border-radius: 12px; text-align: center; border: 1px solid rgba(255, 255, 255, 0.1);",
                     h4("Official Dataset Sources", style = "color: #3498db; margin-bottom: 25px; font-size: 24px;"),
                     
                     # Source Links with enhanced styling
                     div(style = "display: flex; justify-content: space-around; flex-wrap: wrap; gap: 20px; margin: 30px 0;",
                         
                         # Mortality Data Source
                         div(style = "background: linear-gradient(135deg, rgba(231, 76, 60, 0.1), rgba(192, 57, 43, 0.1)); border: 1px solid rgba(231, 76, 60, 0.3); border-radius: 12px; padding: 25px; flex: 1; min-width: 280px; max-width: 350px;",
                             div(style = "color: #e74c3c; font-size: 18px; font-weight: bold; margin-bottom: 15px;",
                                 icon("heartbeat"), " Mortality Data"),
                             a(href = "https://www.abs.gov.au/statistics/health/causes-death/causes-death-australia/2023#data-downloads", 
                               target = "_blank", 
                               "Australian Bureau of Statistics - Causes of Death 2023",
                               style = "color: #ff6b35; text-decoration: none; font-size: 16px; font-weight: 500;"),
                             p(style = "color: #e8e8e8; font-size: 14px; margin-top: 10px; text-align: left;",
                               "Official mortality statistics including respiratory disease classifications for NSW and ACT regions.")
                         ),
                         
                         # ACT Air Quality Source
                         div(style = "background: linear-gradient(135deg, rgba(52, 152, 219, 0.1), rgba(41, 128, 185, 0.1)); border: 1px solid rgba(52, 152, 219, 0.3); border-radius: 12px; padding: 25px; flex: 1; min-width: 280px; max-width: 350px;",
                             div(style = "color: #3498db; font-size: 18px; font-weight: bold; margin-bottom: 15px;",
                                 icon("cloud"), " ACT Air Quality"),
                             a(href = "https://www.data.act.gov.au/Environment/Air-Quality-Monitoring-Data/94a5-zqnn/about_data", 
                               target = "_blank", 
                               "ACT Government Open Data Portal",
                               style = "color: #ff6b35; text-decoration: none; font-size: 16px; font-weight: 500;"),
                             p(style = "color: #e8e8e8; font-size: 14px; margin-top: 10px; text-align: left;",
                               "Continuous air quality monitoring data from stations across the Australian Capital Territory.")
                         ),
                         
                         # NSW Air Quality Source
                         div(style = "background: linear-gradient(135deg, rgba(46, 204, 113, 0.1), rgba(39, 174, 96, 0.1)); border: 1px solid rgba(46, 204, 113, 0.3); border-radius: 12px; padding: 25px; flex: 1; min-width: 280px; max-width: 350px;",
                             div(style = "color: #2ecc71; font-size: 18px; font-weight: bold; margin-bottom: 15px;",
                                 icon("industry"), " NSW Air Quality"),
                             a(href = "https://www.airquality.nsw.gov.au/air-quality-data-services/data-download-facility", 
                               target = "_blank", 
                               "NSW Department of Planning & Environment",
                               style = "color: #ff6b35; text-decoration: none; font-size: 16px; font-weight: 500;"),
                             p(style = "color: #e8e8e8; font-size: 14px; margin-top: 10px; text-align: left;",
                               "Comprehensive air quality monitoring network data from multiple stations across New South Wales.")
                         )
                     )
                 )
        )
      )
  )
)

# Server
server <- function(input, output, session) {
  
  # Load mortality data with error handling
  deaths_all <- data.frame()
  tryCatch({
    deaths_act <- read_csv("ACT_Deaths_Cleaned.csv") %>% mutate(State = "ACT")
    deaths_nsw <- read_csv("NSW_Deaths_Cleaned.csv") %>% mutate(State = "NSW")
    deaths_all <- bind_rows(deaths_act, deaths_nsw)
  }, error = function(e) {
    deaths_all <<- data.frame(State = character(), Cause = character(), Persons = numeric())
  })
  
  # Reactive values for comparative analysis
  comp_values <- reactiveValues(
    selected_states = c("ACT", "NSW"),
    disease_filter = "top10"
  )
  
  # Quick selection button observers
  observeEvent(input$select_act_only, {
    updateCheckboxGroupInput(session, "selected_regions", selected = "ACT")
  })
  
  observeEvent(input$select_nsw_only, {
    updateCheckboxGroupInput(session, "selected_regions", selected = "NSW")
  })
  
  observeEvent(input$select_both_regions, {
    updateCheckboxGroupInput(session, "selected_regions", selected = c("ACT", "NSW"))
  })
  
  observeEvent(input$select_summer_winter, {
    updateCheckboxGroupInput(session, "selected_seasons", selected = c("Summer", "Winter"))
  })
  
  observeEvent(input$select_spring_autumn, {
    updateCheckboxGroupInput(session, "selected_seasons", selected = c("Spring", "Autumn"))
  })
  
  observeEvent(input$select_all_seasons, {
    updateCheckboxGroupInput(session, "selected_seasons", selected = c("Summer", "Autumn", "Winter", "Spring"))
  })
  
  # Quick selection button observers for comparative analysis
  observeEvent(input$comp_select_act, {
    comp_values$selected_states <- "ACT"
  })
  
  observeEvent(input$comp_select_nsw, {
    comp_values$selected_states <- "NSW"
  })
  
  observeEvent(input$comp_select_both, {
    comp_values$selected_states <- c("ACT", "NSW")
  })
  
  observeEvent(input$filter_top10, {
    comp_values$disease_filter <- "top10"
  })
  
  observeEvent(input$filter_bottom10, {
    comp_values$disease_filter <- "bottom10"
  })
  
  # Reactive data that filters by month AND selected regions (for Geographic View)
  filteredData <- reactive({
    req(input$month_slider, input$regions, input$pollutant)
    
    # Check if pollutant column exists
    if(!input$pollutant %in% names(combined)) {
      return(data.frame())
    }
    
    data <- combined %>% 
      filter(Month == input$month_slider) %>%
      filter(State %in% input$regions) %>%
      filter(!is.na(get(input$pollutant)))
    
    return(data)
  })
  
  # Enhanced reactive data for trend analysis
  trendAnalysisData <- reactive({
    req(input$selected_seasons, input$selected_regions)
    
    # Check if PM2.5 column exists
    pm25_col <- ifelse("PM2.5 Daily Average" %in% names(combined), 
                       "PM2.5 Daily Average", 
                       "PM2.5_Daily_Average")
    
    if(!pm25_col %in% names(combined)) {
      return(data.frame())
    }
    
    data <- combined %>%
      filter(State %in% input$selected_regions) %>%
      filter(Season %in% input$selected_seasons) %>%
      filter(!is.na(get(pm25_col))) %>%
      filter(!is.na(Season)) %>%
      filter(get(pm25_col) > 0)
    
    return(data)
  })
  
  # Map output with reactive region filtering
  output$map <- renderLeaflet({
    month_data <- filteredData()
    
    if(nrow(month_data) == 0) {
      return(leaflet() %>% 
               addProviderTiles(providers$CartoDB.Positron) %>%
               setView(lng = 151.2093, lat = -33.8688, zoom = 6))
    }
    
    month_data <- month_data %>%
      group_by(Name, Lat, Lon, State) %>%
      summarise(Value = mean(get(input$pollutant), na.rm = TRUE), .groups = "drop") %>%
      filter(!is.na(Value) & !is.na(Lat) & !is.na(Lon) & Value > 0)
    
    if(nrow(month_data) == 0) {
      return(leaflet() %>% 
               addProviderTiles(providers$CartoDB.Positron) %>%
               setView(lng = 151.2093, lat = -33.8688, zoom = 6))
    }
    
    pal <- colorNumeric(
      palette = c("#3498db", "#9b59b6", "#f7931e", "#ff6b35", "#e74c3c"),
      domain = month_data$Value
    )
    
    leaflet(month_data) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addCircleMarkers(
        lng = ~Lon, lat = ~Lat,
        radius = ~sqrt(Value) * 3,
        color = "#2c3e50",
        fillColor = ~pal(Value),
        weight = 2,
        opacity = 1,
        fillOpacity = 0.8,
        label = ~paste0(Name, " (", State, "): ", round(Value,2), " µg/m³"),
        labelOptions = labelOptions(
          style = list(
            "font-weight" = "bold",
            "background" = "white",
            "color" = "#2c3e50",
            "padding" = "6px 12px",
            "border-radius" = "6px",
            "box-shadow" = "0 2px 4px rgba(0,0,0,0.2)"
          )
        )
      ) %>%
      addLegend(
        "bottomright", pal = pal, values = ~Value,
        title = paste("Avg", input$pollutant),
        opacity = 0.9,
        labFormat = labelFormat(suffix = " µg/m³")
      )
  })
  
  # Re-center map observer
  observeEvent(input$recenter_map, {
    leafletProxy("map") %>%
      setView(lng = 150.5, lat = -34.0, zoom = 6)
  })
  
  # Enhanced line chart that reacts to both region AND seasonal selection
  output$trend_plot <- renderPlotly({
    trend_data <- trendAnalysisData()
    
    if(nrow(trend_data) == 0) {
      return(plot_ly() %>% layout(
        title = list(text = "No data available for selected regions/seasons", 
                     font = list(color = "#ffffff", size = 16)),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)"
      ))
    }
    
    # Get months for selected seasons
    season_months <- trend_data %>%
      select(Month, MonthNum, Season) %>%
      distinct() %>%
      arrange(MonthNum)
    
    pm25_col <- ifelse("PM2.5 Daily Average" %in% names(combined), 
                       "PM2.5 Daily Average", 
                       "PM2.5_Daily_Average")
    
    monthly_data <- trend_data %>%
      group_by(Month, MonthNum, State) %>%
      summarise(Value = mean(get(pm25_col), na.rm = TRUE), .groups = "drop") %>%
      arrange(MonthNum) %>%
      filter(!is.na(Value) & Value > 0)
    
    # Dynamic colors based on selected regions
    region_colors <- c("ACT" = "#ff6b35", "NSW" = "#3498db")
    selected_colors <- region_colors[input$selected_regions]
    
    p <- plot_ly(monthly_data, 
                 x = ~Month, 
                 y = ~Value, 
                 color = ~State,
                 colors = selected_colors,
                 type = "scatter",
                 mode = "lines+markers",
                 line = list(width = 4),
                 marker = list(size = 10, 
                               line = list(width = 2, color = "#ffffff"))) %>%
      layout(
        title = list(
          text = paste0("Monthly Trends - PM2.5 Daily Average<br>",
                        "<sub>Regions: ", paste(input$selected_regions, collapse = ", "), 
                        " | Seasons: ", paste(input$selected_seasons, collapse = ", "), "</sub>"),
          font = list(color = "#ffffff", size = 18),
          y = 0.95,
          pad = list(t = 20, b = 20)
        ),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        xaxis = list(
          title = list(text = "Month", font = list(size = 14)),
          color = "#ffffff",
          gridcolor = "rgba(255,255,255,0.15)",
          categoryorder = "array",
          categoryarray = season_months$Month,
          tickfont = list(size = 12)
        ),
        yaxis = list(
          title = list(text = "Concentration (µg/m³)", font = list(size = 14)),
          color = "#ffffff",
          gridcolor = "rgba(255,255,255,0.15)",
          tickfont = list(size = 12)
        ),
        font = list(color = "#ffffff"),
        legend = list(
          font = list(color = "#ffffff", size = 12),
          bgcolor = "rgba(0,0,0,0.3)",
          bordercolor = "rgba(255,255,255,0.2)",
          borderwidth = 1
        ),
        hovermode = "x unified",
        margin = list(t = 80, b = 60, l = 80, r = 80)
      )
    
    return(p)
  })
  
  # Enhanced violin plot that reacts to both region AND seasonal selection
  output$seasonal_plot <- renderPlotly({
    violin_data_raw <- trendAnalysisData()
    
    if(nrow(violin_data_raw) == 0) {
      return(plot_ly() %>% layout(
        title = list(text = "No data available for selected regions/seasons", 
                     font = list(color = "#ffffff", size = 16)),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)"
      ))
    }
    
    pm25_col <- ifelse("PM2.5 Daily Average" %in% names(combined), 
                       "PM2.5 Daily Average", 
                       "PM2.5_Daily_Average")
    
    # Clean and prepare violin data - REMOVE OUTLIERS
    violin_data <- violin_data_raw %>%
      select(State, Season, all_of(pm25_col)) %>%
      filter(!is.na(get(pm25_col))) %>%
      filter(!is.na(Season)) %>%
      filter(get(pm25_col) > 0) %>%
      # Remove extreme outliers that distort the plot
      group_by(Season, State) %>%
      filter(get(pm25_col) <= quantile(get(pm25_col), 0.95, na.rm = TRUE)) %>%
      ungroup()
    
    if(nrow(violin_data) == 0) {
      return(plot_ly() %>% layout(title = "No data available after filtering"))
    }
    
    # Dynamic colors based on selected regions
    region_colors <- c("ACT" = "#9b59b6", "NSW" = "#f7931e")
    selected_colors <- region_colors[input$selected_regions]
    
    p <- plot_ly(violin_data,
                 x = ~Season,
                 y = ~get(pm25_col),
                 color = ~State,
                 colors = selected_colors,
                 type = "violin",
                 side = "positive",
                 meanline = list(visible = TRUE),
                 box = list(visible = TRUE, width = 0.1),
                 points = "outliers",
                 scalemode = "width") %>%
      layout(
        title = list(
          text = paste0("Seasonal Distribution - PM2.5 Daily Average<br>",
                        "<sub>Regions: ", paste(input$selected_regions, collapse = ", "), 
                        " | Seasons: ", paste(input$selected_seasons, collapse = ", "), "</sub>"),
          font = list(color = "#ffffff", size = 18),
          y = 0.95,
          pad = list(t = 20, b = 20)
        ),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        xaxis = list(
          title = list(text = "Season", font = list(size = 14)),
          color = "#ffffff",
          categoryorder = "array",
          categoryarray = input$selected_seasons,
          tickfont = list(size = 12)
        ),
        yaxis = list(
          title = list(text = "Concentration (µg/m³)", font = list(size = 14)),
          color = "#ffffff",
          gridcolor = "rgba(255,255,255,0.15)",
          tickfont = list(size = 12),
          range = c(0, max(violin_data[[pm25_col]], na.rm = TRUE) * 1.1)
        ),
        font = list(color = "#ffffff"),
        legend = list(
          font = list(color = "#ffffff", size = 12),
          bgcolor = "rgba(0,0,0,0.3)",
          bordercolor = "rgba(255,255,255,0.2)",
          borderwidth = 1
        ),
        violinmode = "group",
        hovermode = "closest",
        margin = list(t = 80, b = 60, l = 80, r = 80)
      )
    
    return(p)
  })
  
  # Comparative analysis
  output$comparison_plot <- renderPlotly({
    if(nrow(deaths_all) == 0) {
      return(plot_ly() %>% layout(
        title = list(text = "No mortality data available", 
                     font = list(color = "#ffffff", size = 16)),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)"
      ))
    }
    
    # Use reactive values for filtering
    selected_states <- comp_values$selected_states
    
    comp_data <- deaths_all %>%
      filter(State %in% selected_states) %>%
      group_by(State, Cause) %>%
      summarise(Total = sum(Persons, na.rm = TRUE), .groups = "drop") %>%
      filter(!is.na(Total) & Total > 0) %>%
      arrange(desc(Total))
    
    # Apply disease filter - top 10 or bottom 10
    if(comp_values$disease_filter == "top10") {
      comp_data <- comp_data %>%
        group_by(State) %>%
        slice_head(n = 10) %>%
        ungroup()
    } else if(comp_values$disease_filter == "bottom10") {
      comp_data <- comp_data %>%
        group_by(State) %>%
        slice_tail(n = 10) %>%
        ungroup()
    }
    
    if(nrow(comp_data) == 0) {
      return(plot_ly() %>% layout(
        title = list(text = "No data available for selected filters", 
                     font = list(color = "#ffffff", size = 16)),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)"
      ))
    }
    
    # Create enhanced color palette
    state_colors <- c("ACT" = "#ff6b35", "NSW" = "#3498db")
    
    # Keep full disease names for display - no truncation
    comp_data <- comp_data %>%
      arrange(Total)  # Order for proper display
    
    # Adjust margins based on number of selected states
    left_margin <- if(length(selected_states) == 1) 450 else 400
    
    p <- plot_ly(comp_data,
                 x = ~Total,
                 y = ~reorder(Cause, Total),
                 color = ~State,
                 colors = state_colors[selected_states],
                 type = "bar",
                 orientation = "h",
                 text = ~paste0("Deaths: ", Total),
                 textposition = "outside",
                 textfont = list(color = "#ffffff", size = 12),
                 hovertemplate = paste0(
                   "<b>%{y}</b><br>",
                   "State: %{fullData.name}<br>",
                   "Deaths: %{x}<br>",
                   "<extra></extra>"
                 )) %>%
      layout(
        title = list(
          text = paste0("Respiratory Disease Deaths Comparison<br>",
                        "<sub>Regions: ", paste(selected_states, collapse = ", "), 
                        " | Filter: ", case_when(
                          comp_values$disease_filter == "top10" ~ "Top 10 Diseases",
                          comp_values$disease_filter == "bottom10" ~ "Bottom 10 Diseases",
                          TRUE ~ "All Diseases"
                        ), "</sub>"),
          font = list(color = "#ffffff", size = 20)
        ),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        xaxis = list(
          title = list(text = "Number of Deaths", font = list(size = 14)),
          color = "#ffffff",
          gridcolor = "rgba(255,255,255,0.2)",
          tickfont = list(size = 12),
          showgrid = TRUE,
          zeroline = FALSE
        ),
        yaxis = list(
          title = list(
            text = "Disease Category", 
            font = list(size = 14),
            standoff = 20
          ),
          color = "#ffffff",
          tickfont = list(size = 11),
          categoryorder = "total ascending",
          tickmode = "linear",
          automargin = TRUE,
          titlefont = list(color = "#ffffff", size = 14)
        ),
        font = list(color = "#ffffff"),
        legend = list(
          font = list(color = "#ffffff", size = 14),
          bgcolor = "rgba(0,0,0,0.5)",
          bordercolor = "rgba(255,255,255,0.3)",
          borderwidth = 2,
          x = 1.02,
          y = 1,
          xanchor = 'left',
          yanchor = 'top'
        ),
        margin = list(l = left_margin, r = 100, t = 100, b = 80),
        barmode = "group",
        bargap = 0.2,
        bargroupgap = 0.1,
        height = 700
      ) %>%
      config(
        displayModeBar = TRUE,
        modeBarButtonsToRemove = c("pan2d", "select2d", "lasso2d", "autoScale2d"),
        displaylogo = FALSE,
        toImageButtonOptions = list(
          format = "png",
          filename = "respiratory_deaths_comparison",
          height = 700,
          width = 1200,
          scale = 1
        )
      )
    
    return(p)
  })
  
  # Dynamic description based on selection
  output$dynamic_description <- renderUI({
    selected_states <- comp_values$selected_states
    disease_filter <- comp_values$disease_filter
    
    # Create dynamic title and text based on selections
    if(length(selected_states) == 1 && selected_states == "ACT") {
      if(disease_filter == "top10") {
        title <- "ACT Top 10 Respiratory Disease Mortality Analysis"
        text <- "This analysis examines the ten most prevalent respiratory diseases causing mortality in the Australian Capital Territory. The ACT, as a smaller jurisdiction with a population of approximately 460,000, shows distinct patterns in respiratory disease mortality. Urban air quality factors, including particulate matter from vehicle emissions and seasonal bushfire smoke, contribute significantly to respiratory health outcomes. The data reveals concentrated mortality in chronic conditions, reflecting an aging population and lifestyle factors specific to urban environments."
      } else {
        title <- "ACT Bottom 10 Respiratory Disease Mortality Analysis"
        text <- "This analysis focuses on the ten least common respiratory diseases causing mortality in the ACT. These rare conditions often represent specialized medical cases, genetic disorders, or occupational respiratory diseases with very low incidence rates. The small numbers reflect both the ACT's compact population and the effectiveness of preventive healthcare measures. Understanding these rare diseases is crucial for comprehensive respiratory health planning and specialized medical resource allocation in the territory."
      }
    } else if(length(selected_states) == 1 && selected_states == "NSW") {
      if(disease_filter == "top10") {
        title <- "NSW Top 10 Respiratory Disease Mortality Analysis"
        text <- "This analysis examines the ten most significant respiratory diseases causing mortality across New South Wales, Australia's most populous state with over 8 million residents. NSW's diverse geography spans urban centers like Sydney, industrial regions like Newcastle and Wollongong, rural farming areas, and coastal zones. This diversity creates varied respiratory health challenges including urban air pollution, industrial emissions, agricultural dust exposure, and bushfire smoke impacts. The data reflects the scale of respiratory disease burden across this heterogeneous population."
      } else {
        title <- "NSW Bottom 10 Respiratory Disease Mortality Analysis"
        text <- "This analysis examines the ten least common respiratory diseases causing mortality in NSW. Despite the state's large population, these conditions maintain relatively low mortality rates, indicating either effective treatment protocols, rare disease occurrence, or successful public health interventions. The geographic and demographic diversity of NSW means these rare conditions may be distributed across urban and rural populations differently, reflecting varied environmental exposures and healthcare access patterns."
      }
    } else {
      if(disease_filter == "top10") {
        title <- "ACT & NSW Combined Top 10 Respiratory Disease Mortality Comparison"
        text <- "This comparative analysis examines the ten most prevalent respiratory diseases causing mortality across both the Australian Capital Territory and New South Wales. By comparing these neighboring jurisdictions, we can identify regional patterns, healthcare system differences, and environmental factors that influence respiratory health outcomes. The analysis reveals how population density, industrial activity, geographic features, and healthcare infrastructure create distinct respiratory disease profiles between Australia's capital territory and its most populous state."
      } else {
        title <- "ACT & NSW Combined Bottom 10 Respiratory Disease Mortality Comparison"
        text <- "This comparative analysis focuses on the ten least common respiratory diseases causing mortality in both ACT and NSW. Comparing rare diseases between these jurisdictions helps identify whether low mortality rates are due to effective healthcare interventions, environmental factors, or inherent disease rarity. The analysis provides insights into specialized medical capabilities, rare disease management, and the effectiveness of respiratory health policies across different Australian healthcare systems."
      }
    }
    
    div(class = "description-box",
        div(class = "description-title", title),
        p(class = "description-text", text)
    )
  })
  
  # Dynamic analysis boxes based on selection
  output$dynamic_analysis <- renderUI({
    selected_states <- comp_values$selected_states
    disease_filter <- comp_values$disease_filter
    
    if(length(selected_states) == 1 && selected_states == "ACT") {
      if(disease_filter == "top10") {
        # ACT Top 10 Analysis
        fluidRow(
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("city"), 
                         " ",
                         "Urban Respiratory Health"),
                     p(class = "analysis-text",
                       "The ACT's compact urban environment shows ", span("concentrated respiratory disease burden", class = "highlight"), 
                       " primarily affecting chronic conditions. Urban air quality challenges from traffic emissions and seasonal bushfire smoke contribute to elevated rates of chronic obstructive pulmonary disease and lung cancer. The territory's well-developed healthcare system enables early detection and management of these conditions."
                     )
                 )
          ),
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("chart-bar"), 
                         " ",
                         "Mortality Patterns"),
                     p(class = "analysis-text",
                       "ACT mortality data reveals ", span("age-related respiratory conditions", class = "highlight"), 
                       " dominating the top causes of death. The territory's aging population and lifestyle factors contribute to higher rates of chronic lower respiratory diseases and lung malignancies. Seasonal variations in air quality, particularly during bushfire periods, significantly impact respiratory health outcomes."
                     )
                 )
          )
        )
      } else {
        # ACT Bottom 10 Analysis
        fluidRow(
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("search"), 
                         " ",
                         "Rare Disease Management"),
                     p(class = "analysis-text",
                       "The ACT's comprehensive healthcare system effectively manages ", span("rare respiratory conditions", class = "highlight"), 
                       " through specialized medical services. Low mortality rates in uncommon diseases reflect both the territory's small population and excellent access to tertiary healthcare facilities. These conditions often require specialized treatment protocols and multidisciplinary care approaches."
                     )
                 )
          ),
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("microscope"), 
                         " ",
                         "Specialized Care Impact"),
                     p(class = "analysis-text",
                       "The presence of ", span("advanced medical facilities", class = "highlight"), 
                       " in the ACT enables effective management of rare respiratory diseases. Low mortality numbers in these conditions demonstrate the effectiveness of early intervention, specialized treatments, and the territory's capacity to handle complex medical cases despite its smaller population base."
                     )
                 )
          )
        )
      }
    } else if(length(selected_states) == 1 && selected_states == "NSW") {
      if(disease_filter == "top10") {
        # NSW Top 10 Analysis
        fluidRow(
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("industry"), 
                         " ",
                         "Industrial & Environmental Impact"),
                     p(class = "analysis-text",
                       "NSW's diverse industrial landscape creates ", span("varied respiratory health challenges", class = "highlight"), 
                       " across different regions. Coal mining areas, steel production centers, and major urban zones each contribute distinct patterns of respiratory disease. The state's large rural areas also face agricultural dust exposure and bushfire smoke impacts, creating a complex respiratory health profile."
                     )
                 )
          ),
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("users"), 
                         " ",
                         "Population Scale Effects"),
                     p(class = "analysis-text",
                       "With over 8 million residents, NSW shows ", span("substantial absolute numbers", class = "highlight"), 
                       " in respiratory disease mortality. The state's geographic diversity means urban pollution in Sydney, industrial emissions in Newcastle and Wollongong, and rural environmental factors all contribute to the overall respiratory disease burden, creating complex epidemiological patterns."
                     )
                 )
          )
        )
      } else {
        # NSW Bottom 10 Analysis
        fluidRow(
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("map-marked-alt"), 
                         " ",
                         "Geographic Distribution"),
                     p(class = "analysis-text",
                       "Rare respiratory diseases in NSW show ", span("geographic clustering patterns", class = "highlight"), 
                       " reflecting varied environmental exposures and healthcare access. Rural and remote areas may have different rare disease profiles compared to urban centers, influenced by occupational exposures, environmental factors, and proximity to specialized medical services."
                     )
                 )
          ),
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("hospital"), 
                         " ",
                         "Healthcare System Capacity"),
                     p(class = "analysis-text",
                       "NSW's extensive healthcare network enables ", span("effective rare disease management", class = "highlight"), 
                       " across diverse populations. The low mortality rates in uncommon conditions reflect both successful treatment protocols and the state's capacity to provide specialized care. Regional variations in healthcare access may influence outcomes for these rare conditions."
                     )
                 )
          )
        )
      }
    } else {
      if(disease_filter == "top10") {
        # Both Regions Top 10 Analysis
        fluidRow(
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("balance-scale"), 
                         " ",
                         "Regional Comparison Insights"),
                     p(class = "analysis-text",
                       "Comparing ACT and NSW reveals ", span("distinct regional patterns", class = "highlight"), 
                       " in respiratory disease mortality. NSW typically shows higher absolute numbers due to population size, while ACT may show different rate patterns due to urban concentration and demographic differences. Environmental factors like bushfire exposure affect both regions but with varying intensity and frequency."
                     )
                 )
          ),
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("wind"), 
                         " ",
                         "Environmental Health Factors"),
                     p(class = "analysis-text",
                       "Both regions face ", span("shared environmental challenges", class = "highlight"), 
                       " including seasonal bushfire smoke, urban air pollution, and climate-related respiratory impacts. However, NSW's industrial diversity and larger rural areas create additional exposure patterns not seen in the ACT. These environmental differences contribute to varying respiratory disease profiles between the regions."
                     )
                 )
          )
        )
      } else {
        # Both Regions Bottom 10 Analysis
        fluidRow(
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("clipboard-list"), 
                         " ",
                         "Rare Disease Comparison"),
                     p(class = "analysis-text",
                       "Comparing rare respiratory diseases between ACT and NSW reveals ", span("healthcare system effectiveness", class = "highlight"), 
                       " in managing uncommon conditions. Both regions show low mortality rates for rare diseases, but NSW's larger population may reveal patterns not visible in ACT data. This comparison helps identify best practices in rare disease management."
                     )
                 )
          ),
          column(6,
                 div(class = "analysis-box",
                     div(class = "analysis-title", 
                         icon("network-wired"), 
                         " ",
                         "Healthcare Policy Insights"),
                     p(class = "analysis-text",
                       "The similarity in rare disease management outcomes suggests ", span("effective inter-jurisdictional coordination", class = "highlight"), 
                       " in Australian healthcare. Both ACT and NSW benefit from national health policies and specialist networks that ensure consistent care quality for rare respiratory conditions, regardless of geographic boundaries or population size differences."
                     )
                 )
          )
        )
      }
    }
  })
}

shinyApp(ui, server)