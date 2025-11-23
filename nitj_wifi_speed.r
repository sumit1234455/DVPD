# ---
# Title: NITJ WiFi Speed Analysis
# Author: [Your Name]
# Date: 2025-11-10
# Description: This R script loads, cleans, and analyzes the NITJ WiFi speed
#              dataset to identify patterns and generate visualizations.
#              (Version 4: Added janitor for robust name cleaning)
# ---

# 1. SETUP
# ---
# Install packages if you don't have them (run this line once)
# install.packages(c("tidyverse", "lubridate", "janitor"))

# Load libraries
library(tidyverse)
library(lubridate)
library(janitor) # For the clean_names() function

# Set a theme for all plots
theme_set(theme_minimal())

# 2. LOAD AND CLEAN DATA
# ---
# Load the dataset
file_path <- "~/Desktop/dvpdass/Mini_Project_Rittik_Ganchaudhuri_23103123/nitj_wifi_speed_dataset.csv"
wifi_data <- read_csv(file_path)

# Print the first few rows to inspect
print(head(wifi_data))

# Clean the data
wifi_data_clean <- wifi_data %>%
  clean_names() %>%
  mutate(
    spot_location = gsub('"', '', spot_location, fixed = TRUE),
    datetime = mdy_hm(paste(date, time)),
    hour_of_day = hour(datetime)
  ) %>%
  select(-date, -time) %>%
  mutate(
    d_speed_mbps = as.numeric(gsub(",", "", d_speed_mbps)),
    u_speed_mbps = as.numeric(gsub(",", "", u_speed_mbps)),
    pk_loss_percent = as.numeric(gsub(",", "", pk_loss_percent))
  ) %>%
  drop_na(d_speed_mbps, u_speed_mbps) %>%
  filter(
    d_speed_mbps < 1000,
    u_speed_mbps < 1000
  )

# View structure
print(str(wifi_data_clean))
print(paste("Total records after cleaning:", nrow(wifi_data_clean)))

# 3. EXPLORATORY DATA ANALYSIS (EDA)
# ---

# Summary stats
print("Overall Summary Statistics (Post-Cleaning):")
print(summary(wifi_data_clean[, c("d_speed_mbps", "u_speed_mbps", "pk_loss_percent")]))

# ---
# Plot 1: Distribution of Download Speeds
# ---
hist_d_speed <- ggplot(wifi_data_clean, aes(x = d_speed_mbps)) +
  geom_histogram(binwidth = 2, fill = "dodgerblue", color = "black") +
  labs(title = "Distribution of WiFi Download Speeds",
       x = "Download Speed (mbps)",
       y = "Frequency")
print(hist_d_speed)
ggsave("plot_1_histogram.png", hist_d_speed, width = 8, height = 5)

# ---
# Plot 2: Download Speed by Location (Boxplot)
# ---
box_d_speed_location <- ggplot(wifi_data_clean, aes(x = spot_location, y = d_speed_mbps)) +
  geom_boxplot(fill = "dodgerblue") +
  coord_flip() +
  labs(title = "Download Speed by Location",
       x = "Location",
       y = "Download Speed (mbps)")
print(box_d_speed_location)
ggsave("plot_2_box_location.png", box_d_speed_location, width = 8, height = 5)

# ---
# Plot 3: Average Download Speed by Location (Bar Chart)
# ---
avg_speed_location <- wifi_data_clean %>%
  group_by(spot_location) %>%
  summarise(avg_d_speed = mean(d_speed_mbps))

bar_avg_speed <- ggplot(avg_speed_location, aes(x = reorder(spot_location, avg_d_speed), y = avg_d_speed)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  coord_flip() +
  labs(title = "Average Download Speed by Location",
       x = "Location",
       y = "Average Download Speed (mbps)")
print(bar_avg_speed)
ggsave("plot_3_bar_location.png", bar_avg_speed, width = 8, height = 5)

# ---
# Plot 4: Average Download Speed by Hour of Day
# ---
avg_speed_hour <- wifi_data_clean %>%
  group_by(hour_of_day) %>%
  summarise(avg_d_speed = mean(d_speed_mbps))

line_speed_hour <- ggplot(avg_speed_hour, aes(x = hour_of_day, y = avg_d_speed)) +
  geom_line(color = "red", size = 1) +
  geom_point(color = "red") +
  scale_x_continuous(breaks = seq(0, 23)) +
  labs(title = "Average Download Speed by Hour of Day",
       x = "Hour of Day (0-23)",
       y = "Average Download Speed (mbps)")
print(line_speed_hour)
ggsave("plot_4_line_hour.png", line_speed_hour, width = 8, height = 5)

# ---
# Plot 5: Download vs Upload Speed
# ---
scatter_d_vs_u <- ggplot(wifi_data_clean, aes(x = d_speed_mbps, y = u_speed_mbps)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_smooth(method = "lm", color = "black") +
  labs(title = "Download Speed vs Upload Speed",
       x = "Download Speed (mbps)",
       y = "Upload Speed (mbps)")
print(scatter_d_vs_u)
ggsave("plot_5_scatter_d_vs_u.png", scatter_d_vs_u, width = 8, height = 5)

# ---
# Plot 6: Download vs Packet Loss
# ---
scatter_d_vs_loss <- ggplot(wifi_data_clean, aes(x = pk_loss_percent, y = d_speed_mbps)) +
  geom_point(alpha = 0.6, color = "orange") +
  labs(title = "Download Speed vs Packet Loss",
       x = "Packet Loss (%)",
       y = "Download Speed (mbps)")
print(scatter_d_vs_loss)
ggsave("plot_6_scatter_d_vs_loss.png", scatter_d_vs_loss, width = 8, height = 5)

print("--- Analysis Complete ---")
print("Graphs saved successfully.")

# -------------------------------------------------------------
# 7. SHINY DASHBOARD (New Section Added)
# -------------------------------------------------------------

# Install if missing:
# install.packages(c("shiny", "shinydashboard", "DT"))

library(shiny)
library(shinydashboard)
library(DT)

# -------------------------------------------------------------
# Dashboard UI
# -------------------------------------------------------------
ui <- dashboardPage(
  dashboardHeader(title = "NITJ WiFi Speed Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("Visualizations", tabName = "visuals", icon = icon("chart-line")),
      menuItem("Interactive Filters", tabName = "interactive", icon = icon("sliders-h"))
    )
  ),
  
  dashboardBody(
    tabItems(
      
      # ---------------------------------------------------------
      # TAB 1: OVERVIEW
      # ---------------------------------------------------------
      tabItem(
        tabName = "overview",
        
        fluidRow(
          valueBox(nrow(wifi_data_clean), "Total Records", icon = icon("database"), color = "blue", width = 4),
          valueBox(length(unique(wifi_data_clean$spot_location)), "Unique Locations", icon = icon("map-marker"), color = "green", width = 4),
          valueBox(round(mean(wifi_data_clean$d_speed_mbps), 2), "Avg Download Speed", icon = icon("download"), color = "purple", width = 4)
        ),
        
        box(
          title = "Summary Statistics",
          width = 12,
          solidHeader = TRUE,
          DTOutput("summary_table")
        )
      ),
      
      # ---------------------------------------------------------
      # TAB 2: STATIC VISUALIZATIONS
      # ---------------------------------------------------------
      tabItem(
        tabName = "visuals",
        fluidRow(
          box(title = "Histogram of Download Speeds", width = 6, plotOutput("hist_plot")),
          box(title = "Download Speed by Location", width = 6, plotOutput("box_plot"))
        ),
        fluidRow(
          box(title = "Average Download Speed by Location", width = 6, plotOutput("bar_plot")),
          box(title = "Download Speed by Hour", width = 6, plotOutput("hour_plot"))
        ),
        fluidRow(
          box(title = "Download vs Upload", width = 6, plotOutput("d_vs_u_plot")),
          box(title = "Download Speed vs Packet Loss", width = 6, plotOutput("d_vs_loss_plot"))
        )
      ),
      
      # ---------------------------------------------------------
      # TAB 3: INTERACTIVE ANALYSIS
      # ---------------------------------------------------------
      tabItem(
        tabName = "interactive",
        
        fluidRow(
          box(
            width = 4,
            title = "Filters",
            selectInput("loc_filter", "Select Location:",
                        choices = c("All", sort(unique(wifi_data_clean$spot_location))),
                        selected = "All"),
            sliderInput("speed_filter", "Download Speed Range:",
                        min = min(wifi_data_clean$d_speed_mbps),
                        max = max(wifi_data_clean$d_speed_mbps),
                        value = c(min(wifi_data_clean$d_speed_mbps),
                                  max(wifi_data_clean$d_speed_mbps)))
          ),
          
          box(
            width = 8,
            title = "Filtered Scatter Plot (Download vs Upload)",
            plotOutput("interactive_plot")
          )
        )
      )
    )
  )
)

# -------------------------------------------------------------
# Server Logic
# -------------------------------------------------------------
server <- function(input, output) {
  
  # Summary Stats Table
  output$summary_table <- renderDT({
    summary_df <- summary(wifi_data_clean[, c("d_speed_mbps", "u_speed_mbps", "pk_loss_percent")])
    datatable(as.data.frame(summary_df))
  })
  
  output$hist_plot <- renderPlot({ hist_d_speed })
  output$box_plot  <- renderPlot({ box_d_speed_location })
  output$bar_plot  <- renderPlot({ bar_avg_speed })
  output$hour_plot <- renderPlot({ line_speed_hour })
  output$d_vs_u_plot <- renderPlot({ scatter_d_vs_u })
  output$d_vs_loss_plot <- renderPlot({ scatter_d_vs_loss })
  
  # Interactive filtered data
  filtered_data <- reactive({
    data <- wifi_data_clean
    
    if (input$loc_filter != "All") {
      data <- data %>% filter(spot_location == input$loc_filter)
    }
    
    data <- data %>% filter(
      d_speed_mbps >= input$speed_filter[1],
      d_speed_mbps <= input$speed_filter[2]
    )
    
    return(data)
  })
  
  # Interactive plot
  output$interactive_plot <- renderPlot({
    ggplot(filtered_data(), aes(x = d_speed_mbps, y = u_speed_mbps)) +
      geom_point(alpha = 0.7, color = "blue") +
      geom_smooth(method = "lm", color = "black") +
      labs(
        title = "Download vs Upload (Filtered)",
        x = "Download Speed (Mbps)",
        y = "Upload Speed (Mbps)"
      )
  })
}

# -------------------------------------------------------------
# Run the Dashboard
# -------------------------------------------------------------
shinyApp(ui = ui, server = server)
