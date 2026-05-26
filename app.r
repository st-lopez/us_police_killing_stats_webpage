library(ggplot2)
library(gapminder)
library(shiny)
library(dplyr)
library(leaflet)
library(httr)
library(jsonlite)
library(lubridate)
library(bslib)
library(DT)
library(plotly)

# Load data
data <- read.csv("./PoliceKillingsUS.csv")
city_data <- read.csv("./full_citydata.csv")


data <- data[-285, ]# there were some problems with canyon city, because its written in spanish and r doesnt understand it, ill delete that entry
data$date <- as.Date(data$date, format = "%d/%m/%Y")
# Extract the year for later merge
data$year <- year(data$date)


# all city names and states are in lower case in info data, ill adjust it here
data$city <- tolower(data$city) 
city_data$state <- toupper(city_data$state)



# there are rows with just the coordinates but no population or year data, I want to include them too


data_with_year <- city_data[!is.na(city_data$year), ]
data_without_year <- city_data[is.na(city_data$year), ]




merged_with_year <- merge(data, data_with_year, by = c("city", "state", "year"))





# Merge rows without year using only "city" and "state"
merged_without_year <- merge(data, data_without_year, by = c("city", "state"))




merged_without_year <- merged_without_year[, -which(names(merged_without_year) == "year.y")]
merged_without_year <- merged_without_year %>% rename(year = year.x)



# Combine the results
data <- rbind(merged_with_year, merged_without_year)




data <- data[, -which(names(data) == "year")]


data <- data[order(data$date), ] # sort by date


colSums(is.na(data)) # there are some empty entries from merging with city_data dataset and in age column
# I will not remove them because there are still some insights we can get out of these entries

# remove id column and reaarange row indices
data <- data[, !names(data) %in% "id"]
rownames(data) <- NULL



data <- data %>%
  mutate(
    race = case_when(
      race == "A" ~ "Asian",
      race == "W" ~ "White",
      race == "H" ~ "Hispanic",
      race == "B" ~ "Black",
      race == "O" ~ "Other",
      race == "N" ~ "Native American",
      TRUE ~ race  # Keep the original value if it doesn't match any of the above
    )
  )


data




data <- data %>%
  mutate(
    year = lubridate::year(date),
    month = format(as.Date(date), "%Y-%m")  # Month-Year format for trends
  )

data$week_start <- floor_date(data$date, unit = "week")  # Get the start of the week for each date
unique_weeks <- sort(unique(data$week_start))  # Extract unique weeks



# Define UI
ui <- navbarPage(
  
  theme = bs_theme(version = 3, bootswatch = "cyborg"),
  tags$audio(
    src = "mahler_symphony_5.mp3",  
    autoplay = TRUE,         # Automatically start playing
    loop = TRUE,             # Loop indefinitely
    style = "display:none;"  # Hides the player from view
  ),
  
  tabPanel(
    "Overview",
    fluidPage(
      fluidRow(
        column(12,
               tags$h4("Every name is a story, every story is a tragedy.", style = "font-family: 'Courier New';"),
               p("This application explores incidents of police killings in the USA using data that covers various demographic, behavioral, and situational factors."),
               p("The dataset includes details about the victim’s race, age, gender, whether they were armed, their behavior during the incident, and the presence of body cameras.")
        )
      )
    ),
    fluidRow(
      column(12,
             h4("Explore Further"),
             p("Use the tabs above to explore detailed data visualizations, trends, and insights by demographics, geography, and other factors.")
      )
    ),
    fluidRow(
      column(12,
             h4("Dataset"),
             DTOutput("data_table")
      )
    )
  ),
  tabPanel("Data Summary",
           fluidRow(
             column(12,
                    h3("Key Insights"),
                    tags$ul(
                      tags$li(uiOutput("total_incidents")),
                      tags$li(uiOutput("incident_months")),
                      tags$li(uiOutput("mental_pct")),
                      tags$li(uiOutput("non_fleeing_pct"))
                    )
             )
           ),
           fluidRow(
             column(6,
                    h3("Distribution of Armed/Unarmed victims"),
                    plotOutput("armedPlot")
             ),
             column(6,
                    h3("Gender Distribution"),
                    plotOutput("genderPlot")
             )
           ),
           
           br(),
           br(),
           h3("Race Distribution"),
           fluidRow(
             column(4, 
                    selectizeInput(
                      "race_select", 
                      "Select race(s):", 
                      choices = data %>% distinct(race) %>% pull(race),  # Get distinct races as a vector
                      multiple = TRUE,
                      selected = data %>% distinct(race) %>% pull(race)  # Set default to all races
                    ),
                    p("According to this plot, white people commit most of the crimes, then goes black and hispanic. The reaon to this might be in bigger number of white people in the country compared to other races")),
             column(8, 
                    plotOutput("racePlot")
             )
             
           ),
           br(),
           h3("Camera Impact on Armed Status and Attack Level"),
           fluidPage(
             fluidRow(
               column(8,  # This column contains the plots
                      fluidRow(
                        column(6, plotOutput("fleeing_plot")),
                        column(6, plotOutput("attack_plot"))
                      )
               ),
               column(4,  # This column contains the sidebar
                      wellPanel(
                        selectInput(
                          inputId = "camera_status",
                          label = "Select Camera Status:",
                          choices = c("Camera On" = TRUE, "Camera Off" = FALSE),
                          selected = TRUE
                        ),
                        p("Judging by these graphs, whether the camera was off or on did not impact these metrics of the report that I was expecting to be affected the most. This means the officers were probably writing unbiased reports.")
                      )
               )
             )
           ))
  
  ,
  tabPanel("Geographical Analysis",
           # Generate unique months in the data for the slider
           
           fluidRow(
             # Column for the animated map with the slider
             column(6,
                    h3("Animated Map: Incident Locations Every Week"),
                    leafletOutput("animated_map", height = "400px"),
                    sliderInput(
                      inputId = "week_animation",
                      label = "Select Week:",
                      min = min(unique_weeks),
                      max = max(unique_weeks),
                      value = min(unique_weeks),
                      step = 7,
                      animate = animationOptions(interval = 1500, loop = TRUE)
                    )
             ),
             
             # Column for the static map (always showing incidents)
             column(6,
                    h3("Static Map: All Incident Locations"),
                    leafletOutput("map", height = "400px"),
                    selectInput(
                      "race_filter",
                      "Filter by Race:",
                      choices = c("All", unique(data$race)),
                      selected = "All"
                    ),
                    selectInput(
                      "armed_filter",
                      "Filter by armed Type:",
                      choices = c("All", unique(data$armed)),
                      selected = "All"
                    ),
                    p("Use the controls above to filter incidents by race or armed type.")
             )
           ),
           fluidRow(
             column(
               12,
               h3("Urban vs. Rural Incidents"),
               leafletOutput("urban_rural_map", height = "500px")
             )
           ),
           
           
           
           
           # Plots for top state and city
           h3("Top States and Cities with Highest Concentration of Incidents"),
           fluidRow(
             column(6, plotlyOutput("top_states_plot")),  # Plot for Top States
             column(6, plotlyOutput("top_cities_plot"))   # Plot for Top Cities
           )
  )
)







# Define server logic
server <- function(input, output, session) {
  
  
  
  
  output$mental_pct <- renderUI({
    mental <- data %>% filter(signs_of_mental_illness == "TRUE") %>% nrow()
    total <- nrow(data)
    HTML(paste0("Approximately ", 
                "<span style='color: red; font-weight: bold;'>", round(mental / total * 100),'%', "</span>",
                " of victims had mental health issues."
    ))
  })
  
  
  
  
  
  
  output$total_incidents <- renderUI({
    non_fleeing <- data %>% filter(flee == "Not fleeing") %>% nrow()
    total <- nrow(data)
    percentage <- non_fleeing / total * 100
    HTML(paste0(
      "The total amount of incidents recorded is ",
      "<span style='color: red; font-weight: bold;'>", nrow(data), "</span>"
    ))
  })
  
  
  
  
  
  
  output$incident_months <- renderUI({
    # Find the top 3 months with the most incidents
    most_incidents_by_month <- data %>%
      mutate(month = format(as.Date(date), "%B %Y")) %>%  # Convert to full month-year format
      count(month) %>%
      arrange(desc(n)) %>%
      slice(1:3)  # Select the top 3 months
    
    # Format the output as a list of months with counts
    formatted_months <- paste(
      sprintf(
        "<li><span style='color: red; font-weight: bold;'>%s</span>: %d incidents</li>",
        most_incidents_by_month$month, most_incidents_by_month$n
      ),
      collapse = ""
    )
    
    # Render as HTML
    HTML(
      paste0(
        "Months with the most amount of killings are: <ul>",
        formatted_months,
        "</ul>"
      )
    )
  })
  
  
  
  
  
  
  
  output$non_fleeing_pct <- renderUI({
    non_fleeing <- data %>% filter(flee == "Not fleeing") %>% nrow()
    total <- nrow(data)
    percentage <- non_fleeing / total * 100
    HTML(paste0(
      "<span style='color: red; font-weight: bold;'>", round(percentage, 0),'%', "</span>",
      " of victims were not fleeing."
    ))
  })
  
  
  
  
  
  # Data Table
  output$data_table <- renderDT({
    datatable(
      data,
      options = list(
        pageLength = 10,
        scrollX = TRUE,  
        searchable = TRUE,
        columnDefs = list(list(
          targets = "_all",  # Applies to all columns
          createdCell = JS("function(td, cellData, rowData, row, col) {
          $(td).css('color', 'red');  // Makes the text red
        }")
        ))
      ),
      rownames = FALSE
    )
  })
  
  
  
  output$map <- renderLeaflet({
    filtered_data <- data %>%
      filter(
        (race == input$race_filter | input$race_filter == "All"),
        (armed == input$armed_filter | input$armed_filter == "All")
      )
    leaflet(data = filtered_data) %>% 
      addTiles(options = providerTileOptions(noWrap = TRUE)) %>%
      addMarkers(
        lng = ~lng, lat = ~lat,
        popup = ~paste("<b>Name:</b>", name, "<br><b>City:</b>", city, 
                       "<br><b>State:</b>", state, "<br><b>Race:</b>", race),
        clusterOptions = markerClusterOptions()
      )
  })
  
  
  
  output$armedPlot <- renderPlot({
    # Create 'Other' category for types occurring fewer than 100 times
    armed_data <- data %>%
      count(armed, name = "count") %>%
      mutate(armed = ifelse(count < 100, "Other", armed)) %>%
      group_by(armed) %>%
      summarise(count = sum(count), .groups = "drop")
    
    # Plot for armed/unarmed distribution
    armed_plot <- armed_data %>%
      ggplot(aes(x = reorder(armed, -count), y = count, fill = armed)) +
      geom_bar(stat = "identity") +
      labs(
        title = "Armed/Unarmed Distribution",
        x = "armed Type or Unarmed",
        y = "Count"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    armed_plot
  })
  
  
  output$genderPlot <- renderPlot({
    # Gender distribution plot
    gender_plot <- data %>%
      count(gender, name = "count") %>%
      ggplot(aes(x = reorder(gender, -count), y = count, fill = gender)) +
      geom_bar(stat = "identity") +
      labs(
        title = "Gender Distribution",
        x = "Gender",
        y = "Count"
      ) +
      theme_minimal()
    
    gender_plot
  })
  
  output$racePlot <- renderPlot({
    
    # Filter the dataset based on selected races
    df_filtered <- filter(data, race %in% input$race_select)
    
    # Create the bar plot using geom_bar(), counting occurrences of races
    race_plot <- df_filtered %>%
      ggplot(aes(x = reorder(race, -table(race))), fill = race) +
      geom_bar(stat = "count") +  # stat_count is default, but specifying it can help
      labs(x = "Race", y = "Count") +
      theme_minimal()
    
    # Return the plot object
    race_plot
  })
  
  # Reactive data based on camera selection
  filtered_data <- reactive({
    data %>%
      filter(body_camera == as.logical(input$camera_status))
  })
  
  # Plot for fleeing
  output$fleeing_plot <- renderPlot({
    filtered_data() %>%
      count(flee) %>%
      ggplot(aes(x = flee, y = n, fill = flee)) +
      geom_bar(stat = "identity") +
      labs(
        title = "Fleeing Status Based on Camera",
        x = "Fleeing Status",
        y = "Count"
      ) +
      theme_minimal()
  })
  
  # Plot for attack levels
  output$attack_plot <- renderPlot({
    filtered_data() %>%
      count(threat_level) %>%
      ggplot(aes(x = threat_level, y = n, fill = threat_level)) +
      geom_bar(stat = "identity") +
      labs(
        title = "Threat Level Based on Camera",
        x = "Threat Level",
        y = "Count"
      ) +
      theme_minimal()})
  
  
  
  # Render the animated map
  output$animated_map <- renderLeaflet({
    req(input$week_animation)  # Ensure the input value is available
    
    # Filter data for the selected week
    selected_week <- input$week_animation
    filtered_data <- data %>%
      filter(week_start == selected_week)  # Filter by the selected week
    
    # Create the map for the selected week
    leaflet(data = filtered_data) %>%
      addTiles(options = providerTileOptions(noWrap = TRUE)) %>%
      addCircleMarkers(
        lng = ~lng, lat = ~lat,
        popup = ~paste(
          "<b>Name:</b>", name, 
          "<br><b>Date:</b>", date, 
          "<br><b>City:</b>", city, 
          "<br><b>State:</b>", state
        ),
        color = "blue",
        radius = 5
      )
  })
  
  output$urban_rural_map <- renderLeaflet({
    if (!"urban_rural" %in% colnames(data)) {
      data <- data %>%
        mutate(
          urban_rural = ifelse(population > 50000, "Urban", "Rural")
        )
    }
    
    leaflet(data = data) %>%
      addTiles() %>%
      addCircleMarkers(
        lng = ~lng, lat = ~lat,
        popup = ~paste("<b>Area:</b>", urban_rural, "<br><b>City:</b>", city),
        color = ~ifelse(urban_rural == "Urban", "purple", "orange"),
        radius = 5
      )
  })
  
  
  
  output$map <- renderLeaflet({
    filtered_data <- data %>%
      filter(
        (race == input$race_filter | input$race_filter == "All"),
        (armed == input$armed_filter | input$armed_filter == "All")
      ) %>%
      filter(!is.na(lng), !is.na(lat))
    
    leaflet(data = filtered_data) %>%
      addTiles(options = providerTileOptions(noWrap = TRUE)) %>%
      addMarkers(
        lng = ~lng, lat = ~lat,
        popup = ~paste("<b>Name:</b>", name, "<br><b>City:</b>", city, 
                       "<br><b>State:</b>", state, "<br><b>Race:</b>", race),
        clusterOptions = markerClusterOptions()
      )
  })
  
  # Render Top States Plot (Interactive)
  output$top_states_plot <- renderPlotly({
    top_states <- data %>%
      group_by(state) %>%
      summarise(incidents = n()) %>%
      arrange(desc(incidents)) %>%
      head(10)  # Top 10 states
    
    plot_ly(
      top_states,
      x = ~state,
      y = ~incidents,
      type = "bar",
      name = "Incidents",
      marker = list(color = "skyblue")
    ) %>%
      layout(
        title = "Top States with Highest Concentration of Incidents",
        xaxis = list(title = "State"),
        yaxis = list(title = "Number of Incidents"),
        barmode = "group"
      )
  })
  
  # Render Top Cities Plot (Interactive)
  output$top_cities_plot <- renderPlotly({
    top_cities <- data %>%
      group_by(city) %>%
      summarise(incidents = n()) %>%
      arrange(desc(incidents)) %>%
      head(10)  # Top 10 cities
    
    plot_ly(
      top_cities,
      x = ~city,
      y = ~incidents,
      type = "bar",
      name = "Incidents",
      marker = list(color = "lightgreen")
    ) %>%
      layout(
        title = "Top Cities with Highest Concentration of Incidents",
        xaxis = list(title = "City"),
        yaxis = list(title = "Number of Incidents"),
        barmode = "group"
      )
  })
  
  
  
}


# Run the app
shinyApp(ui = ui, server = server)