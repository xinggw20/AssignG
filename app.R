# --- 1. Load Libraries ---
library(shiny)
library(shinythemes) # For a clean theme
library(ggplot2)
library(dplyr)
library(DT) # For interactive tables
library(readr) # For reading CSV

# --- 2. Load Data ---
# Load the pre-cleaned data provided by the user
# Assumes "prizes_clean.csv" is in the same folder as this app.R file.
data_file <- "prizes_clean.csv"

if (!file.exists(data_file)) {
  stop(paste("Error: Data file not found.",
             "Please make sure 'prizes_clean.csv' is in the same directory as app.R"))
}

prizes_clean <- read_csv(data_file, show_col_types = FALSE)


# --- 3. Create Filter Lists ---
# Create lists for dropdown menus
prize_list <- prizes_clean %>%
  distinct(prize_name) %>%
  arrange(prize_name) %>%
  pull(prize_name)
prize_list <- c("All", prize_list)

gender_list <- prizes_clean %>%
  distinct(gender) %>%
  filter(!is.na(gender), gender != "unknown") %>%
  arrange(gender) %>%
  pull(gender)
gender_list <- c("All", gender_list)

role_list <- prizes_clean %>%
  distinct(person_role) %>%
  filter(!is.na(person_role)) %>%
  arrange(person_role) %>%
  pull(person_role)
role_list <- c("All", role_list)


# --- 4. UI Definition ---
ui <- fluidPage(
  theme = shinytheme("flatly"),
  
  # Application title
  titlePanel("TidyTuesday: Literary Prizes Explorer"),
  
  # Main layout
  navbarPage(
    "Analysis",
    
    # --- Tab 1: Overview & Data Table ---
    tabPanel(
      "Data Explorer",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          h4("Filter Data"),
          p("Select filters to apply to the data table."),
          
          # Filter: Prize Name
          selectInput(
            "prize_filter",
            "Prize Name:",
            choices = prize_list,
            selected = "All"
          ),
          
          # Filter: Year
          sliderInput(
            "year_filter",
            "Year Range:",
            min = min(prizes_clean$prize_year, na.rm = TRUE),
            max = max(prizes_clean$prize_year, na.rm = TRUE),
            value = c(min(prizes_clean$prize_year, na.rm = TRUE), 
                      max(prizes_clean$prize_year, na.rm = TRUE)),
            step = 1,
            sep = ""
          ),
          
          # Filter: Gender
          selectInput(
            "gender_filter",
            "Gender:",
            choices = gender_list,
            selected = "All"
          ),
          
          # Filter: Role
          selectInput(
            "role_filter",
            "Role (e.g., Winner):",
            choices = role_list,
            selected = "All"
          )
        ),
        
        # Main panel for the data table
        mainPanel(
          width = 9,
          h3("Filtered Prize Data"),
          p("The table below updates based on your filters. 
            Note: 'Unknown' values in the original data have been converted to 'NA' or specific categories."),
          hr(),
          DTOutput("data_table")
        )
      )
    ),
    
    # --- Tab 2: Demographics ---
    tabPanel(
      "Demographics",
      fluidRow(
        # Filters for this tab
        column(
          3,
          wellPanel(
            h4("Filters"),
            p("These filters apply only to the plots on this page."),
            # Filter: Prize Name
            selectInput(
              "demo_prize_filter",
              "Prize Name:",
              choices = prize_list,
              selected = "All"
            )
          )
        ),
        
        # Plots
        column(
          9,
          fluidRow(
            column(6,
                   h4("Gender Distribution"),
                   plotOutput("gender_plot")
            ),
            column(6,
                   h4("UK Residence Status"),
                   plotOutput("residence_plot")
            )
          ),
          fluidRow(
            column(12,
                   h4("Ethnicity (Macro-category)"),
                   plotOutput("ethnicity_plot")
            )
          )
        )
      )
    ),
    
    # --- Tab 3: Education ---
    tabPanel(
      "Education",
      fluidRow(
        # Filters for this tab
        column(
          3,
          wellPanel(
            h4("Filters"),
            p("These filters apply only to the plots on this page."),
            # Filter: Prize Name
            selectInput(
              "edu_prize_filter",
              "Prize Name:",
              choices = prize_list,
              selected = "All"
            )
          )
        ),
        
        # Plots
        column(
          9,
          fluidRow(
            column(6,
                   h4("Top 10 Degree Fields"),
                   plotOutput("field_plot")
            ),
            column(6,
                   h4("Top 10 Degree Institutions"),
                   plotOutput("institution_plot")
            )
          )
        )
      )
    )
  )
)


# --- 5. Server Logic ---
server <- function(input, output, session) {
  
  # --- Reactive Data for Tab 1 ---
  filtered_data <- reactive({
    data <- prizes_clean
    
    # Apply Prize filter
    if (input$prize_filter != "All") {
      data <- data %>% filter(prize_name == input$prize_filter)
    }
    
    # Apply Year filter
    data <- data %>% 
      filter(prize_year >= input$year_filter[1] & prize_year <= input$year_filter[2])
    
    # Apply Gender filter
    if (input$gender_filter != "All") {
      data <- data %>% filter(gender == input$gender_filter)
    }
    
    # Apply Role filter
    if (input$role_filter != "All") {
      data <- data %>% filter(person_role == input$role_filter)
    }
    
    return(data)
  })
  
  # --- Tab 1 Output: Data Table ---
  output$data_table <- renderDT({
    datatable(
      filtered_data(),
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        autoWidth = TRUE
      ),
      rownames = FALSE,
      filter = 'top' # Add column filters
    )
  })
  
  # --- Reactive Data for Tab 2 ---
  demo_data <- reactive({
    data <- prizes_clean
    if (input$demo_prize_filter != "All") {
      data <- data %>% filter(prize_name == input$demo_prize_filter)
    }
    return(data)
  })
  
  # --- Tab 2 Outputs ---
  
  # Gender Plot
  output$gender_plot <- renderPlot({
    plot_data <- demo_data() %>%
      filter(gender %in% c("man", "woman")) %>% # Focus on known binary genders
      count(gender)
    
    if (nrow(plot_data) == 0) {
      return(ggplot() + labs(title = "No data available."))
    }
    
    ggplot(plot_data, aes(x = gender, y = n, fill = gender)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = n), vjust = -0.5) +
      scale_fill_manual(values = c("man" = "#0072B2", "woman" = "#E69F00")) +
      labs(x = "Gender", y = "Count") +
      theme_minimal()
  })
  
  # Residence Plot
  output$residence_plot <- renderPlot({
    plot_data <- demo_data() %>%
      filter(!is.na(uk_residence)) %>%
      count(uk_residence)
    
    if (nrow(plot_data) == 0) {
      return(ggplot() + labs(title = "No data available."))
    }
    
    ggplot(plot_data, aes(x = uk_residence, y = n, fill = uk_residence)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = n), vjust = -0.5) +
      scale_fill_manual(values = c("Yes" = "#009E73", "No" = "#CC79A7")) +
      labs(x = "UK Residence", y = "Count") +
      theme_minimal()
  })
  
  # Ethnicity Plot
  output$ethnicity_plot <- renderPlot({
    plot_data <- demo_data() %>%
      filter(!is.na(ethnicity_macro), ethnicity_macro != "Unknown") %>%
      count(ethnicity_macro, sort = TRUE)
    
    if (nrow(plot_data) == 0) {
      return(ggplot() + labs(title = "No data available."))
    }
    
    ggplot(plot_data, aes(x = reorder(ethnicity_macro, n), y = n)) +
      geom_col(fill = "#56B4E9") +
      coord_flip() +
      labs(x = "Ethnicity (Macro)", y = "Count") +
      theme_minimal()
  })
  
  # --- Reactive Data for Tab 3 ---
  edu_data <- reactive({
    data <- prizes_clean
    if (input$edu_prize_filter != "All") {
      data <- data %>% filter(prize_name == input$edu_prize_filter)
    }
    return(data)
  })
  
  # --- Tab 3 Outputs ---
  
  # Degree Field Plot
  output$field_plot <- renderPlot({
    plot_data <- edu_data() %>%
      filter(degree_field_category != "Unknown", !is.na(degree_field_category)) %>%
      count(degree_field_category, sort = TRUE) %>%
      top_n(10, n)
    
    if (nrow(plot_data) == 0) {
      return(ggplot() + labs(title = "No data available."))
    }
    
    ggplot(plot_data, aes(x = reorder(degree_field_category, n), y = n)) +
      geom_col(fill = "#D55E00") +
      coord_flip() +
      labs(x = "Degree Field", y = "Count") +
      theme_minimal()
  })
  
  # Degree Institution Plot
  output$institution_plot <- renderPlot({
    plot_data <- edu_data() %>%
      filter(!is.na(degree_institution), degree_institution != "none") %>%
      count(degree_institution, sort = TRUE) %>%
      top_n(10, n)
    
    if (nrow(plot_data) == 0) {
      return(ggplot() + labs(title = "No data available."))
    }
    
    ggplot(plot_data, aes(x = reorder(degree_institution, n), y = n)) +
      geom_col(fill = "#F0E442") +
      coord_flip() +
      labs(x = "Degree Institution", y = "Count") +
      theme_minimal()
  })
  
}

# --- 6. Run Application ---
shinyApp(ui = ui, server = server)