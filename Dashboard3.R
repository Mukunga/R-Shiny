library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(tidyr)
library(DT)

# A sample of food group columns to summarize for the plot
food_group_cols <- c(
  "grains", "roots_tubers", "dark_green_veg", "other_veg", "vit_a_rich_veg",
  "meat_poultry_fish", "egg", "legumes_pulses", "dairy", "oils_fats",
  "snacks", "beverages", "spice_condiment"
)

# Define UI for the application
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Kisumu Vendor Data Dashboard"),
  dashboardSidebar(
    h4("Filters", style = "margin-left: 15px;"),
    selectInput("county_filter", "Select County:", choices = NULL),
    selectInput("subcounty_filter", "Select Subcounty:", choices = NULL),
    selectInput("ward_filter", "Select Ward:", choices = NULL),
    selectInput("location_type_filter", "Select Location Type:", choices = NULL),
    selectInput("vendor_type_filter", "Select Vendor Type:", choices = NULL)
  ),
  dashboardBody(
    h3("Overview of Vendor Data"),
    fluidRow(
      valueBoxOutput("totalVendorsBox", width = 4),
      valueBoxOutput("uniqueVendorTypesBox", width = 4),
      valueBoxOutput("uniqueWardsBox", width = 4)
    ),
    fluidRow(
      box(
        title = "Vendors by Gender", status = "primary", solidHeader = TRUE,
        plotOutput("genderPlot")
      ),
      box(
        title = "Vendors by Type", status = "primary", solidHeader = TRUE,
        plotOutput("vendorTypePlot")
      )
    ),
    fluidRow(
      box(
        title = "Vendors by Food Group", status = "warning", solidHeader = TRUE,
        width = 12,
        plotOutput("foodGroupPlot", height = "500px")
      )
    ),
    fluidRow(
      box(
        title = "Raw Data Table", status = "info", solidHeader = TRUE,
        width = 12,
        div(
          style = "padding: 10px;",
          p("Enter password to view the raw data table."),
          passwordInput("password", "Password:"),
          actionButton("submit_password", "Submit")
        ),
        hr(),
        uiOutput("password_message"),
        # Conditionally show the data table if password is correct
        conditionalPanel(
          condition = "output.password_correct == true",
          DT::dataTableOutput("vendorTable")
        )
      )
    )
  )
)

# Define server logic
server <- function(input, output, session) {
  # Load data
  df <- read.csv('kisumu_main_vendor.csv')
  
  # Define the password for accessing the raw data table
  # WARNING: In a real-world application, store passwords securely
  # (e.g., in an environment variable or a configuration file), not in plain text.
  correct_password <- "password123"
  
  # Reactive value to track password status
  password_status <- reactiveVal(FALSE)
  
  # Check password when the submit button is clicked
  observeEvent(input$submit_password, {
    if (input$password == correct_password) {
      password_status(TRUE)
      output$password_message <- renderUI({
        p("Password accepted. Displaying data.", style = "color: green;")
      })
    } else {
      password_status(FALSE)
      output$password_message <- renderUI({
        p("Incorrect password. Please try again.", style = "color: red;")
      })
    }
  })
  
  # A reactive output to expose the password status to the conditionalPanel
  output$password_correct <- reactive({
    password_status()
  })
  outputOptions(output, "password_correct", suspendWhenHidden = FALSE)
  
  
  # Update filter choices dynamically
  observe({
    updateSelectInput(session, "county_filter", choices = c("All", sort(unique(df$county))))
    updateSelectInput(session, "subcounty_filter", choices = c("All", sort(unique(df$subcounty))))
    updateSelectInput(session, "ward_filter", choices = c("All", sort(unique(df$ward))))
    updateSelectInput(session, "location_type_filter", choices = c("All", sort(unique(df$location_type))))
    updateSelectInput(session, "vendor_type_filter", choices = c("All", sort(unique(df$vendor_type))))
  })
  
  # Reactive expression to filter data based on user input
  filtered_data <- reactive({
    data <- df
    if (input$county_filter != "All") {
      data <- data %>% filter(county == input$county_filter)
    }
    if (input$subcounty_filter != "All") {
      data <- data %>% filter(subcounty == input$subcounty_filter)
    }
    if (input$ward_filter != "All") {
      data <- data %>% filter(ward == input$ward_filter)
    }
    if (input$location_type_filter != "All") {
      data <- data %>% filter(location_type == input$location_type_filter)
    }
    if (input$vendor_type_filter != "All") {
      data <- data %>% filter(vendor_type == input$vendor_type_filter)
    }
    data
  })
  
  # Value Boxes
  output$totalVendorsBox <- renderValueBox({
    valueBox(
      nrow(filtered_data()), "Total Vendors", icon = icon("users"),
      color = "blue"
    )
  })
  
  output$uniqueVendorTypesBox <- renderValueBox({
    valueBox(
      length(unique(filtered_data()$vendor_type)), "Unique Vendor Types", icon = icon("store"),
      color = "green"
    )
  })
  
  output$uniqueWardsBox <- renderValueBox({
    valueBox(
      length(unique(filtered_data()$ward)), "Unique Wards", icon = icon("map-marker-alt"),
      color = "yellow"
    )
  })
  
  # Plots
  output$genderPlot <- renderPlot({
    plot_data <- filtered_data() %>%
      count(gender) %>%
      mutate(gender = factor(gender, levels = c("Female", "Male", "Multiple females", "Multiple males", "Female & Male")))
    ggplot(plot_data, aes(x = gender, y = n)) +
      geom_bar(stat = "identity", fill = "steelblue") +
      labs(title = "Vendors by Gender", x = "Gender", y = "Number of Vendors") +
      theme_minimal() +
      coord_flip()
  })
  
  output$vendorTypePlot <- renderPlot({
    plot_data <- filtered_data() %>%
      count(vendor_type) %>%
      na.omit() %>%
      arrange(desc(n))
    ggplot(plot_data, aes(x = reorder(vendor_type, -n), y = n)) +
      geom_bar(stat = "identity", fill = "coral") +
      labs(title = "Vendors by Type", x = "Vendor Type", y = "Number of Vendors") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$foodGroupPlot <- renderPlot({
    plot_data <- filtered_data() %>%
      select(all_of(food_group_cols)) %>%
      summarise(across(everything(), ~sum(., na.rm = TRUE))) %>%
      pivot_longer(everything(), names_to = "Food_Group", values_to = "Vendor_Count") %>%
      arrange(desc(Vendor_Count))
    
    ggplot(plot_data, aes(x = reorder(Food_Group, -Vendor_Count), y = Vendor_Count)) +
      geom_bar(stat = "identity", fill = "darkgreen") +
      labs(title = "Vendors by Food Group", x = "Food Group", y = "Number of Vendors") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # Data Table
  output$vendorTable <- DT::renderDataTable({
    datatable(
      filtered_data() %>% select(county, subcounty, ward, location_type, vendor_type, gender, starts_with("image"), starts_with("comment")),
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })
}

# Run the app
shinyApp(ui, server)