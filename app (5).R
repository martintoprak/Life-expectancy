#_______________________________________________________________________________
# Project_Shiny 
# Zoe Julliard--Bonnouvriee & Martin Fournier
# https://shiny.posit.co/

# Version : 23/10/2025 par Zoe
#_______________________________________________________________________________


# Libraries ----
library(shiny)
library(bslib) # Theme of the interface
library(tidyverse)
library(DT)
library(caret)      # For postResample (RMSE, R2)
library(broom)      # tidy() for coefficients
library(janitor)    # clean_names
library(stargazer) 
library(sf) # Handles spatial (geographic) data frames
library(rnaturalearth) # Provides world country polygons
library(rnaturalearthdata)  # Extra data for rnaturalearth maps
library(leaflet)         # Interactive maps (used in World Map tab)
#_______________________________________________________________________________


# Load data and clean column names ----
data <- read_csv("C:/Users/fourn/Downloads/life expectancy.csv" , show_col_types = FALSE)%>%
  clean_names() |> 
  rename(
    life_expectancy = life_expectancy_world_bank,
    education_expenditure = education_expenditure_percent,
    part_undernourishment = prevelance_of_undernourishment) |>
  select(-c("corruption","injuries","communicable","non_communicable"))
  

# Ensure numeric columns are numeric
numeric_cols <- data |> select(where(is.numeric)) |> names()

#_______________________________________________________________________________
# UI ----
ui <- fluidPage(
  theme = bs_theme(
    bootswatch = "flatly",   
    base_font = font_google("Lato"),
    heading_font = font_google("Poppins")
  ),
  br(),
  div(
    style = "text-align:center; background-color:#F8F9FA; padding:25px; border-radius:15px;",
    h2(icon("globe"), "Worldwide Life Expectancy Dashboard"),
    p("Explore, visualize and model global life expectancy data", style="color:#555; font-size:16px;")
  ),
  br(),
  sidebarLayout(
    # Creation of the side bar filters
    sidebarPanel(
      width = 3,
      h5(icon("filter"),"Data filtering"),
      selectInput("region", "Region :",
                  choices = c("All", sort(unique(data$region))),
                  selected = "All"),
      selectInput("income", "Income group :",
                  choices = c("All", sort(unique(data$income_group))),
                  selected = "All"),
      sliderInput("year_range", "Year range :",
                  min = min(data$year, na.rm = TRUE),
                  max = max(data$year, na.rm = TRUE),
                  value = c(min(data$year, na.rm = TRUE), max(data$year, na.rm = TRUE)),
                  sep = ""),
      
      hr(),
      h5(icon("robot"),"ML / Regression settings"),
      helpText("Select predictors for the linear model to explain Life Expectancy"),
      uiOutput("predictor_ui"),
      
      hr(),
      sliderInput("train_prop", "Training set proportion :", min = 0.5, max = 0.95, value = 0.8, step = 0.05),
      numericInput("seed", "Random seed :", value = 2025, min = 1),
      actionButton("train", "Train Model", class = "btn-primary")
    ),
    
    # Creation of the main interface
    mainPanel(
      width = 9,
      tabsetPanel(
        type = "tabs",
        
        tabPanel("📊 Dataset",
                 br(),
                 fluidRow(
                   column(8, wellPanel(
                     h5("Missing values (per column)"),
                     DTOutput("missing_table")
                   )),
                   column(3, wellPanel(
                     h5("Mean Life Expectancy"),
                     verbatimTextOutput("mean_life")
                   )),
                   column(4, wellPanel(
                     h5("Number of Rows / Columns"),
                     verbatimTextOutput("dim")
                   )),
                 ),
                 hr(),
                 h4("Filtered Data"),
                 DTOutput("data_table")
        ),
        
        tabPanel("📈 Summary Statistics",
                 br(),
                 selectInput("summary_country", "Select a country (or All):",
                             choices = c("All", sort(unique(data$country_name))),
                             selected = "All"),
                 actionButton("update_summary", "Show Summary", class = "btn-primary"),
                 br(),
                 DTOutput("summary")
        ),
        
        tabPanel("🌍 Visualizations",
                 br(),
                 h4("World Map"),
                 selectInput("map_variable",
                             "Select variable to visualize (by country) :",
                             choices = NULL,   # filled dynamically
                             selected = NULL),
                 leafletOutput("world_map", height = "600px"),
                 
                 hr(),
                 h4("Life expectancy by country over time"),
                 selectizeInput("ts_countries", "Select countries (max 6):",
                                choices = sort(unique(data$country_name)), multiple = TRUE, options = list(maxItems = 6)),
                 plotOutput("ts_plot", height = "380px"),
                 hr(),
                 hr(),
                 
                 h4("Life expectancy according to other variables"),
                 fluidRow(
                   column(5,
                          selectInput("x_var", "X variable :", choices = NULL),
                          selectInput("color_var", "Color by (optional):",
                                      choices = c("None", names(data)[sapply(data, is.character) | sapply(data, is.factor)]),
                                      selected = "None")
                   ),
                   column(7, checkboxInput("add_lm_line", "Regression line (for scatter)", value = TRUE))
                 ),
                 plotOutput("scatter_plot", height = "480px"),
        ),
        
        tabPanel("🤖 Machine Learning - Linear Regression",
                 br(),
                 h4("Model summary & performance"),
                 verbatimTextOutput("lm_summary"),
                 hr(),
                 fluidRow(
                   column(6, wellPanel(
                     h5("Performance Metrics"),
                     plotOutput("metrics_plot", height = "300px")
                   ))
                 ),
                 hr(),
                 h5("Model Coefficients"),
                 DTOutput("coef_table"),
                 hr(),
                 h5("Predicted values compared to actual ones"),
                 plotOutput("pred_vs_actual", height = "480px")
        )
      ))))

#_______________________________________________________________________________

# Server ----
server <- function(input, output, session) {

#___________________
# Filtering Part : 
  
  # Filtered dataset
  filtered <- reactive({
    d <- data
    if (input$region != "All") {d <- d |> filter(region == input$region)}
    if (input$income != "All") {d <- d |> filter(income_group == input$income)}
    d <- d |> filter(year >= input$year_range[1], year <= input$year_range[2])
    d
  })

  # Predictor selection filter (numeric columns excluding explained variable)
  pred_list <- reactive({
    filtered() |> select(where(is.numeric), -any_of("life_expectancy")) |> names()
  })
  
  output$predictor_ui <- renderUI({
    tagList(
      fluidRow(
        column(6, actionButton("select_all_pred", "Select All", class = "btn-info btn-sm")),
        column(6, actionButton("clear_all_pred", "Clear All", class = "btn-secondary btn-sm"))
      ),
      br(),
      checkboxGroupInput("predictors", "Predictors (numeric only):", choices = pred_list(),
                         selected = c("health_expenditure_percent", "education_expenditure", "part_undernourishment"))
    )
  })
  
  # Bouton "Select All"
  observeEvent(input$select_all_pred, {
    preds <- pred_list()
    updateCheckboxGroupInput(session, "predictors", selected = preds)
  })
  
  # Bouton "Clear All"
  observeEvent(input$clear_all_pred, {
    updateCheckboxGroupInput(session, "predictors", selected = character(0))
  })
  
#________________
# Dataset Part :   
  
  output$missing_table <- renderDT({
    d <- filtered()
    cols <- names(d)
    miss <- map_int(cols, ~ sum(is.na(d[[.x]])))
    tibble(column = cols, missing = miss, pct_missing = round(100 * miss / nrow(d), 2)) |>
      datatable(options = list(pageLength = 12, searching = FALSE))
  })
  
  output$dim <- renderPrint({
    d <- filtered()
    paste(nrow(d), "rows x", ncol(d), "columns")
  })
  
  output$mean_life <- renderPrint({
    d <- filtered()
    mean_val <- mean(d$life_expectancy, na.rm = TRUE)
    if (is.na(mean_val)) "No data" else paste0(round(mean_val, 2), " years")
  })
  
  output$data_table <- renderDT({
    datatable(filtered(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
#___________________________
# Summary Statistics Part :
  
  summary_data <- eventReactive(input$update_summary, {
    d <- filtered()
    # Handle case where no rows remain after filters
    if (nrow(d) == 0) {return(tibble(message = "No data for selected filters."))}
    # If a specific country is selected, filter for it
    if (input$summary_country != "All") {d <- d |> filter(country_name == input$summary_country)}
    
    
    # Compute summary for numeric columns
    num_tbl <- d |>
      select(where(is.numeric)) |>
      pivot_longer(everything(), names_to = "variable", values_to = "value") |>
      group_by(variable) |>
      summarise(
        count = sum(!is.na(value)),
        mean = round(mean(value, na.rm = TRUE), 3),
        sd = round(sd(value, na.rm = TRUE), 3),
        median = round(median(value, na.rm = TRUE), 3),
        min = round(min(value, na.rm = TRUE), 3),
        max = round(max(value, na.rm = TRUE), 3),
        .groups = "drop"
      ) |>
      arrange(variable)
    
    num_tbl
  })
  # Show the summary table
  output$summary <- renderDT({
    datatable(
      summary_data(),
      options = list(pageLength = 12, scrollX = TRUE),
      caption = paste(
        ifelse(input$summary_country == "All",
               "Summary across all countries",
               paste("Summary for", input$summary_country))
      )
    )
  })
  
#______________________  
# Visualization Part : 
  
  # Life expectancy over time
  output$ts_plot <- renderPlot({
    d <- filtered()
    if (is.null(input$ts_countries) || length(input$ts_countries) == 0) {
      ggplot(d |> group_by(year) |> summarise(mean_life = mean(life_expectancy, na.rm = TRUE)), aes(x = year, y = mean_life)) +
        geom_line() + geom_point() +
        labs(title = "Mean life expectancy over time (all countries)", y = "Mean life expectancy") +
        theme_minimal()
    } else {
      d2 <- d |> filter(country_name %in% input$ts_countries)
      ggplot(d2, aes(x = year, y = life_expectancy, color = country_name)) +
        geom_line() + geom_point() +
        labs(title = "Life expectancy over time", y = "Life expectancy (years)", color = "Country") +
        theme_minimal()
    }
  })
  
  # Life expectancy according to other variables and scatter plot
  observe({
    vars <- c(names(filtered()))
    updateSelectInput(session, "x_var", choices = vars, selected = "health_expenditure_percent")
  })

  output$scatter_plot <- renderPlot({
    d <- filtered()
    req(input$x_var) # ensure x_var exists
    if (!(input$x_var %in% names(d))) return(NULL)

    p <- ggplot(d, aes_string(x = input$x_var, y = "life_expectancy")) +
      geom_point(alpha = 0.6, size = 2, na.rm = TRUE)

    if (input$color_var != "None") {
      # if selected color variable exists
      if (input$color_var %in% names(d)) {
        p <- ggplot(d, aes_string(x = input$x_var, y = "life_expectancy", color = input$color_var)) +
          geom_point(alpha = 0.8, size = 2, na.rm = TRUE)
      }
    }

    if (input$add_lm_line) {
      # Only add smoothing if both x and y are numeric
      if (is.numeric(d[[input$x_var]])) {
        p <- p + geom_smooth(method = "lm", se = TRUE)
      }
    }

    p + labs(x = input$x_var, y = "Life Expectancy (years)") +
      theme_minimal()
  })
  
  
  # World Map 
  
  # Prepare world map data once
  world <- reactiveVal(NULL)
  observe({
    # Load world geometry (simplified)
    world_sf <- ne_countries(scale = "medium", returnclass = "sf") |>
      select(iso_a3, name)
    world(world_sf)
  })
  
  # Update variable choices dynamically (numeric vars only)
  observe({
    num_vars <- names(data |> select(where(is.numeric)))
    exclude_vars <- c("year", "communicable", "non_communicable")
    num_vars <- setdiff(num_vars, exclude_vars)
    updateSelectInput(session, "map_variable",
                      choices = num_vars)
  })
  
  # Render world map
  output$world_map <- renderLeaflet({
    req(world())
    leaflet(world()) |>
      addProviderTiles(providers$CartoDB.Positron)
  })
  
  # Update map when variable or filters change
  observeEvent({
    list(input$map_variable, input$region, input$income, input$year_range)
  }, {
    req(world())
    req(input$map_variable)
    
    d <- filtered()
    
    # Aggregate by country (mean for selected variable)
    map_data <- d |>
      group_by(country_name, iso3 = country_code) |>
      summarise(value = mean(.data[[input$map_variable]], na.rm = TRUE), .groups = "drop")
    
    # Join with world geometry
    world_data <- world() |>
      left_join(map_data, by = c("iso_a3" = "iso3"))
    
    # Color palette (blue → green scale)
    pal <- colorNumeric("YlGnBu", domain = world_data$value, na.color = "lightgrey")
    
    leafletProxy("world_map", data = world_data) |>
      clearShapes() |>         # remove previous polygons
      clearControls() |>       # remove previous legend
      addPolygons(
        fillColor = ~pal(value),
        color = "white", weight = 0.5, opacity = 1,
        fillOpacity = 0.8,
        highlight = highlightOptions(
          weight = 2, color = "#666", fillOpacity = 0.9, bringToFront = TRUE
        ),
        label = ~paste0(name, ": ", round(value, 2))
      ) |>
      addLegend(
        pal = pal, values = ~value,
        title = input$map_variable,
        opacity = 1
      )
  })
  
  
#________________________
# Machine Learning Part : 
  
  model_lm <- eventReactive(input$train, {
    req(input$predictors)   # ensure user selected predictors
    preds <- input$predictors
    d <- filtered()
    
    # Build dataset: target + predictors
    use_cols <- c("life_expectancy", preds)
    dmod <- d |> select(all_of(use_cols)) |> drop_na()
    
    if (nrow(dmod) < 10) {
      return(list(error = "Not enough data after filtering selected predictors and target."))
    }
    
    set.seed(as.integer(input$seed))
    train_index <- createDataPartition(dmod$life_expectancy, p = input$train_prop, list = FALSE)
    train_set <- dmod[train_index, , drop = FALSE]
    test_set <- dmod[-train_index, , drop = FALSE]
    
    # Linear model formula
    f <- as.formula(paste("life_expectancy ~", paste(preds, collapse = " + ")))
    lm_fit <- lm(f, data = train_set)
    
    # Predictions & metrics
    pred_test <- predict(lm_fit, newdata = test_set)
    metrics <- postResample(pred = pred_test, obs = test_set$life_expectancy)
    mae <- mean(abs(pred_test - test_set$life_expectancy))
    coef_tidy <- broom::tidy(lm_fit) |> mutate(estimate = round(estimate, 3), std.error = round(std.error, 3))
    
    metric_table <- tibble(
      Metric = c("RMSE", "R-squared", "MAE"),
      Value = c(round(metrics["RMSE"], 3), round(metrics["Rsquared"], 3), round(mae, 3))
    )
    
    list(
      error = NULL,
      lm = lm_fit,
      train = train_set,
      test = test_set,
      pred = pred_test,
      metrics = metric_table,
      coef = coef_tidy
    )
  })
  
  output$lm_summary <- renderPrint({
    res <- model_lm()
    if (!is.null(res$error)) return(cat(res$error))
    cat("Linear Model Summary")
    stargazer(res$lm, type = "text", single.row = TRUE, header = FALSE)
  })
  
  # Visual bar chart of metrics
  output$metrics_plot <- renderPlot({
    res <- model_lm()
    if (!is.null(res$error)) return()
    
    ggplot(res$metrics, aes(x = Metric, y = Value, fill = Metric)) +
      geom_col(width = 0.5, show.legend = FALSE) +
      geom_text(aes(label = round(Value, 3)), vjust = -0.5, size = 5) +
      labs(title = "Model Performance Metrics", y = "Value") +
      theme_minimal(base_size = 14)
  })
  
  # Coefficients table
  output$coef_table <- renderDT({
    res <- model_lm()
    if (!is.null(res$error)) return(datatable(tibble(message=res$error)))
    datatable(res$coef |> arrange(desc(abs(estimate))), 
              options=list(pageLength=10),
              caption = htmltools::tags$caption("Model Coefficients (sorted by magnitude)"))
  })
  
  # Predicted vs actual scatterplot
  output$pred_vs_actual <- renderPlot({
    res <- model_lm()
    if (!is.null(res$error)) {
      plot.new(); text(0.5,0.5,res$error); return()
    }
    test <- res$test
    pred <- res$pred
    datap <- tibble(actual=test$life_expectancy, predicted=pred)
    
    ggplot(datap, aes(x=actual, y=predicted)) +
      geom_point(alpha=0.6, color="#2E86C1") +
      geom_abline(intercept=0, slope=1, linetype="dashed", color="red") +
      labs(x="Actual Life Expectancy", y="Predicted Life Expectancy",
           title="Predicted vs Actual (Test Set)") +
      theme_minimal(base_size = 14)
  })
}

#_______________________________________________________________________________

# Run app ----
shinyApp(ui = ui, server = server)