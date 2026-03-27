library(shiny)
library(readxl)
library(DT)
library(ggplot2)
library(dplyr)
library(psych)
library(reshape2)
library(ggcorrplot)
library(RColorBrewer)

# ---------------- UI ----------------
ui <- fluidPage(
  
  # Custom CSS for styling
  tags$head(
    tags$style(HTML("
      table.dataTable {
        margin-left: 0 !important;
        margin-right: 0 !important;
      }
      body {
        background-color: #ffffff; /* White background */
        font-family: 'Arial', sans-serif;
      }
      .title-panel {
        background-color: #000000; /* Black background */
        color: #b22222; /* Firebrick red text */
        padding: 40px 20px;
        text-align: center;
        font-size: 28px;
        font-weight: bold;
        border-radius: 10px;
      }
      .sidebar {
        background-color: #f5f5f5; /* Light gray background */
        border: 1px solid #b22222; /* Firebrick red border */
        border-radius: 10px;
        padding: 15px;
        box-shadow: 0px 4px 6px rgba(0, 0, 0, 0.1);
      }
      .main-panel {
        background-color: #ffffff; /* White background */
        border: 1px solid #b22222; /* Firebrick red border */
        border-radius: 10px;
        padding: 15px;
        box-shadow: 0px 4px 6px rgba(0, 0, 0, 0.1);
      }
      h4 {
        color: #b22222; /* Firebrick red text */
        font-weight: bold;
        font-size: 20px;
      }
      .btn-primary {
        background-color: #b22222; /* Firebrick red button */
        border-color: #b22222;
      }
      .btn-primary:hover {
        background-color: #8b0000; /* Darker red on hover */
        border-color: #8b0000;
      }
      .dataTables_wrapper .dataTables_paginate .paginate_button {
        color: #b22222 !important; /* Firebrick red pagination */
      }
      .dataTables_wrapper .dataTables_paginate .paginate_button:hover {
        background-color: #b22222 !important;
        color: white !important;
      }
      .nav-tabs .nav-link.active {
        background-color: #b22222; /* Firebrick red active tab */
        color: #ffffff; /* White text */
      }
      .nav-tabs .nav-link {
        color: #333333; /* Dark gray text */
      }
      .nav-tabs .nav-link:hover {
        color: #b22222; /* Firebrick red text on hover */
      }
      table.dataTable thead th {
        background-color: #b22222; /* Firebrick red column headers */
        color: #ffffff; /* White text */
        font-weight: bold;
      }
      table.dataTable tbody tr:nth-child(odd) {
        background-color: #f5f5f5; /* Light gray for odd rows */
      }
      table.dataTable tbody tr:nth-child(even) {
        background-color: #ffffff; /* White for even rows */
      }
    "))
  ),
  
  # Header
  div(
    class = "title-panel",
    div(
      style = "display: flex; align-items: center; justify-content: center; position: relative;",
      
      # Logo (left side)
      tags$img(
        src = "logo.PNG",
        height = "90px",
        style = "position: absolute; left: 20px;"
      ),
      
      # Title (centered)
      span("Exploratory Data Analysis Dashboard")
    )
  ),
  
  sidebarLayout(
    
    sidebarPanel(
      class = "sidebar",
      width = 3, # Reduce the width of the sidebar
      fileInput(
        "file",
        "Upload Excel File",
        accept = c(".xlsx")
      ),
      
      hr(),
      
      uiOutput("numeric_ui"),
      br(),
      uiOutput("categorical_ui"),
      br(),
      uiOutput("type_override_ui"),
      
      hr(),
      
      selectInput(
        "analysis_type",
        "Select Analysis Type",
        choices = c(
          "Please select ...",
          "Correlation",
          "Mean Comparison (Parametric)",
          "Mean Comparison (Non-Parametric)",
          "Chi-Square Test",
          "Multiple Linear Regression" # Added new analysis type
        )
      ),
      
      br(),
      
      conditionalPanel(
        condition = "input.analysis_type == 'Correlation'",
        selectInput(
          "cor_method",
          "Correlation Method",
          choices = c("pearson", "spearman")
        )
      ),
      
      conditionalPanel(
        condition = "input.analysis_type == 'Multiple Linear Regression'",
        selectInput(
          "dependent_var",
          "Select Dependent Variable (Y)",
          choices = NULL # Placeholder, will be updated dynamically
        ),
        selectInput(
          "independent_vars",
          "Select Independent Variables (X)",
          choices = NULL, # Placeholder, will be updated dynamically
          multiple = TRUE
        )
      ),
      
      br(),
      actionButton("analyze", "Analyze", class = "btn-primary"),
      br(),
      br(),
      selectInput(
        "download_format",
        "Select Download Format",
        choices = c("HTML", "Word"), # Added format selection
        selected = "HTML"
      ),
      downloadButton("download_results", "Download Results", class = "btn-primary") # Updated download button
    ),
    
    mainPanel(
      class = "main-panel",
      width = 9, # Adjust the main panel width
      tabsetPanel(
        
        tabPanel(
          "Data View",
          uiOutput("data_view_title"), # Use dynamic UI for the title
          fluidRow(
            column(12, align = "left", DTOutput("data_view")) # Table aligned to the left
          )
        ),
        
        tabPanel(
          "Descriptives",
          fluidRow(
            column(
              12,
              uiOutput("num_desc_title"), # Use dynamic UI for the title
              DTOutput("num_desc", width = "100%") # Table aligned to the left
            )
          ),
          br(),
          br(),
          fluidRow(
            column(
              12,
              uiOutput("cat_desc_title"), # Use dynamic UI for the title
              DTOutput("cat_desc", width = "100%") # Table aligned to the left
            )
          )
        ),
        
        tabPanel(
          "Graphs",
          tabsetPanel(
            tabPanel("Scatter Plot", uiOutput("scatter_plots")),
            tabPanel(
              "Heatmap",
              fluidRow(
                column(6, align = "left", plotOutput("heatmap", height = "500px", width = "100%")) # Adjusted to span the entire row
              )
            ),
            tabPanel("Bar Graph", uiOutput("bar_charts")),
            tabPanel("Boxplot", uiOutput("box_plots"))
          )
        ),
        
        tabPanel(
          "Analysis Output",
          verbatimTextOutput("analysis_output")
        )
      )
    )
  )
)

# ---------------- SERVER ----------------
server <- function(input, output, session) {
  
  # Read data
  data <- reactive({
    req(input$file)
    read_excel(input$file$datapath)
  })
  
  # Variable type detection with user overrides
  default_numeric_vars <- reactive({
    names(select(data(), where(is.numeric)))
  })
  
  default_categorical_vars <- reactive({
    names(select(data(), where(~ is.factor(.) || is.character(.))))
  })
  
  force_numeric_input <- reactive({
    if (is.null(input$force_numeric_vars)) {
      return(character(0))
    }
    input$force_numeric_vars
  })
  
  force_categorical_input <- reactive({
    if (is.null(input$force_categorical_vars)) {
      return(character(0))
    }
    input$force_categorical_vars
  })
  
  forced_numeric_vars <- reactive({
    setdiff(force_numeric_input(), force_categorical_input())
  })
  
  forced_categorical_vars <- reactive({
    setdiff(force_categorical_input(), force_numeric_input())
  })
  
  numeric_vars <- reactive({
    vars <- union(
      setdiff(default_numeric_vars(), forced_categorical_vars()),
      forced_numeric_vars()
    )
    intersect(vars, names(data()))
  })
  
  categorical_vars <- reactive({
    vars <- union(
      setdiff(default_categorical_vars(), forced_numeric_vars()),
      forced_categorical_vars()
    )
    intersect(vars, names(data()))
  })
  
  processed_data <- reactive({
    df <- data()
    
    for (var in intersect(forced_categorical_vars(), names(df))) {
      df[[var]] <- as.factor(df[[var]])
    }
    
    for (var in intersect(forced_numeric_vars(), names(df))) {
      df[[var]] <- suppressWarnings(as.numeric(as.character(df[[var]])))
    }
    
    df
  })
  
  # Preview data
  output$data_view <- renderDT({
    req(processed_data())
    datatable(
      processed_data(),
      options = list(
        columnDefs = list(list(className = 'dt-center', targets = "_all")),
        pageLength = 10,
        scrollX = TRUE, # Enable horizontal scrolling
        dom = 'tip', # Enable pagination
        autoWidth = TRUE,
        class = 'cell-border stripe hover',
        initComplete = JS(
          "function(settings, json) {",
          "$(this.api().table().header()).css({'background-color': '#4CAF50', 'color': 'white', 'font-weight': 'bold', 'text-align': 'left'});", # Align header to the left
          "$(this.api().table().body()).css({'background-color': '#f9f9f9', 'color': '#333', 'text-align': 'left'});", # Align body to the left
          "$(this.api().table().body()).find('tr:odd').css('background-color', '#f2f2f2');",
          "$(this.api().table().body()).find('tr:even').css('background-color', '#ffffff');",
          "}"
        )
      )
    )
  })
  
  # Dynamic UI
  output$numeric_ui <- renderUI({
    req(data())
    selected_numeric <- isolate(input$numeric_vars)
    if (is.null(selected_numeric)) {
      selected_numeric <- numeric_vars()
    } else {
      selected_numeric <- intersect(selected_numeric, numeric_vars())
    }
    
    checkboxGroupInput(
      "numeric_vars",
      "Select Numeric Variables",
      choices = numeric_vars(),
      selected = selected_numeric[1]
    )
  })
  
  output$categorical_ui <- renderUI({
    req(data())
    selected_categorical <- isolate(input$categorical_vars)
    if (is.null(selected_categorical)) {
      selected_categorical <- categorical_vars()
    } else {
      selected_categorical <- intersect(selected_categorical, categorical_vars())
    }
    
    checkboxGroupInput(
      "categorical_vars",
      "Select Categorical Variables",
      choices = categorical_vars(),
      selected = selected_categorical[1]
    )
  })
  
  output$type_override_ui <- renderUI({
    req(data())
    all_columns <- names(data())
    
    tagList(
      h4("Variable Type Override", style = "font-size: 16px; margin-top: 0;"),
      selectizeInput(
        "force_numeric_vars",
        "Force as Numeric",
        choices = all_columns,
        selected = intersect(default_numeric_vars(), all_columns),
        multiple = TRUE,
        options = list(placeholder = "Select variables to treat as numeric")
      ),
      selectizeInput(
        "force_categorical_vars",
        "Force as Categorical",
        choices = all_columns,
        selected = intersect(default_categorical_vars(), all_columns),
        multiple = TRUE,
        options = list(placeholder = "Select variables to treat as categorical")
      )
    )
  })
  
  # Dynamic titles for Data View and Descriptives
  output$data_view_title <- renderUI({
    req(input$file)
    h4("Data Table", align = "left", style = "font-weight: bold;")
  })
  
  output$num_desc_title <- renderUI({
    req(input$file)
    h4("Numerical Variables", align = "left", style = "font-weight: bold;")
  })
  
  output$cat_desc_title <- renderUI({
    req(input$file)
    h4("Categorical Variables", align = "left", style = "font-weight: bold;")
  })
  
  # ---------------- NUMERICAL DESCRIPTIVES ----------------
  output$num_desc <- renderDT({
    req(input$file)
    req(numeric_vars())
    
    
    req(length(input$numeric_vars) > 0)
    desc <- describe(processed_data()[, input$numeric_vars, drop = FALSE])
    
    df_numeric <- processed_data()[, input$numeric_vars, drop = FALSE]
    
    missing_counts <- sapply(df_numeric, function(x) sum(is.na(x)))
    valid_counts   <- sapply(df_numeric, function(x) sum(!is.na(x)))
    
    df <- data.frame(
      Variable = rownames(desc),
      N = desc$n,
      Missing = missing_counts,
      `N Valid` = desc$n - missing_counts,
      Mean = round(desc$mean, 3),
      Median = round(desc$median, 3),
      SD = round(desc$sd, 3),
      Min = round(desc$min, 3),
      Max = round(desc$max, 3),
      Range = round(desc$range, 3),
      row.names = NULL
    )
    
    datatable(
      df,
      options = list(
        columnDefs = list(list(className = 'dt-center', targets = "_all")),
        pageLength = 10,
        scrollX = TRUE, # Enable horizontal scrolling
        dom = 'tip', # Enable pagination
        autoWidth = TRUE,
        class = 'cell-border stripe hover',
        initComplete = JS(
          "function(settings, json) {",
          "$(this.api().table().header()).css({'background-color': '#4CAF50', 'color': 'white', 'font-weight': 'bold', 'text-align': 'left'});", # Align header to the left
          "$(this.api().table().body()).css({'background-color': '#f9f9f9', 'color': '#333', 'text-align': 'left'});", # Align body to the left
          "$(this.api().table().body()).find('tr:odd').css('background-color', '#f2f2f2');",
          "$(this.api().table().body()).find('tr:even').css('background-color', '#ffffff');",
          "}"
        )
      )
    )
  })
  
  # ---------------- CATEGORICAL DESCRIPTIVES ----------------
  output$cat_desc <- renderDT({
    req(input$file)
    req(length(input$categorical_vars) > 0)
    
    df <- processed_data()
    
    cat_desc <- lapply(input$categorical_vars, function(var) {
      
      x <- df[[var]]
      x <- x[!is.na(x)]   # Remove NA safely
      
      if (length(x) == 0) {
        return(NULL)      # Skip empty variables
      }
      
      full_tab <- sort(table(x), decreasing = TRUE)
      total <- sum(full_tab)   # Use full total, not sliced
      
      tab <- head(full_tab, 10)   # Keep top 10 AFTER total calculated
      
      pct <- round(prop.table(tab) * 100, 2)
      
      data.frame(
        Variable = var,
        Level = names(tab),
        N = as.numeric(tab),
        Percent = as.numeric(pct)
      )
    })
    
    cat_desc_df <- bind_rows(cat_desc)
    
    cat_desc_df <- cat_desc_df %>%
      select(Variable, Level, N, Percent)
    
    datatable(
      cat_desc_df,
      options = list(
        columnDefs = list(list(className = 'dt-left', targets = "_all")),
        pageLength = 10,
        scrollX = TRUE, # Enable horizontal scrolling
        dom = 'tip', # Enable pagination
        autoWidth = TRUE,
        class = 'cell-border stripe hover',
        initComplete = JS(
          "function(settings, json) {",
          "$(this.api().table().header()).css({'background-color': '#4CAF50', 'color': 'white', 'font-weight': 'bold', 'text-align': 'left'});", # Align header to the left
          "$(this.api().table().body()).css({'background-color': '#f9f9f9', 'color': '#333', 'text-align': 'left'});", # Align body to the left
          "$(this.api().table().body()).find('tr:odd').css('background-color', '#f2f2f2');",
          "$(this.api().table().body()).find('tr:even').css('background-color', '#ffffff');",
          "} "
        )
      )
    )
  })
  
  # ---------------- GRAPHS ----------------
  output$scatter_plots <- renderUI({
    req(input$numeric_vars)
    req(length(input$numeric_vars) >= 2)
    
    plots <- list()
    combinations <- combn(input$numeric_vars, 2, simplify = FALSE)
    
    max_colors <- length(combinations)
    base_colors <- brewer.pal(8, "Dark2")
    colors <- colorRampPalette(base_colors)(max_colors)
    
    for (i in seq_along(combinations)) {
      local({
        combo <- combinations[[i]]
        color_i <- colors[i]
        plotname <- paste0("scatter_", combo[1], "_", combo[2])
        
        output[[plotname]] <- renderPlot({
          ggplot(processed_data(), aes_string(x = combo[1], y = combo[2])) +
            geom_point(color = color_i, size = 3) +
            theme_minimal() +
            labs(
              title = paste("Scatter Plot:", combo[1], "vs", combo[2]),
              x = combo[1],
              y = combo[2]
            ) +
            theme(
              plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
              axis.title = element_text(size = 12),
              axis.text = element_text(size = 10)
            )
        })
        
        plots <<- c(plots, list(plotOutput(plotname, height = "400px", width = "500px")))
      })
    }
    
    # Arrange scatter plots in rows with 2 plots per row and add 2 line spaces between rows
    rows <- split(plots, ceiling(seq_along(plots) / 2))
    do.call(tagList, lapply(rows, function(row) {
      tagList(
        fluidRow(
          column(6, row[[1]]),
          column(6, if (length(row) > 1) row[[2]] else NULL)
        ),
        br(), br() # Add 2 line spaces between rows
      )
    }))
  })
  
  output$heatmap <- renderPlot({
    req(input$numeric_vars)
    req(length(input$numeric_vars) >= 2)
    
    cor_matrix <- cor(processed_data()[, input$numeric_vars], use = "complete.obs")
    ggcorrplot(
      cor_matrix, 
      lab = TRUE, 
      title = "Correlation Heatmap", 
      type = "full", 
      colors = c("#6D9EC1", "white", "#E46726") # Updated to a fancy color palette
    ) +
      scale_y_discrete(limits = rev(rownames(cor_matrix))) + 
      theme(
        plot.margin = margin(40, 0, 0, 0), 
        plot.title = element_text(hjust = 0.5, size = 16, face = "bold", margin = margin(b = 15))
      ) # Align to the center
  })
  
  output$bar_charts <- renderUI({
    req(input$numeric_vars, input$categorical_vars)
    plots <- lapply(input$categorical_vars, function(cat_var) {
      lapply(input$numeric_vars, function(num_var) {
        plotname <- paste0("bar_", cat_var, "_", num_var)
        output[[plotname]] <- renderPlot({
          # Filter out NA values
          filtered_data <- processed_data() %>%
            filter(!is.na(.data[[cat_var]]), !is.na(.data[[num_var]]))
          ggplot(filtered_data, aes_string(x = cat_var, y = num_var, fill = cat_var)) +
            stat_summary(fun = "mean", geom = "bar", position = "dodge", width = 0.6) +
            geom_text(stat = "summary", fun = "mean", aes(label = round(..y.., 2)), vjust = -0.5, size = 4, fontface = "bold") +
            scale_fill_brewer(palette = "Set2") +
            theme_minimal() +
            theme(
              plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
              axis.title = element_text(size = 12, face = "bold"),
              axis.text = element_text(size = 12, face = "bold"),
              plot.margin = margin(20, 20, 20, 20)
            ) +
            labs(title = paste("Bar Chart:", cat_var, "vs", num_var), x = cat_var, y = paste("Mean of", num_var))
        })
        plotOutput(plotname, height = "350px", width = "450px")
      })
    })
    # Add 2 row spaces between each row
    rows <- split(unlist(plots, recursive = FALSE), ceiling(seq_along(unlist(plots, recursive = FALSE)) / 2))
    do.call(tagList, lapply(rows, function(row) {
      fluidRow(
        column(6, row[[1]]),
        column(6, if (length(row) > 1) row[[2]] else NULL),
        br(), br() # Add 2 row spaces
      )
    }))
  })
  
  output$box_plots <- renderUI({
    req(input$numeric_vars, input$categorical_vars)
    plots <- lapply(input$categorical_vars, function(cat_var) {
      lapply(input$numeric_vars, function(num_var) {
        plotname <- paste0("box_", cat_var, "_", num_var)
        output[[plotname]] <- renderPlot({
          # Filter out NA values
          filtered_data <- processed_data() %>%
            filter(!is.na(.data[[cat_var]]), !is.na(.data[[num_var]]))
          ggplot(filtered_data, aes_string(x = cat_var, y = num_var, fill = cat_var)) +
            geom_boxplot() +
            scale_fill_brewer(palette = "Set3") +
            theme_minimal() +
            theme(
              plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
              axis.title = element_text(size = 12, face = "bold"),
              axis.text = element_text(size = 12, face = "bold"),
              plot.margin = margin(20, 20, 20, 20)
            ) +
            labs(title = paste("Boxplot:", cat_var, "vs", num_var), x = cat_var, y = num_var)
        })
        plotOutput(plotname, height = "350px", width = "450px")
      })
    })
    # Add 2 row spaces between each row
    rows <- split(unlist(plots, recursive = FALSE), ceiling(seq_along(unlist(plots, recursive = FALSE)) / 2))
    do.call(tagList, lapply(rows, function(row) {
      fluidRow(
        column(6, row[[1]]),
        column(6, if (length(row) > 1) row[[2]] else NULL),
        br(), br() # Add 2 row spaces
      )
    }))
  })
  
  # Update dependent and independent variable choices for Multiple Linear Regression
  observe({
    req(processed_data())
    updateSelectInput(session, "dependent_var", choices = names(processed_data()))
    updateSelectInput(session, "independent_vars", choices = names(processed_data()))
  })
  
  # ---------------- ANALYSIS ----------------
  output$analysis_output <- renderPrint({
    req(input$analyze)
    results <- analysis_results()
    
    if (length(results) > 0) {
      for (name in names(results)) {
        cat("###", name, "\n")
        cat(paste(results[[name]], collapse = "\n")) # Convert list elements to string
        cat("\n\n")
      }
    } else {
      print("Invalid analysis type or variable selection.")
    }
  })
  
  # Generate numerical descriptives data
  num_desc_data <- reactive({
    req(input$file)
    req(length(input$numeric_vars) > 0)
    
    desc <- describe(processed_data()[, input$numeric_vars, drop = FALSE])
    df_numeric <- processed_data()[, input$numeric_vars, drop = FALSE]
    missing_counts <- sapply(df_numeric, function(x) sum(is.na(x)))
    
    data.frame(
      Variable = rownames(desc),
      N = desc$n,
      Missing = missing_counts,
      `N Valid` = desc$n - missing_counts,
      Mean = round(desc$mean, 3),
      Median = round(desc$median, 3),
      SD = round(desc$sd, 3),
      Min = round(desc$min, 3),
      Max = round(desc$max, 3),
      Range = round(desc$range, 3),
      row.names = NULL
    )
  })
  
  # Generate categorical descriptives data
  cat_desc_data <- reactive({
    req(input$file)
    req(length(input$categorical_vars) > 0)
    
    df <- processed_data()
    cat_desc <- lapply(input$categorical_vars, function(var) {
      x <- df[[var]]
      x <- x[!is.na(x)]
      if (length(x) == 0) return(NULL)
      
      full_tab <- sort(table(x), decreasing = TRUE)
      tab <- head(full_tab, 10)
      pct <- round(prop.table(tab) * 100, 2)
      
      data.frame(
        Variable = var,
        Level = names(tab),
        N = as.numeric(tab),
        Percent = as.numeric(pct)
      )
    })
    
    bind_rows(cat_desc)
  })
  
  # Generate analysis results
  analysis_results <- reactive({
    req(input$analyze)
    df <- processed_data()
    results <- list()
    
    if (input$analysis_type == "Correlation") {
      req(length(input$numeric_vars) >= 2)
      cor_res <- cor(df[, input$numeric_vars], use = "complete.obs", method = input$cor_method)
      results[["Correlation"]] <- capture.output(print(round(cor_res, 3)))
    }
    
    if (input$analysis_type %in% c("Mean Comparison (Parametric)", "Mean Comparison (Non-Parametric)")) {
      req(length(input$numeric_vars) >= 1)
      req(length(input$categorical_vars) >= 1)
      
      for (num_var in input$numeric_vars) {
        for (cat_var in input$categorical_vars) {
          formula <- as.formula(paste(num_var, "~", cat_var))
          if (input$analysis_type == "Mean Comparison (Parametric)") {
            if (length(unique(df[[cat_var]])) == 2) {
              results[[paste("Parametric Test:", cat_var, "vs", num_var)]] <- capture.output(t.test(formula, data = df))
            } else {
              results[[paste("Parametric Test:", cat_var, "vs", num_var)]] <- capture.output(summary(aov(formula, data = df)))
            }
          } else {
            if (length(unique(df[[cat_var]])) == 2) {
              results[[paste("Non-Parametric Test:", cat_var, "vs", num_var)]] <- capture.output(wilcox.test(formula, data = df))
            } else {
              results[[paste("Non-Parametric Test:", cat_var, "vs", num_var)]] <- capture.output(kruskal.test(formula, data = df))
            }
          }
        }
      }
    }
    
    if (input$analysis_type == "Chi-Square Test") {
      req(length(input$categorical_vars) >= 2)
      for (i in 1:(length(input$categorical_vars) - 1)) {
        for (j in (i + 1):length(input$categorical_vars)) {
          table_data <- table(df[[input$categorical_vars[i]]], df[[input$categorical_vars[j]]])
          results[[paste("Chi-Square Test:", input$categorical_vars[i], "vs", input$categorical_vars[j])]] <- capture.output(chisq.test(table_data))
        }
      }
    }
    
    if (input$analysis_type == "Multiple Linear Regression") {
      req(input$dependent_var)
      req(input$independent_vars)
      req(input$dependent_var != input$independent_vars)
      
      formula <- as.formula(paste(input$dependent_var, "~", paste(input$independent_vars, collapse = " + ")))
      model <- lm(formula, data = df)
      results[["Multiple Linear Regression"]] <- capture.output(summary(model))
    }
    
    results
  })
  
  # Generate HTML or Word for download
  output$download_results <- downloadHandler(
    filename = function() {
      paste("analysis_results", Sys.Date(), ifelse(input$download_format == "HTML", ".html", ".docx"), sep = "")
    },
    content = function(file) {
      req(processed_data())
      
      # Create a temporary file for the report
      tempReport <- file.path(tempdir(), "report.Rmd")
      file.copy("report_template.Rmd", tempReport, overwrite = TRUE)
      
      # Parameters to pass to the R Markdown document
      params <- list(
        data_table = processed_data(),
        num_desc_table = num_desc_data(),
        cat_desc_table = cat_desc_data(),
        analysis_results = analysis_results(),
        scatter_plots = input$numeric_vars,
        heatmap = input$numeric_vars,
        bar_charts = list(input$categorical_vars, input$numeric_vars),
        box_plots = list(input$categorical_vars, input$numeric_vars)
      )
      
      # Render the R Markdown document to HTML or Word
      rmarkdown::render(
        tempReport,
        output_file = file,
        params = params,
        output_format = ifelse(input$download_format == "HTML", "html_document", "word_document"),
        envir = new.env(parent = globalenv())
      )
    }
  )
}

# ---------------- RUN APP ----------------
shinyApp(ui, server)



