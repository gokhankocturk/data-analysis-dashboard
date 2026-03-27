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
  
  titlePanel("Exploratory Data Analysis Dashboard"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      fileInput(
        "file",
        "Upload Excel File",
        accept = c(".xlsx")
      ),
      
      hr(),
      
      uiOutput("numeric_ui"),
      uiOutput("categorical_ui"),
      
      hr(),
      
      selectInput(
        "analysis_type",
        "Select Analysis Type",
        choices = c(
          "Correlation",
          "Mean Comparison (Parametric)",
          "Mean Comparison (Non-Parametric)",
          "Chi-Square Test"
        )
      ),
      
      actionButton("analyze", "Analyze"),
      
      conditionalPanel(
        condition = "input.analysis_type == 'Correlation'",
        selectInput(
          "cor_method",
          "Correlation Method",
          choices = c("pearson", "spearman")
        )
      )
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel(
          "Data View",
          DTOutput("data_view")
        ),
        
        tabPanel(
          "Descriptives",
          fluidRow(
            column(
              6,
              h4("Numerical Variables"),
              DTOutput("num_desc")
            ),
            column(
              6,
              h4("Categorical Variables"),
              DTOutput("cat_desc")
            )
          )
        ),
        
        tabPanel(
          "Graphs",
          tabsetPanel(
            tabPanel("Scatter Plot", uiOutput("scatter_plots")),
            tabPanel("Heatmap", plotOutput("heatmap", height = "400px")),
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
  
  # Preview data
  output$data_view <- renderDT({
    req(data())
    datatable(data(), options = list(pageLength = 10))
  })
  
  # Detect variable types
  numeric_vars <- reactive({
    names(select(data(), where(is.numeric)))
  })
  
  categorical_vars <- reactive({
    names(select(data(), where(~ is.factor(.) || is.character(.))))
  })
  
  # Dynamic UI
  output$numeric_ui <- renderUI({
    checkboxGroupInput(
      "numeric_vars",
      "Select Numeric Variables",
      choices = numeric_vars()
    )
  })
  
  output$categorical_ui <- renderUI({
    checkboxGroupInput(
      "categorical_vars",
      "Select Categorical Variables",
      choices = categorical_vars()
    )
  })
  
  # ---------------- NUMERICAL DESCRIPTIVES ----------------
  output$num_desc <- renderDT({
    req(input$file)
    req(numeric_vars())
    
    desc <- describe(data()[, numeric_vars(), drop = FALSE])
    
    df <- data.frame(
      Variable = rownames(desc),
      Mean = round(desc$mean, 3),
      Median = round(desc$median, 3),
      SD = round(desc$sd, 3),
      Min = round(desc$min, 3),
      Max = round(desc$max, 3),
      Range = round(desc$range, 3)
    )
    
    datatable(df, options = list(pageLength = 8))
  })
  
  # ---------------- CATEGORICAL DESCRIPTIVES ----------------
  output$cat_desc <- renderDT({
    req(input$file)
    req(categorical_vars())
    
    df <- data()
    
    cat_desc <- lapply(categorical_vars(), function(var) {
      tab <- table(df[[var]])
      pct <- round(prop.table(tab) * 100, 2)
      
      data.frame(
        Variable = var,
        Level = names(tab),
        N = as.numeric(tab),
        Percent = pct
      )
    })
    
    cat_desc_df <- bind_rows(cat_desc)
    
    datatable(cat_desc_df, options = list(pageLength = 10))
  })
  
  # ---------------- GRAPHS ----------------
  output$scatter_plots <- renderUI({
    req(input$numeric_vars)
    req(length(input$numeric_vars) >= 2)
    
    plots <- list()
    combinations <- combn(input$numeric_vars, 2, simplify = FALSE) # Generate all combinations of 2 variables
    colors <- brewer.pal(min(length(combinations), 8), "Dark2") # Use a color palette
    
    for (i in seq_along(combinations)) {
      combo <- combinations[[i]]
      plotname <- paste0("scatter_", combo[1], "_", combo[2])
      output[[plotname]] <- renderPlot({
        ggplot(data(), aes_string(x = combo[1], y = combo[2])) +
          geom_point(color = colors[i], size = 3) +
          theme_minimal() +
          labs(title = paste("Scatter Plot:", combo[1], "vs", combo[2]), x = combo[1], y = combo[2]) +
          theme(
            plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
            axis.title = element_text(size = 12),
            axis.text = element_text(size = 10)
          )
      })
      plots <- c(plots, list(plotOutput(plotname, height = "300px", width = "400px")))
    }
    do.call(tagList, plots)
  })
  
  output$heatmap <- renderPlot({
    req(input$numeric_vars)
    req(length(input$numeric_vars) >= 2)
    
    cor_matrix <- cor(data()[, input$numeric_vars], use = "complete.obs")
    ggcorrplot(cor_matrix, lab = TRUE, title = "Correlation Heatmap")
  })
  
  output$bar_charts <- renderUI({
    req(input$numeric_vars, input$categorical_vars)
    plots <- lapply(input$categorical_vars, function(cat_var) {
      lapply(input$numeric_vars, function(num_var) {
        plotname <- paste0("bar_", cat_var, "_", num_var)
        output[[plotname]] <- renderPlot({
          ggplot(data(), aes_string(x = cat_var, y = num_var, fill = cat_var)) +
            stat_summary(fun = "mean", geom = "bar", position = "dodge", width = 0.6) +
            geom_text(stat = "summary", fun = "mean", aes(label = round(..y.., 2)), vjust = -0.5, size = 3) +
            scale_fill_brewer(palette = "Set2") +
            theme_minimal() +
            theme(
              plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
              axis.title = element_text(size = 12),
              axis.text = element_text(size = 10),
              plot.margin = margin(10, 10, 10, 10)
            ) +
            labs(title = paste("Bar Chart:", cat_var, "vs", num_var), x = cat_var, y = paste("Mean of", num_var))
        })
        plotOutput(plotname, height = "250px", width = "300px")
      })
    })
    # Arrange bar charts in rows of 2
    rows <- split(unlist(plots, recursive = FALSE), ceiling(seq_along(unlist(plots, recursive = FALSE)) / 2))
    do.call(tagList, lapply(rows, function(row) {
      fluidRow(column(6, row[[1]]), column(6, if (length(row) > 1) row[[2]] else NULL))
    }))
  })
  
  output$box_plots <- renderUI({
    req(input$numeric_vars, input$categorical_vars)
    plots <- lapply(input$categorical_vars, function(cat_var) {
      lapply(input$numeric_vars, function(num_var) {
        plotname <- paste0("box_", cat_var, "_", num_var)
        output[[plotname]] <- renderPlot({
          ggplot(data(), aes_string(x = cat_var, y = num_var, fill = cat_var)) +
            geom_boxplot() +
            scale_fill_brewer(palette = "Set3") +
            theme_minimal() +
            theme(
              plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
              axis.title = element_text(size = 12),
              axis.text = element_text(size = 10)
            ) +
            labs(title = paste("Boxplot:", cat_var, "vs", num_var), x = cat_var, y = num_var)
        })
        plotOutput(plotname, height = "250px", width = "300px")
      })
    })
    # Arrange boxplots in rows of 2
    rows <- split(unlist(plots, recursive = FALSE), ceiling(seq_along(unlist(plots, recursive = FALSE)) / 2))
    do.call(tagList, lapply(rows, function(row) {
      fluidRow(column(6, row[[1]]), column(6, if (length(row) > 1) row[[2]] else NULL))
    }))
  })
  
  # ---------------- ANALYSIS ----------------
  output$analysis_output <- renderPrint({
    req(input$analyze)
    df <- data()
    
    results <- list()
    
    # Correlation
    if (input$analysis_type == "Correlation") {
      req(length(input$numeric_vars) >= 2)
      cor_res <- cor(
        df[, input$numeric_vars],
        use = "complete.obs",
        method = input$cor_method
      )
      results[["Correlation"]] <- round(cor_res, 3)
    }
    
    # Mean Comparison (Parametric and Non-Parametric)
    if (input$analysis_type %in% c("Mean Comparison (Parametric)", "Mean Comparison (Non-Parametric)")) {
      req(length(input$numeric_vars) >= 1)
      req(length(input$categorical_vars) >= 1)
      
      for (num_var in input$numeric_vars) {
        for (cat_var in input$categorical_vars) {
          formula <- as.formula(paste(num_var, "~", cat_var))
          if (input$analysis_type == "Mean Comparison (Parametric)") {
            if (length(unique(df[[cat_var]])) == 2) {
              results[[paste("Parametric Test:", cat_var, "vs", num_var)]] <- t.test(formula, data = df)
            } else {
              results[[paste("Parametric Test:", cat_var, "vs", num_var)]] <- summary(aov(formula, data = df))
            }
          } else {
            if (length(unique(df[[cat_var]])) == 2) {
              results[[paste("Non-Parametric Test:", cat_var, "vs", num_var)]] <- wilcox.test(formula, data = df)
            } else {
              results[[paste("Non-Parametric Test:", cat_var, "vs", num_var)]] <- kruskal.test(formula, data = df)
            }
          }
        }
      }
    }
    
    # Chi-Square Test
    if (input$analysis_type == "Chi-Square Test") {
      req(length(input$categorical_vars) >= 2)
      for (i in 1:(length(input$categorical_vars) - 1)) {
        for (j in (i + 1):length(input$categorical_vars)) {
          table_data <- table(df[[input$categorical_vars[i]]], df[[input$categorical_vars[j]]])
          results[[paste("Chi-Square Test:", input$categorical_vars[i], "vs", input$categorical_vars[j])]] <- chisq.test(table_data)
        }
      }
    }
    
    # Display results
    if (length(results) > 0) {
      for (name in names(results)) {
        cat("###", name, "\n")
        print(results[[name]])
        cat("\n\n")
      }
    } else {
      print("Invalid analysis type or variable selection.")
    }
  })
}

# ---------------- RUN APP ----------------
shinyApp(ui, server)
