# R Tidyverse Training Platform
# Professional Shiny application

library(shiny)
library(tidyverse)
library(DT)

# Generate sample data
set.seed(42)
n <- 100

dados <- tibble(
  SEXO = sample(c("Masculino", "Feminino"), n, replace = TRUE),
  RACA_COR = sample(c("01", "02", "03", "04", "05"), n, replace = TRUE),
  IDADE = sample(0:90, n, replace = TRUE),
  COD_IDADE = rep("Anos", n),
  DIAS_PERM = sample(1:30, n, replace = TRUE),
  VAL_TOT = runif(n, 500, 5000),
  MORTE = sample(c("Sim", "Não"), n, replace = TRUE, prob = c(0.1, 0.9)),
  ESPEC = sample(c("Cardiologia", "Pediatria", "Ortopedia", "Neurologia"), n, replace = TRUE),
  CEP = sprintf("%05d-%03d", sample(80000:89999, n, replace = TRUE), sample(0:999, n, replace = TRUE))
)

# Challenge definitions
challenges <- list(
  list(
    level = 1,
    title = "Level 1: Select - Column Selection",
    description = "Select only the SEXO and IDADE columns from the dataset.",
    hint = "Use the select() function to choose specific columns",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      identical(sort(names(result)), sort(c("SEXO", "IDADE")))
    }
  ),
  list(
    level = 2,
    title = "Level 2: Select - Column Exclusion",
    description = "Remove the CEP column from the dataset.",
    hint = "Use select() with the - operator to exclude columns",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      !"CEP" %in% names(result)
    }
  ),
  list(
    level = 3,
    title = "Level 3: Filter - Simple Filtering",
    description = "Filter only male patients.",
    hint = "Use filter() with the == operator. Check the dataset for exact values.",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      all(result$SEXO == "Masculino")
    }
  ),
  list(
    level = 4,
    title = "Level 4: Filter - Multiple Conditions",
    description = "Filter male patients who died.",
    hint = "Use & to combine conditions. Check the dataset to see exact values.",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      all(result$SEXO == "Masculino" & result$MORTE == "Sim")
    }
  ),
  list(
    level = 5,
    title = "Level 5: Filter - Elderly Patients",
    description = "Filter only elderly patients (age 60 or older).",
    hint = "Use comparison operators (>=, >, <, <=) in filter()",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      all(result$IDADE >= 60)
    }
  ),
  list(
    level = 6,
    title = "Level 6: Mutate - Creating New Column",
    description = "Create a new column called VAL_TOT_1000 by multiplying VAL_TOT by 1000.",
    hint = "Use mutate() to create new columns",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      "VAL_TOT_1000" %in% names(result) && 
        all(abs(result$VAL_TOT_1000 - result$VAL_TOT * 1000) < 0.01)
    }
  ),
  list(
    level = 7,
    title = "Level 7: Rename - Column Renaming",
    description = "Rename the ESPEC column to ESPECIALIDADE.",
    hint = "Use rename() with syntax: new_name = old_name",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      "ESPECIALIDADE" %in% names(result) && !"ESPEC" %in% names(result)
    }
  ),
  list(
    level = 8,
    title = "Level 8: Pipe - Chaining Operations",
    description = "Select SEXO and IDADE columns, then filter for female patients using pipe.",
    hint = "Use |> to chain operations: dados |> select(...) |> filter(...)",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      identical(sort(names(result)), sort(c("SEXO", "IDADE"))) &&
        all(result$SEXO == "Feminino")
    }
  ),
  list(
    level = 9,
    title = "Level 9: Group By + Summarize",
    description = "Group by SEXO and calculate the mean age. Name the result 'mean_idade'.",
    hint = "Use group_by(SEXO) |> summarize(mean_idade = mean(IDADE))",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      "mean_idade" %in% names(result) && "SEXO" %in% names(result) && nrow(result) == 2
    }
  ),
  list(
    level = 10,
    title = "Level 10: Complete Pipeline",
    description = "Select SEXO, IDADE, and MORTE columns. Filter for adults (age 18+). Group by SEXO and count observations.",
    hint = "Combine select, filter, group_by, and summarize with pipes. Use n() to count.",
    test_function = function(result, error) {
      if (!is.null(error)) return(FALSE)
      if (!is.data.frame(result)) return(FALSE)
      "SEXO" %in% names(result) && "n" %in% names(result) && nrow(result) == 2
    }
  )
)

# UI
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif;
        background-color: #f8f9fa;
      }
      .main-header {
        font-size: 2.5rem;
        font-weight: 600;
        color: #1f1f1f;
        margin-bottom: 0.5rem;
      }
      .sub-header {
        font-size: 1.1rem;
        color: #5f6368;
        margin-bottom: 2rem;
      }
      .challenge-card {
        background-color: #ffffff;
        padding: 1.5rem;
        border-radius: 8px;
        border-left: 4px solid #1a73e8;
        margin-bottom: 1rem;
        box-shadow: 0 1px 3px rgba(0,0,0,0.1);
      }
      .dataset-info {
        background-color: #e8f5e9;
        padding: 1rem;
        border-radius: 8px;
        border-left: 4px solid #34a853;
        margin-bottom: 1rem;
        font-family: 'Courier New', monospace;
      }
      .code-area {
        font-family: 'Courier New', monospace;
        font-size: 14px;
      }
      .btn-verify {
        background-color: #1a73e8;
        color: white;
        border: none;
        padding: 10px 24px;
        border-radius: 4px;
        font-weight: 500;
      }
      .btn-verify:hover {
        background-color: #1557b0;
      }
      .btn-hint {
        background-color: #f1f3f4;
        color: #5f6368;
        border: 1px solid #dadce0;
        padding: 10px 24px;
        border-radius: 4px;
      }
      .success-message {
        background-color: #e8f5e9;
        color: #2e7d32;
        padding: 1rem;
        border-radius: 4px;
        border-left: 4px solid #4caf50;
        margin-top: 1rem;
      }
      .error-message {
        background-color: #ffebee;
        color: #c62828;
        padding: 1rem;
        border-radius: 4px;
        border-left: 4px solid #f44336;
        margin-top: 1rem;
        font-family: 'Courier New', monospace;
      }
      .info-message {
        background-color: #e3f2fd;
        color: #1565c0;
        padding: 1rem;
        border-radius: 4px;
        border-left: 4px solid #2196f3;
        margin-top: 1rem;
      }
      .reference-card {
        background-color: #ffffff;
        padding: 1rem;
        border-radius: 8px;
        margin-bottom: 1rem;
        box-shadow: 0 1px 3px rgba(0,0,0,0.1);
      }
      .progress-metric {
        text-align: center;
        padding: 1rem;
        background-color: #ffffff;
        border-radius: 8px;
        margin-bottom: 1rem;
        box-shadow: 0 1px 3px rgba(0,0,0,0.1);
      }
      .metric-value {
        font-size: 2rem;
        font-weight: 600;
        color: #1a73e8;
      }
      .metric-label {
        font-size: 0.875rem;
        color: #5f6368;
        text-transform: uppercase;
      }
      pre {
        background-color: #f8f9fa;
        border: 1px solid #dadce0;
        border-radius: 4px;
        padding: 12px;
        font-size: 13px;
      }
    "))
  ),
  
  # Header
  div(class = "container-fluid",
    div(class = "row", style = "margin-top: 2rem;",
      div(class = "col-12",
        div(class = "main-header", "R Tidyverse Training Platform"),
        div(class = "sub-header", "Interactive learning environment for data manipulation with R")
      )
    ),
    
    # Main content
    div(class = "row",
      # Sidebar
      div(class = "col-md-3",
        div(class = "progress-metric",
          div(class = "metric-value", textOutput("completed_count")),
          div(class = "metric-label", "Completed")
        ),
        div(class = "progress-metric",
          div(class = "metric-value", textOutput("score_display")),
          div(class = "metric-label", "Score")
        ),
        hr(),
        h4("Challenge Navigation"),
        uiOutput("level_buttons"),
        hr(),
        actionButton("reset", "Reset Progress", class = "btn btn-secondary btn-block")
      ),
      
      # Main area
      div(class = "col-md-6",
        uiOutput("challenge_card"),
        div(class = "dataset-info",
          strong("Dataset name: "), tags$code("dados")
        ),
        actionButton("toggle_data", "View Dataset (first 10 rows)", class = "btn btn-outline-secondary btn-sm"),
        conditionalPanel(
          condition = "input.toggle_data % 2 == 1",
          br(), br(),
          DTOutput("data_table")
        ),
        br(), br(),
        h4("Your R Code"),
        p("Write your code here:"),
        textAreaInput("user_code", NULL, height = "150px", 
                     placeholder = "Example: select(dados, SEXO, IDADE)\nYou can use any dataframe name: dados, df, data, etc."),
        div(style = "margin-bottom: 1rem;",
          actionButton("verify", "Verify Solution", class = "btn-verify"),
          actionButton("show_hint", "Show Hint", class = "btn-hint", style = "margin-left: 10px;")
        ),
        uiOutput("result_message")
      ),
      
      # Reference
      div(class = "col-md-3",
        div(class = "reference-card",
          h4("Quick Reference"),
          p(tags$strong("Note:"), " You can use any dataframe name"),
          hr(),
          tags$details(
            tags$summary(tags$strong("select()")),
            tags$pre("# Select columns\nselect(dados, col1, col2)\n\n# Exclude column\nselect(dados, -col1)")
          ),
          tags$details(
            tags$summary(tags$strong("filter()")),
            tags$pre("# Simple filter\nfilter(dados, col1 == \"value\")\n\n# Multiple conditions\nfilter(dados, col1 == \"A\" & col2 > 10)")
          ),
          tags$details(
            tags$summary(tags$strong("mutate()")),
            tags$pre("# Create new column\nmutate(dados, new = col1 * 2)")
          ),
          tags$details(
            tags$summary(tags$strong("rename()")),
            tags$pre("# Rename column\nrename(dados, new_name = old_name)")
          ),
          tags$details(
            tags$summary(tags$strong("group_by() + summarize()")),
            tags$pre("# Group and summarize\ndados |>\n  group_by(category) |>\n  summarize(mean = mean(value),\n            n = n())")
          ),
          tags$details(
            tags$summary(tags$strong("Pipe |>")),
            tags$pre("# Chain operations\ndados |>\n  select(col1, col2) |>\n  filter(col1 > 10)")
          ),
          hr(),
          h5("Operators"),
          tags$ul(
            tags$li(tags$code("=="), " equal"),
            tags$li(tags$code("!="), " not equal"),
            tags$li(tags$code(">"), " greater than"),
            tags$li(tags$code("<"), " less than"),
            tags$li(tags$code(">="), " greater or equal"),
            tags$li(tags$code("<="), " less or equal"),
            tags$li(tags$code("&"), " AND"),
            tags$li(tags$code("|"), " OR")
          )
        )
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  # Reactive values
  rv <- reactiveValues(
    current_level = 1,
    completed = c(),
    score = 0,
    attempts = list()
  )
  
  # Display current challenge
  output$challenge_card <- renderUI({
    challenge <- challenges[[rv$current_level]]
    div(class = "challenge-card",
      h2(challenge$title),
      p(strong("Objective: "), challenge$description)
    )
  })
  
  # Display data table
  output$data_table <- renderDT({
    datatable(head(dados, 10), 
              options = list(pageLength = 10, dom = 't'),
              rownames = FALSE)
  })
  
  # Level navigation buttons
  output$level_buttons <- renderUI({
    buttons <- lapply(1:length(challenges), function(i) {
      status <- if (i %in% rv$completed) "✓" else "○"
      btn_class <- if (i == rv$current_level) "btn-primary" else "btn-outline-secondary"
      actionButton(paste0("level_", i), 
                  paste(status, "Level", i),
                  class = paste("btn btn-sm btn-block", btn_class),
                  style = "margin-bottom: 5px;")
    })
    do.call(tagList, buttons)
  })
  
  # Level button observers
  observe({
    lapply(1:length(challenges), function(i) {
      observeEvent(input[[paste0("level_", i)]], {
        rv$current_level <- i
        updateTextAreaInput(session, "user_code", value = "")
      })
    })
  })
  
  # Progress display
  output$completed_count <- renderText({
    paste0(length(rv$completed), "/", length(challenges))
  })
  
  output$score_display <- renderText({
    as.character(rv$score)
  })
  
  # Verify solution
  observeEvent(input$verify, {
    req(input$user_code)
    
    challenge <- challenges[[rv$current_level]]
    
    # Track attempts - use proper list indexing
    level_key <- as.character(rv$current_level)
    if (is.null(rv$attempts[[level_key]])) {
      rv$attempts[[level_key]] <- 0
    }
    rv$attempts[[level_key]] <- rv$attempts[[level_key]] + 1
    
    # Try to execute the code
    error_occurred <- FALSE
    error_message <- NULL
    result <- NULL
    
    result <- tryCatch({
      eval(parse(text = input$user_code))
    }, error = function(e) {
      error_occurred <<- TRUE
      error_message <<- e$message
      return(NULL)
    })
    
    # Check if there was an error
    if (error_occurred || !is.null(error_message)) {
      output$result_message <- renderUI({
        div(class = "error-message",
          strong("Error: "), error_message,
          br(),
          paste("Attempts:", rv$attempts[[level_key]])
        )
      })
      return()
    }
    
    # Test the result
    is_correct <- tryCatch({
      challenge$test_function(result, NULL)
    }, error = function(e) {
      FALSE
    })
    
    if (is_correct) {
      # Calculate score
      attempts <- rv$attempts[[level_key]]
      points <- max(100 - (attempts - 1) * 10, 50)
      
      # Update score if first time completing
      if (!(rv$current_level %in% rv$completed)) {
        rv$score <- rv$score + points
        rv$completed <- c(rv$completed, rv$current_level)
      }
      
      output$result_message <- renderUI({
        div(
          div(class = "success-message",
            strong("Correct! "), "Solution verified successfully."
          ),
          if (!(rv$current_level %in% rv$completed)) {
            div(class = "info-message",
              paste("Points earned: +", points)
            )
          },
          if (rv$current_level < length(challenges)) {
            actionButton("next_level", "Next Level", class = "btn btn-primary", style = "margin-top: 1rem;")
          } else {
            div(class = "success-message", style = "margin-top: 1rem;",
              strong("Congratulations! "), "All challenges completed!"
            )
          }
        )
      })
    } else {
      output$result_message <- renderUI({
        div(class = "error-message",
          strong("Incorrect. "), "The result doesn't match the expected output. Check your code and try again.",
          br(),
          paste("Attempts:", rv$attempts[[level_key]])
        )
      })
    }
  })
  
  # Next level button
  observeEvent(input$next_level, {
    if (rv$current_level < length(challenges)) {
      rv$current_level <- rv$current_level + 1
      updateTextAreaInput(session, "user_code", value = "")
      output$result_message <- renderUI({})
    }
  })
  
  # Show hint
  observeEvent(input$show_hint, {
    challenge <- challenges[[rv$current_level]]
    output$result_message <- renderUI({
      div(class = "info-message",
        strong("Hint: "), challenge$hint
      )
    })
  })
  
  # Reset progress
  observeEvent(input$reset, {
    rv$current_level <- 1
    rv$completed <- c()
    rv$score <- 0
    rv$attempts <- list()
    updateTextAreaInput(session, "user_code", value = "")
    output$result_message <- renderUI({})
  })
}

# Run the application
shinyApp(ui = ui, server = server)