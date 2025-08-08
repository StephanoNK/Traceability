library(shiny)
library(shinythemes)
library(shinyjs)
library(DT)

ui <- fluidPage(
  useShinyjs(),
  theme = shinytheme("sandstone"),
  tags$head(
    tags$style(HTML("
      body {
        font-family: 'Arial', sans-serif;
        background-color: #f5f5f0;
        color: #333;
      }
      .login-container {
        max-width: 400px;
        margin: 100px auto;
        padding: 30px;
        background-color: #fff;
        border: 1px solid #ddd;
        box-shadow: 0 0 10px rgba(0,0,0,0.1);
        text-align: center;
      }
      .container {
        max-width: 800px;
        margin: 20px auto;
        padding: 20px;
        background-color: #fff;
        border: 1px solid #ddd;
        box-shadow: 0 0 5px rgba(0,0,0,0.05);
      }
      h2 {
        color: #666;
        border-bottom: 1px solid #ddd;
        padding-bottom: 10px;
      }
      .btn-menu {
        width: 200px;
        margin: 10px;
        padding: 15px;
        font-size: 1.2em;
      }
      .nav-btn {
        margin: 5px;
      }
      .log-table {
        font-size: 0.9em;
      }
      .serial-display {
        font-family: monospace;
        font-size: 1.2em;
        color: #0066cc;
      }
      .debug-panel {
        background-color: #f8f9fa;
        border: 1px solid #6c757d;
        padding: 15px;
        margin-top: 20px;
        border-radius: 5px;
      }
      .role-tag {
        display: inline-block;
        padding: 3px 8px;
        border-radius: 3px;
        font-size: 0.8em;
        font-weight: bold;
        margin-left: 10px;
      }
      .admin { background-color: #d1ecf1; color: #0c5460; }
      .assembler { background-color: #d4edda; color: #155724; }
      .tester { background-color: #fff3cd; color: #856404; }
    "))
  ),
  
  uiOutput("currentPage")
)

server <- function(input, output, session) {
  # Global state
  state <- reactiveValues(
    current_page = "login",
    logged_in = FALSE,
    user = "",
    role = "",
    serial_numbers = character(0),
    assembly_log = data.frame(
      Serial = character(),
      Operator = character(),
      Date = character(),
      stringsAsFactors = FALSE
    ),
    test_log = data.frame(
      Serial = character(),
      Operator = character(),
      StartDate = character(),
      EndDate = character(),
      Result = character(),
      stringsAsFactors = FALSE
    ),
    next_test_index = 1,
    last_serial_num = 0
  )
  
  # User database (in real app, use secure database)
  user_db <- data.frame(
    username = c("admin", "assembler1", "tester1", "assembler2", "tester2"),
    password = c("admin", "assemble", "test123", "pass123", "testing"),
    role = c("admin", "assembler", "tester", "assembler", "tester"),
    stringsAsFactors = FALSE
  )
  
  # Generate xxxxmmyy serial number
  generate_serial <- function() {
    state$last_serial_num <- state$last_serial_num + 1
    paste0(
      sprintf("%04d", state$last_serial_num),
      format(Sys.Date(), "%m%y")
    )}
  
  # Login UI
  output$loginUI <- renderUI({
    div(class = "login-container",
        h2("Corporate Product Management System"),
        br(),
        textInput("username", "Username", placeholder = "Enter your username"),
        passwordInput("password", "Password", placeholder = "Enter your password"),
        actionButton("loginBtn", "Login", class = "btn btn-primary"),
        br(), br(),
        div(
          h4("Example Users:"),
          tags$ul(
            tags$li("Admin: admin/admin (full access)"),
            tags$li("Assembler: assembler1/assemble (assembly + logs)"),
            tags$li("Tester: tester1/test123 (testing + logs)")
          )
        )
    )
  })
  
  # Main menu UI - role-based options
  output$menuUI <- renderUI({
    req(state$logged_in)
    
    role_tag <- switch(state$role,
                       "admin" = span("ADMIN", class = "role-tag admin"),
                       "assembler" = span("ASSEMBLER", class = "role-tag assembler"),
                       "tester" = span("TESTER", class = "role-tag tester"))
    
    div(class = "container",
        h2(paste("Welcome,", state$user), role_tag),
        actionButton("logoutBtn", "Logout", class = "btn btn-danger nav-btn"),
        hr(),
        div(style = "text-align: center;",
            # Assembly button - only for admin and assembler
            if(state$role %in% c("admin", "assembler")) {
              tagList(
                actionButton("goToAssembly", "Assembly Form", 
                             class = "btn btn-primary btn-menu"),
                br()
              )
            },
            
            # Testing button - only for admin and tester
            if(state$role %in% c("admin", "tester")) {
              tagList(
                actionButton("goToTesting", "Testing Form", 
                             class = "btn btn-primary btn-menu"),
                br()
              )
            },
            
            # Log button - available to all roles
            actionButton("goToLog", "Audit Log", 
                         class = "btn btn-info btn-menu")
        )
    )
  })
  
  # Assembly form UI
  output$assemblyUI <- renderUI({
    req(state$logged_in)
    req(state$role %in% c("admin", "assembler"))
    
    tagList(
      div(class = "container",
          h2("Product Assembly Form"),
          div(
            actionButton("backToMenu1", "Back to Menu", class = "btn btn-secondary nav-btn"),
            actionButton("logoutBtn2", "Logout", class = "btn btn-danger nav-btn")
          ),
          hr(),
          
          div(class = "form-group",
              tags$label("Assembly Operator Name"),
              textInput("assemblyOperator", NULL, placeholder = "Enter full name")
          ),
          
          div(class = "form-group",
              tags$label("Assembly Date"),
              dateInput("assemblyDate", NULL, value = Sys.Date())
          ),
          
          actionButton("submitAssembly", "Submit Assembly Record", class = "btn btn-primary"),
          hr(),
          
          verbatimTextOutput("assemblyStatus"),
          hr(),
          
          h4("Assembled Units"),
          verbatimTextOutput("assembledUnitsList"),
          
          # Debug panel - only for admin
          if(state$role == "admin") {
            div(class = "debug-panel",
                h4("Admin Debug Tools"),
                actionButton("debugAddAssembly", "Add 5 Test Assemblies", class = "btn btn-info"),
                actionButton("debugResetAssembly", "Reset Assembly Log", class = "btn btn-warning")
            )
          }
      )
    )
  }u)
  
  # Testing form UI
  output$testingUI <- renderUI({
    req(state$logged_in)
    req(state$role %in% c("admin", "tester"))
    
    current_serial <- ifelse(state$next_test_index <= length(state$serial_numbers),
                             state$serial_numbers[state$next_test_index],
                             "No units available for testing")
    
    tagList(
      div(class = "container",
          h2("Product Testing Form"),
          div(
            actionButton("backToMenu2", "Back to Menu", class = "btn btn-secondary nav-btn"),
            actionButton("logoutBtn3", "Logout", class = "btn btn-danger nav-btn")
          ),
          hr(),
          
          p("Current Test Unit: ", 
            span(class = "serial-display", current_serial)),
          
          div(class = "form-group",
              tags$label("Test Operator Name"),
              textInput("testOperator", NULL, placeholder = "Enter full name")
          ),
          
          div(class = "form-group",
              tags$label("Test Date Range"),
              dateRangeInput("testDates", NULL, start = Sys.Date(), end = Sys.Date())
          ),
          
          div(class = "form-group",
              tags$label("Test Successful?"),
              checkboxInput("testSuccess", "Check if test succeeded", FALSE)
          ),
          
          actionButton("submitTest", "Submit Test Results", class = "btn btn-primary"),
          hr(),
          
          verbatimTextOutput("testStatus"),
          hr(),
          
          h4("Testing Progress"),
          verbatimTextOutput("testingProgress"),
          
          # Debug panel - only for admin
          if(state$role == "admin") {
            div(class = "debug-panel",
                h4("Admin Debug Tools"),
                actionButton("debugAddTesting", "Add 5 Test Results", class = "btn btn-info"),
                actionButton("debugResetTesting", "Reset Testing Log", class = "btn btn-warning"),
                actionButton("debugResetProgress", "Reset Testing Progress", class = "btn btn-warning")
            )
          }
      )
    )
  })
  
  # Log UI - available to all roles
  output$logUI <- renderUI({
    req(state$logged_in)
    
    tagList(
      div(class = "container",
          h2("Audit Log"),
          div(
            actionButton("backToMenu3", "Back to Menu", class = "btn btn-secondary nav-btn"),
            actionButton("logoutBtn4", "Logout", class = "btn btn-danger nav-btn")
          ),
          hr(),
          
          h3("Assembly Records"),
          DTOutput("assemblyLogTable"),
          hr(),
          
          h3("Testing Records"),
          DTOutput("testLogTable"),
          hr(),
          
          h4("System Summary"),
          verbatimTextOutput("systemSummary")
      )
    )
  })
  
  # Page routing
  output$currentPage <- renderUI({
    if (!state$logged_in) {
      return(uiOutput("loginUI"))
    }
    
    switch(state$current_page,
           "menu" = uiOutput("menuUI"),
           "assembly" = uiOutput("assemblyUI"),
           "testing" = uiOutput("testingUI"),
           "log" = uiOutput("logUI")
    )
  })
  
  # Login handler
  observeEvent(input$loginBtn, {
    username <- input$username
    password <- input$password
    
    # Find matching user
    user <- user_db[user_db$username == username & user_db$password == password, ]
    
    if (nrow(user) == 1) {
      state$logged_in <- TRUE
      state$user <- username
      state$role <- user$role
      state$current_page <- "menu"
    } else {
      showModal(modalDialog(
        title = "Login Failed",
        "Invalid username or password. Please try again.",
        easyClose = TRUE
      ))
    }
  })
  
  # Debug: Add multiple assemblies (admin only)
  observeEvent(input$debugAddAssembly, {
    req(state$role == "admin")
    
    showModal(modalDialog(
      title = "Debug Mode Activated",
      "Adding 5 test assemblies...",
      footer = NULL,
      easyClose = FALSE
    ))
    
    for (i in 1:5) {
      new_serial <- generate_serial()
      state$serial_numbers <- c(state$serial_numbers, new_serial)
      
      new_record <- data.frame(
        Serial = new_serial,
        Operator = paste("Debug Operator", i),
        Date = format(Sys.Date(), "%Y-%m-%d"),
        stringsAsFactors = FALSE
      )
      
      state$assembly_log <- rbind(state$assembly_log, new_record)
      Sys.sleep(0.2)
    }
    
    removeModal()
    showModal(modalDialog(
      title = "Debug Complete",
      "5 test assemblies added successfully!",
      easyClose = TRUE
    ))
  })
  
  # Debug: Add test results (admin only)
  observeEvent(input$debugAddTesting, {
    req(state$role == "admin")
    
    if (length(state$serial_numbers) == 0) {
      showModal(modalDialog(
        title = "Debug Error",
        "No assemblies available for testing",
        easyClose = TRUE
      ))
      return()
    }
    
    showModal(modalDialog(
      title = "Debug Mode Activated",
      "Adding 5 test results...",
      footer = NULL,
      easyClose = FALSE
    ))
    
    # Start from current position or beginning
    start_index <- state$next_test_index
    end_index <- min(start_index + 4, length(state$serial_numbers))
    
    for (i in start_index:end_index) {
      current_serial <- state$serial_numbers[i]
      
      new_test_record <- data.frame(
        Serial = current_serial,
        Operator = paste("Debug Tester", i),
        StartDate = format(Sys.Date() - sample(0:3, 1), "%Y-%m-%d"),
        EndDate = format(Sys.Date(), "%Y-%m-%d"),
        Result = sample(c("PASS", "FAIL"), 1, prob = c(0.8, 0.2)),
        stringsAsFactors = FALSE
      )
      
      state$test_log <- rbind(state$test_log, new_test_record)
      Sys.sleep(0.2)
    }
    
    # Update testing progress
    state$next_test_index <- end_index + 1
    
    removeModal()
    showModal(modalDialog(
      title = "Debug Complete",
      paste(end_index - start_index + 1, "test results added!"),
      easyClose = TRUE
    ))
  })
  
  # Debug: Reset assembly log (admin only)
  observeEvent(input$debugResetAssembly, {
    req(state$role == "admin")
    
    state$assembly_log <- data.frame(
      Serial = character(),
      Operator = character(),
      Date = character(),
      stringsAsFactors = FALSE
    )
    
    showModal(modalDialog(
      title = "Debug Action",
      "Assembly log has been reset",
      easyClose = TRUE
    ))
  })
  
  # Debug: Reset testing log (admin only)
  observeEvent(input$debugResetTesting, {
    req(state$role == "admin")
    
    state$test_log <- data.frame(
      Serial = character(),
      Operator = character(),
      StartDate = character(),
      EndDate = character(),
      Result = character(),
      stringsAsFactors = FALSE
    )
    
    showModal(modalDialog(
      title = "Debug Action",
      "Testing log has been reset",
      easyClose = TRUE
    ))
  })
  
  # Debug: Reset testing progress (admin only)
  observeEvent(input$debugResetProgress, {
    req(state$role == "admin")
    
    state$next_test_index <- 1
    showModal(modalDialog(
      title = "Debug Action",
      "Testing progress reset to first unit",
      easyClose = TRUE
    ))
  })
  
  # Navigation handlers
  observeEvent(input$goToAssembly, { state$current_page <- "assembly" })
  observeEvent(input$goToTesting, { state$current_page <- "testing" })
  observeEvent(input$goToLog, { state$current_page <- "log" })
  observeEvent(input$backToMenu1, { state$current_page <- "menu" })
  observeEvent(input$backToMenu2, { state$current_page <- "menu" })
  observeEvent(input$backToMenu3, { state$current_page <- "menu" })
  
  # Logout handlers
  logout <- function() {
    state$logged_in <- FALSE
    state$user <- ""
    state$role <- ""
    state$current_page <- "login"
    updateTextInput(session, "username", value = "")
    updateTextInput(session, "password", value = "")
  }
  
  observeEvent(input$logoutBtn, logout())
  observeEvent(input$logoutBtn2, logout())
  observeEvent(input$logoutBtn3, logout())
  observeEvent(input$logoutBtn4, logout())
  
  # Assembly submission
  observeEvent(input$submitAssembly, {
    if (input$assemblyOperator == "") {
      output$assemblyStatus <- renderText("Error: Operator name required")
      return()
    }
    
    new_serial <- generate_serial()
    state$serial_numbers <- c(state$serial_numbers, new_serial)
    
    new_record <- data.frame(
      Serial = new_serial,
      Operator = input$assemblyOperator,
      Date = format(input$assemblyDate, "%Y-%m-%d"),
      stringsAsFactors = FALSE
    )
    
    state$assembly_log <- rbind(state$assembly_log, new_record)
    
    output$assemblyStatus <- renderText({
      paste("✅ Assembly Recorded:\n",
            "Serial Number: ", new_serial, "\n",
            "Operator: ", input$assemblyOperator, "\n",
            "Date: ", format(input$assemblyDate, "%Y-%m-%d"))
    })
    
    output$assembledUnitsList <- renderText({
      paste("Assembled units:", paste(state$serial_numbers, collapse = ", "))
    })
    
    # Reset form
    updateTextInput(session, "assemblyOperator", value = "")
    updateDateInput(session, "assemblyDate", value = Sys.Date())
  })
  
  # Testing submission
  observeEvent(input$submitTest, {
    # Validation
    if (length(state$serial_numbers) == 0) {
      output$testStatus <- renderText("Error: No units assembled yet")
      return()
    }
    if (state$next_test_index > length(state$serial_numbers)) {
      output$testStatus <- renderText("Error: All units have been tested")
      return()
    }
    if (input$testOperator == "") {
      output$testStatus <- renderText("Error: Operator name required")
      return()
    }
    if (input$testDates[1] > input$testDates[2]) {
      output$testStatus <- renderText("Error: Invalid date range")
      return()
    }
    
    current_serial <- state$serial_numbers[state$next_test_index]
    
    # Add to test log
    new_test_record <- data.frame(
      Serial = current_serial,
      Operator = input$testOperator,
      StartDate = format(input$testDates[1], "%Y-%m-%d"),
      EndDate = format(input$testDates[2], "%Y-%m-%d"),
      Result = ifelse(input$testSuccess, "PASS", "FAIL"),
      stringsAsFactors = FALSE
    )
    
    state$test_log <- rbind(state$test_log, new_test_record)
    
    output$testStatus <- renderText({
      paste("✅ Test Recorded:\n",
            "Serial Number: ", current_serial, "\n",
            "Operator: ", input$testOperator, "\n",
            "Test Period: ", format(input$testDates[1], "%Y-%m-%d"), " to ",
            format(input$testDates[2], "%Y-%m-%d"), "\n",
            "Result: ", ifelse(input$testSuccess, "PASS", "FAIL"))
    })
    
    # Move to next test
    state$next_test_index <- state$next_test_index + 1
    
    # Update testing progress
    output$testingProgress <- renderText({
      remaining <- length(state$serial_numbers) - (state$next_test_index - 1)
      paste("Testing progress:", 
            state$next_test_index - 1, "/", length(state$serial_numbers),
            "units tested\n",
            remaining, "units remaining")
    })
    
    # Reset form for next test
    updateTextInput(session, "testOperator", value = "")
    updateCheckboxInput(session, "testSuccess", value = FALSE)
  })
  
  # Log tables
  output$assemblyLogTable <- renderDT({
    datatable(state$assembly_log, 
              options = list(pageLength = 10),
              class = "log-table",
              rownames = FALSE)
  })
  
  output$testLogTable <- renderDT({
    datatable(state$test_log, 
              options = list(pageLength = 10),
              class = "log-table",
              rownames = FALSE)
  })
  
  # System summary
  output$systemSummary <- renderText({
    paste(
      "System Status:\n",
      "User: ", state$user, " (", state$role, ")\n",
      "Total Assembled Units: ", length(state$serial_numbers), "\n",
      "Total Tested Units: ", nrow(state$test_log), "\n",
      "Next Test Serial: ", 
      ifelse(state$next_test_index <= length(state$serial_numbers),
             state$serial_numbers[state$next_test_index],
             "N/A"), "\n",
      "Last Serial Number Generated: ", 
      ifelse(length(state$serial_numbers) > 0,
             state$serial_numbers[length(state$serial_numbers)],
             "N/A")
    )
  })
}

shinyApp(ui = ui, server = server)