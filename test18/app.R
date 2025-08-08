# Enhanced Production Management System
# Version 6.3 - Multi-User ZPL Printing, PDF Fallback, and Standard Sizing

# Required packages
library(shiny)
library(shinythemes)
library(shinyjs)
library(DT)
library(RPostgres) 
library(DBI)
library(sodium)
library(baRcodeR)

# --- HELPER FUNCTIONS ---

# password handling
hash_password <- function(password) {
  sodium::password_store(password)
}

verify_password <- function(hash, password) {
  tryCatch(sodium::password_verify(hash, password), error = function(e) FALSE)
}


# --- ZPL HELPER FUNCTIONS ---

# Function to send raw ZPL text to a network printer
send_zpl_to_printer <- function(zpl_code, printer_ip, printer_port = 9100) {
  tryCatch({
    con <- socketConnection(host = printer_ip, port = printer_port, open = "w", timeout = 5)
    on.exit(close(con))
    writeLines(zpl_code, con)
    return(TRUE)
  }, error = function(e) {
    message(paste("ZPL Print Error:", Sys.time(), "- Failed to send to", printer_ip, ":", e$message))
    return(FALSE)
  })
}

# Function to generate ZPL for the Assembly Barcode (Code 128)
# Standard Label Size: 37.29mm wide x 25.93mm high
# At 203dpi (8 dots/mm): ~298 dots wide x 207 dots high
generate_assembly_zpl <- function(serial_number) {
  zpl_code <- paste0(
    "^XA",
    # Overall label is 298x207 dots
    # Barcode: Code 128, 70 dots high, show human-readable text
    "^FO30,40^BY2^BCN,70,Y,N,N^FD", serial_number, "^FS",
    # Text below barcode
    "^FO30,140^A0N,25,25^FD^FS",
    "^XZ"
  )
  return(zpl_code)
}

# Function to generate ZPL for the Packaging QR Code Label
# Standard Label Size: 37.29mm wide x 25.93mm high
# At 203dpi (8 dots/mm): ~298 dots wide x 207 dots high
generate_package_zpl <- function(package_serial, units_list) {
  units_string <- paste(units_list, collapse = ", ")
  
  zpl_code <- paste0(
    "^XA",
    # QR Code: Model 2, Magnification 4 (fits in ~140x140 dots)
    "^FO30,30^BQN,2,4^FDMA,", package_serial, "^FS",
    
    # Human-readable text for the package serial number, right of QR
    "^FO180,40^A0N,28,28^FDPackage:^FS",
    "^FO180,70^A0N,28,28^FD", package_serial, "^FS",
    
    # Human-readable text for the contents, below everything
    # Field Block: 280 dots wide, max 2 lines
    "^FO30,180^A0N,22,22^FB280,2,0,L,0^FDContains: ", units_string, "^FS",
    
    "^XZ"
  )
  return(zpl_code)
}


# --- PDF HELPER FUNCTIONS ---

# Single label PDF for Assembly
generate_assembly_label <- function(serial_number, output_pdf_path) {
  path_sans_ext <- tools::file_path_sans_ext(output_pdf_path)
  baRcodeR::create_PDF(
    Labels = serial_number, name = path_sans_ext, type = "linear", Fsz = 16,
    numrow = 1, numcol = 1, page_width = 3.5, page_height = 2,
    width_margin = 0.25, height_margin = 0.25
  )
}

# Single label PDF for Packaging
generate_package_label <- function(package_serial, units_list, output_pdf_path) {
  path_sans_ext <- tools::file_path_sans_ext(output_pdf_path)
  label_content <- paste0(
    package_serial, "\nContains: ", paste(units_list, collapse = ", ")
  )
  baRcodeR::create_PDF(
    Labels = label_content, name = path_sans_ext, type = "matrix", ErrCorr = "H",
    Fsz = 10, numrow = 1, numcol = 1, page_width = 4, page_height = 4
  )
}

# Batch PDF creation for logs
create_batch_pdf <- function(labels_to_print, output_path, barcode_type) {
  path_sans_ext <- tools::file_path_sans_ext(output_path)
  
  if (barcode_type == "linear") {
    formatting_args <- list(
      type = "linear", Fsz = 16,
      numrow = 1, numcol = 1, page_width = 3.5, page_height = 2,
      width_margin = 0.25, height_margin = 0.25
    )
  } else { # matrix (QR)
    formatting_args <- list(
      type = "matrix", ErrCorr = "H", Fsz = 10,
      numrow = 1, numcol = 1, page_width = 4, page_height = 4
    )
  }
  
  all_args <- c(
    list(Labels = labels_to_print, name = path_sans_ext),
    formatting_args
  )
  
  do.call(baRcodeR::create_PDF, all_args)
}


# --- UI DEFINITION ---
ui <- fluidPage(
  useShinyjs(),
  theme = shinytheme("flatly"),
  tags$head(
    tags$script(HTML("
      $(document).on('keypress', function(e) {
        if (e.which == 13) { // Enter key
          e.preventDefault();
          
          if ($('#username').is(':focus') || $('#password').is(':focus')) {
            $('#loginBtn').click();
          }
          else if ($('#assemblyOperator').is(':focus')) {
            $('#submitAssembly').click();
          }
          else if ($('#testOperator').is(':focus')) {
            $('#submitTest').click();
          }
          else if ($('#packagingOperator').is(':focus')) {
            $('#submitPackaging').click();
          }
        }
      });
      
      $(document).on('click', '#goToAssembly', function() {
        Shiny.setInputValue('goToAssembly', Math.random());
      });
      
      $(document).on('click', '#goToTesting', function() {
        Shiny.setInputValue('goToTesting', Math.random());
      });
      
      $(document).on('click', '#goToPackaging', function() {
        Shiny.setInputValue('goToPackaging', Math.random());
      });
      
      $(document).on('click', '#goToLog', function() {
        Shiny.setInputValue('goToLog', Math.random());
      });
      
      $(document).on('click', '#goToAccountManagement', function() {
        Shiny.setInputValue('goToAccountManagement', Math.random());
      });
      
      $(document).on('click', '#goToLogManagement', function() {
        Shiny.setInputValue('goToLogManagement', Math.random());
      });
    ")),
    tags$style(HTML("
      :root {
        --primary: #3498db;
        --success: #2ecc71;
        --warning: #f39c12;
        --danger: #e74c3c;
        --dark: #2c3e50;
        --light: #ecf0f1;
        --admin: #9b59b6;
      }
      
      body {
        font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif;
        background-color: #f8f9fa;
        color: #343a40;
        line-height: 1.6;
      }
      
      .page-container {
        max-width: 1200px;
        margin: 0 auto;
        padding: 20px;
      }
      
      .card {
        background: white;
        border-radius: 10px;
        box-shadow: 0 4px 12px rgba(0,0,0,0.05);
        margin-bottom: 25px;
        overflow: hidden;
        transition: transform 0.3s ease, box-shadow 0.3s ease;
      }
      
      .card:hover {
        transform: translateY(-5px);
        box-shadow: 0 6px 15px rgba(0,0,0,0.1);
      }
      
      .card-header {
        background-color: var(--dark);
        color: white;
        padding: 15px 20px;
        font-weight: 600;
        font-size: 1.2rem;
      }
      
      .card-header.admin-header {
        background: linear-gradient(135deg, var(--admin), #8e44ad);
      }
      
      .card-body {
        padding: 25px;
      }
      
      .login-container {
        max-width: 450px;
        margin: 80px auto;
        background: white;
        border-radius: 12px;
        overflow: hidden;
        box-shadow: 0 10px 30px rgba(0,0,0,0.08);
      }
      
      .login-header {
        background: linear-gradient(135deg, var(--primary), #1a5276);
        color: white;
        padding: 25px;
        text-align: center;
      }
      
      .login-body {
        padding: 30px;
      }
      
      .form-group {
        margin-bottom: 25px;
      }
      
      .form-control {
        border-radius: 6px;
        padding: 12px 15px;
        border: 1px solid #ddd;
        transition: border 0.3s ease;
      }
      
      .form-control:focus {
        border-color: var(--primary);
        box-shadow: 0 0 0 0.2rem rgba(52,152,219,0.25);
      }
      
      .btn {
        border-radius: 6px;
        padding: 12px 20px;
        font-weight: 600;
        transition: all 0.3s ease;
        border: none;
        margin: 2px;
      }
      
      .btn-primary { background: var(--primary); }
      .btn-success { background: var(--success); }
      .btn-warning { background: var(--warning); }
      .btn-danger { background: var(--danger); }
      .btn-admin { background: var(--admin); color: white; }
      
      .btn:hover {
        transform: translateY(-2px);
        box-shadow: 0 4px 8px rgba(0,0,0,0.1);
      }
      
      .btn:active { transform: translateY(0); }
      .btn-block { display: block; width: 100%; }
      .btn-sm { padding: 6px 12px; font-size: 0.875rem; }
      
      .dashboard-card {
        text-align: center;
        padding: 25px;
        cursor: pointer;
        border-radius: 10px;
        color: white;
        margin-bottom: 20px;
        transition: all 0.3s ease;
      }
      
      .dashboard-card:hover { transform: translateY(-5px); }
      .dashboard-card i { font-size: 2.5rem; margin-bottom: 15px; }
      .dashboard-card h3 { font-size: 1.4rem; margin-bottom: 10px; font-weight: 600; }
      .dashboard-card p { font-size: 0.95rem; opacity: 0.9; }
      
      .card-assembly { background: linear-gradient(135deg, #3498db, #2980b9); }
      .card-testing { background: linear-gradient(135deg, #f39c12, #e67e22); }
      .card-packaging { background: linear-gradient(135deg, #2ecc71, #27ae60); }
      .card-logs { background: linear-gradient(135deg, #9b59b6, #8e44ad); }
      .card-admin { background: linear-gradient(135deg, #e74c3c, #c0392b); }
      .card-log-management { background: linear-gradient(135deg, #34495e, #2c3e50); }
      
      .status-badge {
        display: inline-block;
        padding: 5px 12px;
        border-radius: 50px;
        font-size: 0.85rem;
        font-weight: 600;
      }
      
      .badge-success { background-color: rgba(46, 204, 113, 0.15); color: #27ae60; }
      .badge-danger { background-color: rgba(231, 76, 60, 0.15); color: #c0392b; }
      .badge-info { background-color: rgba(52, 152, 219, 0.15); color: #2980b9; }
      .badge-admin { background-color: rgba(155, 89, 182, 0.15); color: #8e44ad; }
      
      .serial-display, .package-display {
        font-family: 'Courier New', monospace;
        font-size: 1.3rem;
        font-weight: bold;
        padding: 10px 15px;
        border-radius: 6px;
        display: inline-block;
        margin: 10px 0;
      }
      
      .serial-display {
        color: #2980b9;
        background: rgba(52, 152, 219, 0.1);
      }
      
      .package-display {
        color: #27ae60;
        background: rgba(46, 204, 113, 0.1);
      }
      
      .action-feedback {
        padding: 15px;
        border-radius: 8px;
        margin: 20px 0;
        font-weight: 500;
      }
      
      .feedback-success {
        background: rgba(46, 204, 113, 0.15);
        color: #27ae60;
        border-left: 4px solid #27ae60;
      }
      
      .feedback-error {
        background: rgba(231, 76, 60, 0.15);
        color: #c0392b;
        border-left: 4px solid #c0392b;
      }
      
      .feedback-warning {
        background: rgba(243, 156, 18, 0.15);
        color: #d68910;
        border-left: 4px solid #d68910;
      }
      
      .stats-grid {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(200px, 1fr));
        gap: 20px;
        margin: 25px 0;
      }
      
      .stat-card {
        background: white;
        border-radius: 8px;
        padding: 20px;
        text-align: center;
        box-shadow: 0 2px 5px rgba(0,0,0,0.05);
      }
      
      .stat-card h3 {
        font-size: 2rem;
        margin: 10px 0;
        color: var(--primary);
      }
      
      .user-header {
        display: flex;
        align-items: center;
        justify-content: space-between;
        margin-bottom: 25px;
        padding-bottom: 15px;
        border-bottom: 1px solid #eee;
      }
      
      .user-info { display: flex; align-items: center; }
      
      .user-avatar {
        width: 60px;
        height: 60px;
        border-radius: 50%;
        background: var(--primary);
        color: white;
        display: flex;
        align-items: center;
        justify-content: center;
        font-size: 1.8rem;
        font-weight: bold;
        margin-right: 15px;
      }
      
      .progress-container {
        background: #f8f9fa;
        border-radius: 8px;
        padding: 20px;
        margin: 20px 0;
      }
      
      .admin-only {
        background: rgba(155, 89, 182, 0.05);
        border-left: 4px solid var(--admin);
        padding: 15px;
        margin: 15px 0;
        border-radius: 4px;
      }
      
      .account-card {
        background: white;
        border: 1px solid #dee2e6;
        border-radius: 8px;
        padding: 20px;
        margin-bottom: 15px;
        transition: box-shadow 0.3s ease;
      }
      
      .account-card:hover { box-shadow: 0 4px 8px rgba(0,0,0,0.1); }
      
      .account-header {
        display: flex;
        justify-content: space-between;
        align-items: center;
        margin-bottom: 10px;
      }
      
      .account-info { display: flex; align-items: center; }
      
      .account-avatar {
        width: 40px;
        height: 40px;
        border-radius: 50%;
        background: var(--primary);
        color: white;
        display: flex;
        align-items: center;
        justify-content: center;
        font-weight: bold;
        margin-right: 15px;
      }
      
      .danger-zone {
        background: rgba(231, 76, 60, 0.05);
        border: 1px solid rgba(231, 76, 60, 0.2);
        border-radius: 8px;
        padding: 20px;
        margin-top: 30px;
      }
      
      .log-actions {
        display: flex;
        gap: 10px;
        margin-bottom: 20px;
        flex-wrap: wrap;
      }
      
      .confirm-delete {
        background: rgba(231, 76, 60, 0.1);
        border: 1px solid rgba(231, 76, 60, 0.3);
        border-radius: 8px;
        padding: 15px;
        margin: 10px 0;
      }
    "))
  ),
  
  div(class = "page-container",
      uiOutput("currentPage")
  )
)

# --- SERVER LOGIC ---
server <- function(input, output, session) {
  
  # --- Application Configuration ---
  PACKAGING_BATCH_SIZE <- 5
  
  # --- Database Configuration ---
  db_config <- list(
    host = Sys.getenv("DB_HOST", "localhost"),
    port = as.numeric(Sys.getenv("DB_PORT", "5432")),
    dbname = Sys.getenv("DB_NAME", "bruh2"),
    user = Sys.getenv("DB_USER", "postgres"),
    password = Sys.getenv("DB_PASS", "admin")
  )
  
  con <- tryCatch({
    dbConnect(RPostgres::Postgres(),
              host = db_config$host, port = db_config$port,
              dbname = db_config$dbname, user = db_config$user,
              password = db_config$password)
  }, error = function(e) {
    message("Database connection failed: ", e$message)
    showModal(modalDialog(
      title = "Database Connection Error",
      div(
        p("Failed to connect to the database. Please check your configuration."),
        p(strong("Driver Note:"), "This app now uses the 'RPostgres' package.")
      ),
      easyClose = FALSE
    ))
    return(NULL)
  })
  
  onStop(function() {
    if (!is.null(con)) {
      dbDisconnect(con)
    }
  })
  
  # --- Reactive State & Triggers ---
  state <- reactiveValues(
    current_page = "login",
    logged_in = FALSE, user = "", full_name = "", role = "",
    printer_ip = "" # Holds the logged-in user's printer IP
  )
  triggers <- reactiveValues(
    assembly = 0, test = 0, package = 0, users = 0
  )
  last_assembly_serial <- reactiveVal()
  last_package_serial <- reactiveVal()
  last_package_units <- reactiveVal()
  
  # --- Reactive Data Queries ---
  assembly_log_data <- reactive({
    triggers$assembly
    req(con)
    tryCatch(dbGetQuery(con, "SELECT * FROM assembly_log ORDER BY id DESC"), 
             error = function(e) { message("Error fetching assembly data: ", e$message); data.frame() })
  })
  
  test_log_data <- reactive({
    triggers$test
    req(con)
    tryCatch(dbGetQuery(con, "SELECT * FROM test_log ORDER BY id DESC"), 
             error = function(e) { message("Error fetching test data: ", e$message); data.frame() })
  })
  
  package_log_data <- reactive({
    triggers$package
    req(con)
    tryCatch({
      query <- "
        SELECT pl.*, STRING_AGG(pu.unit_serial, ', ') AS unit_serials
        FROM package_log pl
        LEFT JOIN packaged_units pu ON pl.package_serial = pu.package_serial
        GROUP BY pl.id, pl.package_serial, pl.operator_name, pl.package_date
        ORDER BY pl.id DESC"
      dbGetQuery(con, query)
    }, error = function(e) { message("Error fetching package data: ", e$message); data.frame() })
  })
  
  all_users_data <- reactive({
    triggers$users
    req(state$role == "admin", con)
    tryCatch(dbGetQuery(con, "SELECT username, full_name, role FROM users ORDER BY username"), 
             error = function(e) { message("Error fetching user data: ", e$message); data.frame() })
  })
  
  all_assembled_serials <- reactive({
    log_data <- assembly_log_data()
    if (nrow(log_data) > 0) log_data$serial_number else character(0)
  })
  
  get_available_for_packaging <- reactive({
    triggers$test; triggers$package
    req(con)
    tryCatch({
      query <- "
        SELECT t.serial_number FROM test_log t
        WHERE t.result = 'PASS' AND NOT EXISTS (
          SELECT 1 FROM packaged_units pu WHERE pu.unit_serial = t.serial_number
        )"
      dbGetQuery(con, query)$serial_number
    }, error = function(e) { message("Error fetching available units: ", e$message); character(0) })
  })
  
  # --- Personalized Stat Reactives ---
  user_assembly_count <- reactive({
    req(state$logged_in)
    data <- assembly_log_data()
    nrow(data[data$operator_name == state$full_name, ])
  })
  
  user_test_count <- reactive({
    req(state$logged_in)
    data <- test_log_data()
    nrow(data[data$operator_name == state$full_name, ])
  })
  
  user_package_count <- reactive({
    req(state$logged_in)
    data <- package_log_data()
    nrow(data[data$operator_name == state$full_name, ])
  })
  
  
  # --- UI Render Functions ---
  output$loginUI <- renderUI({
    if (is.null(con)) {
      return(
        div(class = "login-container",
            div(class = "login-header", style="background: var(--danger);", h2("Database Error")),
            div(class = "login-body",
                p("Could not connect to the database. The application cannot start."),
                p("Please check your database configuration and environment variables.")
            )
        )
      )
    }
    div(class = "login-container",
        div(class = "login-header",
            h2("Production Management System", style = "margin: 0;"),
        ),
        div(class = "login-body",
            div(class = "form-group",
                tags$label("Username", class = "font-weight-bold"),
                tags$div(
                  class = "input-group",
                  tags$input(id = "username", type = "text", class = "form-control", 
                             placeholder = "Enter your username", autocomplete = "username")
                )
            ),
            div(class = "form-group",
                tags$label("Password", class = "font-weight-bold"),
                tags$div(
                  class = "input-group",
                  tags$input(id = "password", type = "password", class = "form-control", 
                             placeholder = "Enter your password", autocomplete = "current-password")
                )
            ),
            actionButton("loginBtn", "Login", class = "btn btn-primary btn-block"),
            hr(),
            div(class = "text-center",
                p("", 
                  class = "text-muted", style = "font-size: 0.85rem;"),
                p("Need an account? Contact your system administrator", class = "text-center")
            )
        )
    )
  })
  
  output$menuUI <- renderUI({
    req(state$logged_in)
    div(
      div(class = "user-header",
          div(class = "user-info",
              div(class = "user-avatar", substring(state$full_name, 1, 1)),
              div(
                h3(paste("Welcome,", state$full_name), style = "margin: 0;"),
                p(paste("🔐", toupper(state$role), "•", state$user), class = "text-muted", style = "margin: 0;")
              )
          ),
          div(
            actionButton("showPrinterSettings", "🖨️ Printer Settings", class = "btn btn-outline-secondary"),
            actionButton("logoutBtn", "🚪 Logout", class = "btn btn-outline-danger")
          )
      ),
      if (state$role == 'admin') {
        div(class = "stats-grid",
            div(class = "stat-card",
                div("🔧", style = "font-size: 2rem; color: var(--primary);"),
                h3(nrow(assembly_log_data())), p("Total Units Assembled")
            ),
            div(class = "stat-card",
                div("🧪", style = "font-size: 2rem; color: var(--warning);"),
                h3(nrow(test_log_data())), p("Total Units Tested")
            ),
            div(class = "stat-card",
                div("📦", style = "font-size: 2rem; color: var(--success);"),
                h3(nrow(package_log_data())), p("Total Packages Created")
            ),
            div(class = "stat-card",
                div("📋", style = "font-size: 2rem; color: var(--info);"),
                h3(nrow(assembly_log_data()) + nrow(test_log_data()) + nrow(package_log_data())),
                p("Total System Records")
            )
        )
      } else {
        div(class = "stats-grid",
            if (state$role %in% c('assembler')) {
              tagList(
                div(class = "stat-card",
                    div("🙋‍♂️", style = "font-size: 2rem; color: var(--primary);"),
                    h3(user_assembly_count()), p("Units You Assembled")
                ),
                div(class = "stat-card",
                    div("🔧", style = "font-size: 2rem; color: var(--dark);"),
                    h3(nrow(assembly_log_data())), p("Total Units Assembled")
                )
              )
            },
            if (state$role %in% c('tester')) {
              tagList(
                div(class = "stat-card",
                    div("🙋‍♂️", style = "font-size: 2rem; color: var(--warning);"),
                    h3(user_test_count()), p("Units You Tested")
                ),
                div(class = "stat-card",
                    div("🧪", style = "font-size: 2rem; color: var(--dark);"),
                    h3(nrow(test_log_data())), p("Total Units Tested")
                )
              )
            },
            if (state$role %in% c('packager')) {
              tagList(
                div(class = "stat-card",
                    div("🙋‍♂️", style = "font-size: 2rem; color: var(--success);"),
                    h3(user_package_count()), p("Packages You Created")
                ),
                div(class = "stat-card",
                    div("📦", style = "font-size: 2rem; color: var(--dark);"),
                    h3(nrow(package_log_data())), p("Total Packages Created")
                )
              )
            }
        )
      },
      div(class = "row",
          if(state$role %in% c("admin", "assembler")) {
            div(class = "col-md-6",
                div(class = "dashboard-card card-assembly", id = "goToAssembly",
                    div("🔧", style = "font-size: 3rem;"), h3("Assembly"),
                    p("Record newly assembled units")
                )
            )
          },
          if(state$role %in% c("admin", "tester")) {
            div(class = "col-md-6",
                div(class = "dashboard-card card-testing", id = "goToTesting",
                    div("🧪", style = "font-size: 3rem;"), h3("Testing"),
                    p("Perform quality testing")
                )
            )
          },
          if(state$role %in% c("admin", "packager")) {
            div(class = "col-md-6",
                div(class = "dashboard-card card-packaging", id = "goToPackaging",
                    div("📦", style = "font-size: 3rem;"), h3("Packaging"),
                    p("Package completed units")
                )
            )
          },
          div(class = "col-md-6",
              div(class = "dashboard-card card-logs", id = "goToLog",
                  div("📋", style = "font-size: 3rem;"), h3("Audit Log"),
                  p("View your past records")
              )
          ),
          if(state$role == "admin") {
            div(class = "col-md-6",
                div(class = "dashboard-card card-admin", id = "goToAccountManagement",
                    div("👥", style = "font-size: 3rem;"), h3("Account Management"),
                    p("Manage user accounts")
                )
            )
          },
          if(state$role == "admin") {
            div(class = "col-md-6",
                div(class = "dashboard-card card-log-management", id = "goToLogManagement",
                    div("🗃️", style = "font-size: 3rem;"), h3("Data Management"),
                    p("Manage system data")
                )
            )
          }
      )
    )
  })
  
  output$assemblyUI <- renderUI({
    req(state$logged_in, state$role %in% c("admin", "assembler"))
    recent_serials <- head(all_assembled_serials(), 5)
    tagList(
      div(class = "card",
          div(class = "card-header", "🔧 Product Assembly"),
          div(class = "card-body",
              actionButton("backToMenu1", "← Back to Menu", class = "btn btn-outline-secondary"), hr(),
              div(class = "form-group",
                  tags$label("Operator Name", class = "font-weight-bold"),
                  tags$input(id = "assemblyOperator", type = "text", class = "form-control", value = state$full_name)
              ),
              div(class = "form-group",
                  tags$label("Assembly Date", class = "font-weight-bold"),
                  dateInput("assemblyDate", NULL, value = Sys.Date(), width = "100%")
              ),
              actionButton("submitAssembly", "🔧 Submit Assembly", class = "btn btn-primary"), hr(),
              uiOutput("assemblyActionFeedbackUI"),
              div(class = "progress-container",
                  h5("📊 Recent Assembly Activity"),
                  div(class = "serial-display", 
                      if(length(recent_serials) > 0) paste(recent_serials, collapse = ", ") else "No units assembled yet"
                  ),
                  p(paste("Total units assembled:", length(all_assembled_serials())))
              )
          )
      )
    )
  })
  
  output$testingUI <- renderUI({
    req(state$logged_in, state$role %in% c("admin", "tester"))
    assembled <- all_assembled_serials()
    tested <- test_log_data()$serial_number
    units_to_test <- setdiff(assembled, tested)
    current_serial <- if(length(units_to_test) > 0) units_to_test[1] else "No units available for testing"
    tagList(
      div(class = "card",
          div(class = "card-header", "🧪 Product Testing"),
          div(class = "card-body",
              actionButton("backToMenu2", "← Back to Menu", class = "btn btn-outline-secondary"), hr(),
              div(class = "text-center",
                  h5("🎯 Current Test Unit"),
                  div(class = "serial-display", current_serial)
              ),
              div(class = "form-group",
                  tags$label("Operator Name", class = "font-weight-bold"),
                  tags$input(id = "testOperator", type = "text", class = "form-control", value = state$full_name)
              ),
              div(class = "form-group",
                  tags$label("Test Date Range", class = "font-weight-bold"),
                  dateRangeInput("testDates", NULL, start = Sys.Date(), end = Sys.Date(), width = "100%")
              ),
              div(class = "form-group",
                  tags$label("Test Result", class = "font-weight-bold"),
                  selectInput("testResult", NULL, choices = c("PASS" = "PASS", "FAIL" = "FAIL"), width="100%")
              ),
              actionButton("submitTest", "🧪 Submit Test Results", class = "btn btn-primary"), hr(),
              uiOutput("testActionFeedbackUI"),
              div(class = "progress-container",
                  h5("📈 Testing Progress"),
                  p(paste("⏳ Untested Units:", length(units_to_test))),
                  p(paste("✅ Total Tests Completed:", length(tested)))
              )
          )
      )
    )
  })
  
  output$packagingUI <- renderUI({
    req(state$logged_in, state$role %in% c("admin", "packager"))
    available_units <- get_available_for_packaging()
    tagList(
      div(class = "card",
          div(class = "card-header", "📦 Product Packaging"),
          div(class = "card-body",
              actionButton("backToMenu4", "← Back to Menu", class = "btn btn-outline-secondary"), hr(),
              div(class = "progress-container",
                  h5("📊 Packaging Status"),
                  div(class = "stats-grid",
                      div(class = "stat-card", h3(length(available_units)), p("Available Units")),
                      div(class = "stat-card", h3(floor(length(available_units) / PACKAGING_BATCH_SIZE)), p("Packages Possible"))
                  )
              ),
              if(length(available_units) >= PACKAGING_BATCH_SIZE) {
                tagList(
                  hr(),
                  div(class = "text-center",
                      h5(paste0("📋 Next Package Units (", PACKAGING_BATCH_SIZE, ")")),
                      div(class = "package-display", paste(head(available_units, PACKAGING_BATCH_SIZE), collapse = ", "))
                  ),
                  div(class = "form-group",
                      tags$label("Operator Name", class = "font-weight-bold"),
                      textInput("packagingOperator", NULL, value = state$full_name)
                  ),
                  div(class = "form-group",
                      tags$label("Packaging Date", class = "font-weight-bold"),
                      dateInput("packagingDate", NULL, value = Sys.Date(), width = "100%")
                  ),
                  actionButton("submitPackaging", "📦 Create Package", class = "btn btn-success")
                )
              } else {
                div(class = "text-center",
                    p(paste("⚠️ At least", PACKAGING_BATCH_SIZE, "passed units are required."), 
                      class="text-muted", style="font-size: 1.1rem; padding: 20px;"))
              },
              hr(),
              uiOutput("packagingActionFeedbackUI")
          )
      )
    )
  })
  
  output$logUI <- renderUI({
    req(state$logged_in)
    tagList(
      div(class = "card",
          div(class = "card-header", "📋 System Audit Log"),
          div(class = "card-body",
              actionButton("backToMenu3", "← Back to Menu", class = "btn btn-outline-secondary"),
              hr(),
              fluidRow(
                column(4,
                       selectInput("logPageLength", "Entries per page:",
                                   choices = c(10, 25, 50, 100), selected = 10)
                ),
                column(8,
                       p(class = "text-muted", style = "margin-top: 30px;",
                         "Select rows in the tables below to enable printing options.")
                )
              ),
              hr(),
              tabsetPanel(
                tabPanel("🔧 Assembly", br(),
                         uiOutput("assemblyLogActionsUI"), hr(),
                         DTOutput("assemblyLogTable")
                ),
                tabPanel("🧪 Testing", br(),
                         uiOutput("testLogActionsUI"), hr(),
                         DTOutput("testLogTable")
                ),
                tabPanel("📦 Packaging", br(),
                         uiOutput("packageLogActionsUI"), hr(),
                         DTOutput("packageLogTable")
                )
              )
          )
      )
    )
  })
  
  output$accountManagementUI <- renderUI({
    req(state$logged_in, state$role == "admin")
    users <- all_users_data()
    tagList(
      div(class = "card",
          div(class = "card-header admin-header", "👥 Account Management"),
          div(class = "card-body",
              actionButton("backToMenuAccount", "← Back to Menu", class = "btn btn-outline-secondary"), hr(),
              div(class = "admin-only",
                  h5("🔐 Create New Account"),
                  p("Passwords are encrypted. Roles control access.", class = "text-muted"),
                  fluidRow(
                    column(6, textInput("newUsername", "Username", placeholder = "Enter username")),
                    column(6, textInput("newFullName", "Full Name", placeholder = "Enter full name"))
                  ),
                  fluidRow(
                    column(6, passwordInput("newPassword", "Password", placeholder = "Enter password")),
                    column(6, selectInput("newRole", "Role", 
                                          choices = c("assembler", "tester", "packager")))
                  ),
                  actionButton("createAccount", "🔐 Create Account", class = "btn btn-success"), br(), br()
              ),
              uiOutput("accountManagementStatus"),
              h5("👥 Existing Accounts"),
              div(id = "userAccounts",
                  if(nrow(users) > 0) {
                    lapply(1:nrow(users), function(i) {
                      user <- users[i, ]
                      div(class = "account-card",
                          div(class = "account-header",
                              div(class = "account-info",
                                  div(class = "account-avatar", substring(user$full_name, 1, 1)),
                                  div(
                                    h5(user$full_name, style = "margin: 0;"),
                                    p(paste("@", user$username, "•", toupper(user$role)), 
                                      class = "text-muted", style = "margin: 0;")
                                  )
                              ),
                              div(
                                if(user$username != state$user) {
                                  tagList(
                                    actionButton(paste0("editUser_", user$username), "✏️ Edit", class = "btn btn-warning btn-sm"),
                                    actionButton(paste0("deleteUser_", user$username), "🗑️ Delete", class = "btn btn-danger btn-sm")
                                  )
                                } else {
                                  span(class = "badge badge-admin", "👑 Current User")
                                }
                              )
                          )
                      )
                    })
                  } else {
                    p("No users found.", class = "text-muted")
                  }
              )
          )
      )
    )
  })
  
  output$logManagementUI <- renderUI({
    req(state$logged_in, state$role == "admin")
    assembly_count <- nrow(assembly_log_data())
    test_count <- nrow(test_log_data())
    package_count <- nrow(package_log_data())
    tagList(
      div(class = "card",
          div(class = "card-header admin-header", "🗃️ Data Management"),
          div(class = "card-body",
              actionButton("backToMenuLog", "← Back to Menu", class = "btn btn-outline-secondary"), hr(),
              div(class = "admin-only",
                  h5("📊 Database Statistics"),
                  div(class = "stats-grid",
                      div(class = "stat-card", h3(assembly_count), p("Assembly Records")),
                      div(class = "stat-card", h3(test_count), p("Test Records")),
                      div(class = "stat-card", h3(package_count), p("Package Records"))
                  )
              ),
              uiOutput("logManagementStatus"),
              div(class = "admin-only",
                  h5("📥 Full Data Export"),
                  p("Export all system data for backup or analysis purposes."),
                  div(class = "log-actions",
                      downloadButton("exportAssembly", "📋 Export Assembly", class = "btn btn-info btn-sm"),
                      downloadButton("exportTest", "🧪 Export Test", class = "btn btn-info btn-sm"),
                      downloadButton("exportPackage", "📦 Export Package", class = "btn btn-info btn-sm"),
                      downloadButton("exportAll", "📁 Export All", class = "btn btn-primary")
                  )
              ),
              hr(),
              div(class = "danger-zone",
                  h5("⚠️ Danger Zone", style = "color: var(--danger);"),
                  p("These actions are permanent and will reset serial numbers. Use with extreme caution."),
                  div(class = "log-actions",
                      actionButton("showDeleteOptions", "🗑️ Purge Records", class = "btn btn-danger")
                  ),
                  conditionalPanel(
                    condition = "input.showDeleteOptions > 0",
                    div(class = "confirm-delete",
                        h6("Select data to purge:", style = "color: var(--danger);"),
                        p("⚠️ WARNING: This will permanently delete all selected records and reset serial counters!"),
                        checkboxInput("confirmDelete", "I understand this action is permanent and resets serials.", FALSE), br(),
                        conditionalPanel(
                          condition = "input.confirmDelete",
                          div(class = "log-actions",
                              actionButton("deleteAllAssembly", "🗑️ Purge ALL Prod Data", class = "btn btn-dange-smr"),
                              actionButton("deleteAllTest", "🗑️ Purge Test Logs", class = "btn btn-danger btn-sm"),
                              actionButton("deleteAllPackage", "🗑️ Purge Package Logs", class = "btn btn-danger btn-sm")
                          )
                        )
                    )
                  )
              )
          )
      )
    )
  })
  
  # --- Page Routing ---
  output$currentPage <- renderUI({
    if (!state$logged_in) return(uiOutput("loginUI"))
    switch(state$current_page,
           "menu" = uiOutput("menuUI"),
           "assembly" = uiOutput("assemblyUI"),
           "testing" = uiOutput("testingUI"),
           "packaging" = uiOutput("packagingUI"),
           "log" = uiOutput("logUI"),
           "account_management" = uiOutput("accountManagementUI"),
           "log_management" = uiOutput("logManagementUI")
    )
  })
  
  observeEvent(input$goToAssembly, { if(state$role %in% c("admin", "assembler")) state$current_page <- "assembly" })
  observeEvent(input$goToTesting, { if(state$role %in% c("admin", "tester")) state$current_page <- "testing" })
  observeEvent(input$goToPackaging, { if(state$role %in% c("admin", "packager")) state$current_page <- "packaging" })
  observeEvent(input$goToLog, { state$current_page <- "log" })
  observeEvent(input$goToAccountManagement, { if(state$role == "admin") state$current_page <- "account_management" })
  observeEvent(input$goToLogManagement, { if(state$role == "admin") state$current_page <- "log_management" })
  
  observeEvent(input$backToMenu1, { state$current_page <- "menu" })
  observeEvent(input$backToMenu2, { state$current_page <- "menu" })
  observeEvent(input$backToMenu3, { state$current_page <- "menu" })
  observeEvent(input$backToMenu4, { state$current_page <- "menu" })
  observeEvent(input$backToMenuAccount, { state$current_page <- "menu" })
  observeEvent(input$backToMenuLog, { state$current_page <- "menu" })
  
  
  # --- SERVER LOGIC ---
  
  observeEvent(input$loginBtn, {
    req(input$username, input$password, con)
    query <- "SELECT password, full_name, role, printer_ip FROM users WHERE username = $1"
    user_data <- tryCatch(dbGetQuery(con, query, params = list(trimws(input$username))),
                          error = function(e) { message("Login query error: ", e$message); data.frame() })
    if (nrow(user_data) == 1) {
      if (verify_password(user_data$password, input$password)) {
        state$logged_in <- TRUE
        state$user <- trimws(input$username)
        state$full_name <- user_data$full_name
        state$role <- user_data$role
        state$printer_ip <- ifelse(is.na(user_data$printer_ip), "", user_data$printer_ip)
        state$current_page <- "menu"
        triggers$users <- triggers$users + 1
        updateTextInput(session, "username", value = "")
        updateTextInput(session, "password", value = "")
      } else {
        showModal(modalDialog(title = "🔒 Auth Failed", "Invalid username or password.", easyClose = TRUE))
      }
    } else {
      showModal(modalDialog(title = "🔒 Auth Failed", "Invalid username or password.", easyClose = TRUE))
    }
  })
  
  observeEvent(input$logoutBtn, {
    state$logged_in <- FALSE; state$user <- ""; state$full_name <- ""; state$role <- ""; state$printer_ip <- ""
    state$current_page <- "login"; last_assembly_serial(NULL); last_package_serial(NULL)
    last_package_units(NULL); updateTextInput(session, "username", value = "")
    updateTextInput(session, "password", value = "")
  })
  
  # --- Account and Printer Management ---
  observeEvent(input$createAccount, {
    req(state$role == "admin", input$newUsername, input$newFullName, input$newPassword, input$newRole, con)
    if (!is.null(session$userData$creating_account) && session$userData$creating_account) return()
    session$userData$creating_account <- TRUE
    
    existing_user <- dbGetQuery(con, "SELECT username FROM users WHERE username = $1", params = list(trimws(input$newUsername)))
    if (nrow(existing_user) > 0) {
      output$accountManagementStatus <- renderUI({div(class = "action-feedback feedback-error", "❌ Username already exists!")})
      session$userData$creating_account <- FALSE
      return()
    }
    
    query <- "INSERT INTO users (username, password, full_name, role) VALUES ($1, $2, $3, $4)"
    tryCatch({
      dbExecute(con, query, params = list(trimws(input$newUsername), hash_password(input$newPassword),
                                          trimws(input$newFullName), input$newRole))
      updateTextInput(session, "newUsername", value = ""); updateTextInput(session, "newFullName", value = "")
      updateTextInput(session, "newPassword", value = ""); updateSelectInput(session, "newRole", selected = "assembler")
      output$accountManagementStatus <- renderUI({div(class = "action-feedback feedback-success", "✅ account created for ", tags$b(input$newFullName))})
      triggers$users <- triggers$users + 1
    }, error = function(e) {
      output$accountManagementStatus <- renderUI({div(class = "action-feedback feedback-error", "❌ Failed to create account.")})
    }, finally = {
      session$userData$creating_account <- FALSE
    })
  })
  
  observe({
    req(state$current_page == "account_management")
    users_df <- all_users_data()
    if (nrow(users_df) > 0) {
      lapply(1:nrow(users_df), function(i) {
        user_for_this_iteration <- users_df[i, ]
        
        observeEvent(input[[paste0("editUser_", user_for_this_iteration$username)]], {
          req(state$role == "admin")
          if (user_for_this_iteration$username == state$user) {
            output$accountManagementStatus <- renderUI({ div(class = "action-feedback feedback-error", "❌ Cannot edit your own account!") })
            return()
          }
          if (user_for_this_iteration$role == "admin") {
            output$accountManagementStatus <- renderUI({ div(class = "action-feedback feedback-error", "❌ Cannot edit other admin accounts!") })
            return()
          }
          showModal(modalDialog(
            title = paste("✏️ Edit Account:", user_for_this_iteration$full_name), size = "m",
            textInput("editUsername", "Username", value = user_for_this_iteration$username),
            textInput("editFullName", "Full Name", value = user_for_this_iteration$full_name),
            passwordInput("editPassword", "New Password (leave blank to keep current)"),
            selectInput("editRole", "Role", choices = c("assembler", "tester", "packager"), selected = user_for_this_iteration$role),
            footer = tagList(actionButton("saveUserEdit", "💾 Save Changes", class = "btn btn-primary"), modalButton("Cancel")),
            easyClose = FALSE
          ))
          session$userData$userToEdit <- user_for_this_iteration$username
        })
        
        observeEvent(input[[paste0("deleteUser_", user_for_this_iteration$username)]], {
          req(state$role == "admin")
          if (user_for_this_iteration$username == state$user) {
            output$accountManagementStatus <- renderUI({ div(class = "action-feedback feedback-error", "❌ Cannot delete your own account!") })
            return()
          }
          if (user_for_this_iteration$role == "admin") {
            output$accountManagementStatus <- renderUI({ div(class = "action-feedback feedback-error", "❌ Cannot delete other admin accounts!") })
            return()
          }
          showModal(modalDialog(
            title = "🗑️ Confirm Account Deletion",
            div(p("Are you sure you want to delete the account for ", tags$b(user_for_this_iteration$username), "?"),
                p("⚠️ This action cannot be undone!", style = "color: red; font-weight: bold;")),
            footer = tagList(actionButton("confirmDeleteUser", "🗑️ Yes, Delete", class = "btn btn-danger"), modalButton("Cancel")),
            easyClose = FALSE
          ))
          session$userData$userToDelete <- user_for_this_iteration$username
        })
      })
    }
  })
  
  observeEvent(input$saveUserEdit, {
    req(state$role == "admin", session$userData$userToEdit, con)
    if (input$editUsername != session$userData$userToEdit) {
      existing_user <- dbGetQuery(con, "SELECT username FROM users WHERE username = $1", params = list(trimws(input$editUsername)))
      if (nrow(existing_user) > 0) {
        output$accountManagementStatus <- renderUI({div(class = "action-feedback feedback-error", "❌ Username already exists!")})
        return()
      }
    }
    tryCatch({
      if (input$editPassword != "") {
        query <- "UPDATE users SET username = $1, full_name = $2, role = $3, password = $4 WHERE username = $5"
        params <- list(trimws(input$editUsername), trimws(input$editFullName), input$editRole, 
                       hash_password(input$editPassword), session$userData$userToEdit)
      } else {
        query <- "UPDATE users SET username = $1, full_name = $2, role = $3 WHERE username = $4"
        params <- list(trimws(input$editUsername), trimws(input$editFullName), input$editRole, session$userData$userToEdit)
      }
      dbExecute(con, query, params = params)
      triggers$users <- triggers$users + 1
      output$accountManagementStatus <- renderUI({div(class = "action-feedback feedback-success", "✅ Account updated for ", tags$b(input$editFullName))})
      removeModal()
    }, error = function(e) {
      output$accountManagementStatus <- renderUI({div(class = "action-feedback feedback-error", "❌ Failed to update account.")})
    })
  })
  
  observeEvent(input$confirmDeleteUser, {
    req(state$role == "admin", session$userData$userToDelete, con)
    tryCatch({
      dbExecute(con, "DELETE FROM users WHERE username = $1", params = list(session$userData$userToDelete))
      triggers$users <- triggers$users + 1
      output$accountManagementStatus <- renderUI({div(class = "action-feedback feedback-success", "✅ Account deleted.")})
      removeModal()
    }, error = function(e) {
      output$accountManagementStatus <- renderUI({div(class = "action-feedback feedback-error", "❌ Failed to delete account.")})
    })
  })
  
  # --- Business Logic with ZPL Printing ---
  observeEvent(input$submitAssembly, {
    req(input$assemblyOperator, input$assemblyDate, con)
    tryCatch({
      insert_query <- "INSERT INTO assembly_log (operator_name, assembly_date, serial_number) VALUES ($1, $2, 'PENDING') RETURNING id"
      result <- dbGetQuery(con, insert_query, params = list(input$assemblyOperator, as.character(input$assemblyDate)))
      new_id <- result$id
      new_serial <- paste0(sprintf("%04d", new_id), format(Sys.Date(), "%m%y"))
      update_query <- "UPDATE assembly_log SET serial_number = $1 WHERE id = $2"
      dbExecute(con, update_query, params = list(new_serial, new_id))
      triggers$assembly <- triggers$assembly + 1
      last_assembly_serial(new_serial)
      
      output$assemblyActionFeedbackUI <- renderUI({
        div(class = "action-feedback feedback-success", "✅ Assembly Recorded: ", tags$b(new_serial), hr(),
            div(class = "text-center",
                if(nchar(state$printer_ip) > 6) { # Conditionally show button
                  actionButton("printAssemblyLabel", "🖨️ Print to Zebra", class = "btn btn-success")
                },
                actionButton("viewAssemblyZPL", "📄 View ZPL Code", class = "btn btn-outline-secondary btn-sm"),
                downloadButton("downloadAssemblyLabel", "🏷️ Download Label (PDF)", class = "btn btn-info")
            )
        )
      })
    }, error = function(e) {
      output$assemblyActionFeedbackUI <- renderUI({div(class = "action-feedback feedback-error", "❌ Failed to record assembly.")})
    })
  })
  
  observeEvent(input$printAssemblyLabel, {
    req(last_assembly_serial(), state$printer_ip)
    if (nchar(state$printer_ip) < 7) {
      showNotification("❌ No printer configured. Please go to 'Printer Settings' in the menu to set one.", type = "error", duration = 8)
      return()
    }
    showNotification("Generating ZPL and sending to printer...", type = "message", duration = 3)
    zpl_to_print <- generate_assembly_zpl(serial_number = last_assembly_serial())
    success <- send_zpl_to_printer(zpl_to_print, printer_ip = state$printer_ip)
    if (success) {
      showNotification("✅ Label successfully sent to printer.", type = "message", duration = 5)
    } else {
      showNotification("❌ Error: Could not connect to printer. Check IP and network.", type = "error", duration = 10)
    }
  })
  
  observeEvent(input$viewAssemblyZPL, {
    req(last_assembly_serial())
    zpl_code <- generate_assembly_zpl(serial_number = last_assembly_serial())
    showModal(modalDialog(
      title = "Raw ZPL Code for Assembly Label",
      tags$pre(style="white-space: pre-wrap; word-wrap: break-word;", zpl_code),
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  })
  
  output$downloadAssemblyLabel <- downloadHandler(
    filename = function() { paste0("assembly-label-", last_assembly_serial(), ".pdf") },
    content = function(file) {
      req(last_assembly_serial())
      withProgress(message = 'Generating PDF Label...', value = 0.5, {
        generate_assembly_label(serial_number = last_assembly_serial(), output_pdf_path = file)
      })
    }
  )
  
  observeEvent(input$submitTest, {
    req(input$testOperator, input$testDates, input$testResult, con)
    assembled <- all_assembled_serials()
    tested <- test_log_data()$serial_number
    units_to_test <- setdiff(assembled, tested)
    
    if (length(units_to_test) == 0) {
      output$testActionFeedbackUI <- renderUI({div(class = "action-feedback feedback-warning", "⚠️ No more units available to test.")})
      return()
    }
    current_serial <- units_to_test[1]
    query <- "INSERT INTO test_log (serial_number, operator_name, start_date, end_date, result) VALUES ($1, $2, $3, $4, $5)"
    tryCatch({
      dbExecute(con, query, params = list(current_serial, input$testOperator, as.character(input$testDates[1]),
                                          as.character(input$testDates[2]), input$testResult))
      triggers$test <- triggers$test + 1
      result_color <- if(input$testResult == "PASS") "feedback-success" else "feedback-error"
      output$testActionFeedbackUI <- renderUI({div(class = paste("action-feedback", result_color), "Test for ", tags$b(current_serial), " recorded as ", tags$b(input$testResult))})
    }, error = function(e) {
      output$testActionFeedbackUI <- renderUI({div(class = "action-feedback feedback-error", "❌ Failed to record test results.")})
    })
  })
  
  observeEvent(input$submitPackaging, {
    req(input$packagingOperator, input$packagingDate, con)
    available_units <- get_available_for_packaging()
    if (length(available_units) < PACKAGING_BATCH_SIZE) {
      output$packagingActionFeedbackUI <- renderUI({div(class = "action-feedback feedback-error", "❌ Not enough units.")})
      return()
    }
    units_to_package <- head(available_units, PACKAGING_BATCH_SIZE)
    
    package_serial <- NULL 
    
    tryCatch({
      dbBegin(con)
      insert_query <- "INSERT INTO package_log (operator_name, package_date, package_serial) VALUES ($1, $2, 'PENDING') RETURNING id"
      res <- dbSendQuery(con, insert_query, params = list(input$packagingOperator, as.character(input$packagingDate)))
      new_id <- dbFetch(res)$id
      dbClearResult(res)
      
      package_serial <- paste0("PKG", sprintf("%04d", new_id), format(Sys.Date(), "%m%y"))
      update_query <- "UPDATE package_log SET package_serial = $1 WHERE id = $2"
      dbExecute(con, update_query, params = list(package_serial, new_id))
      
      for(unit in units_to_package) {
        q2 <- "INSERT INTO packaged_units (package_serial, unit_serial) VALUES ($1, $2)"
        dbExecute(con, q2, params = list(package_serial, unit))
      }
      dbCommit(con)
      
      triggers$package <- triggers$package + 1
      triggers$test <- triggers$test + 1
      last_package_serial(package_serial)
      last_package_units(units_to_package)
      
      output$packagingActionFeedbackUI <- renderUI({
        div(class = "action-feedback feedback-success", "✅ Package ", tags$b(package_serial), " created!", hr(),
            div(class = "text-center",
                if(nchar(state$printer_ip) > 6) {
                  actionButton("printPackageLabel", "🖨️ Print QR Label (ZPL)", class = "btn btn-success")
                },
                actionButton("viewPackageZPL", "📄 View ZPL Code", class = "btn btn-outline-secondary btn-sm"),
                downloadButton("downloadPackageLabel", "🏷️ Download QR Label (PDF)", class = "btn btn-info")
            )
        )
      })
      
    }, error = function(e) {
      message("Database transaction failed: ", e$message)
      dbRollback(con)
      output$packagingActionFeedbackUI <- renderUI({div(class = "action-feedback feedback-error", "❌ DB transaction failed. All changes have been rolled back.")})
    })
  })
  
  observeEvent(input$printPackageLabel, {
    req(last_package_serial(), last_package_units(), state$printer_ip)
    if (nchar(state$printer_ip) < 7) {
      showNotification("❌ No printer configured. Please go to 'Printer Settings' in the menu to set one.", type = "error", duration = 8)
      return()
    }
    showNotification("Generating QR ZPL and sending to printer...", type = "message", duration = 3)
    zpl_to_print <- generate_package_zpl(
      package_serial = last_package_serial(),
      units_list = last_package_units()
    )
    success <- send_zpl_to_printer(zpl_to_print, printer_ip = state$printer_ip)
    if (success) {
      showNotification("✅ Package label sent to printer.", type = "message", duration = 5)
    } else {
      showNotification("❌ Error: Could not connect to printer.", type = "error", duration = 10)
    }
  })
  
  observeEvent(input$viewPackageZPL, {
    req(last_package_serial(), last_package_units())
    zpl_code <- generate_package_zpl(
      package_serial = last_package_serial(),
      units_list = last_package_units()
    )
    showModal(modalDialog(
      title = "Raw ZPL Code for Package Label",
      tags$pre(style="white-space: pre-wrap; word-wrap: break-word;", zpl_code),
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  })
  
  output$downloadPackageLabel <- downloadHandler(
    filename = function() { paste0("package-label-", last_package_serial(), ".pdf") },
    content = function(file) {
      req(last_package_serial(), last_package_units())
      withProgress(message = 'Generating QR PDF Label...', value = 0.5, {
        generate_package_label(package_serial = last_package_serial(), units_list = last_package_units(), output_pdf_path = file)
      })
    }
  )
  
  # --- Data Download/Delete and Log Actions ---
  
  output$exportAssembly <- downloadHandler(
    filename = function() { paste("assembly_log_FULL_", Sys.Date(), ".csv", sep = "") },
    content = function(file) {
      req(state$role == "admin")
      write.csv(assembly_log_data(), file, row.names = FALSE)
    }
  )
  
  output$exportTest <- downloadHandler(
    filename = function() { paste("test_log_FULL_", Sys.Date(), ".csv", sep = "") },
    content = function(file) {
      req(state$role == "admin")
      write.csv(test_log_data(), file, row.names = FALSE)
    }
  )
  
  output$exportPackage <- downloadHandler(
    filename = function() { paste("package_log_FULL_", Sys.Date(), ".csv", sep = "") },
    content = function(file) {
      req(state$role == "admin")
      write.csv(package_log_data(), file, row.names = FALSE)
    }
  )
  
  output$exportAll <- downloadHandler(
    filename = function() { paste("all_system_data_", Sys.Date(), ".zip", sep = "") },
    content = function(file) {
      req(state$role == "admin")
      temp_dir <- tempdir()
      files_to_zip <- c(
        file.path(temp_dir, "assembly_log.csv"),
        file.path(temp_dir, "test_log.csv"),
        file.path(temp_dir, "package_log.csv"),
        file.path(temp_dir, "users.csv")
      )
      write.csv(assembly_log_data(), files_to_zip[1], row.names = FALSE)
      write.csv(test_log_data(), files_to_zip[2], row.names = FALSE)
      write.csv(package_log_data(), files_to_zip[3], row.names = FALSE)
      write.csv(all_users_data(), files_to_zip[4], row.names = FALSE)
      zip(file, files = files_to_zip, flags = "-j")
    }
  )
  
  # --- UI for Log Action Buttons ---
  render_log_actions <- function(prefix) {
    renderUI({
      req(input[[paste0(prefix, "LogTable_rows_selected")]])
      tagList(
        if(nchar(state$printer_ip) > 6) {
          actionButton(paste0("printSelected", tools::toTitleCase(prefix)), "🖨️ Print Selected (ZPL)", class="btn-success btn-sm")
        },
        actionButton(paste0("viewZPLSelected", tools::toTitleCase(prefix)), "📄 View Selected ZPL", class="btn-outline-secondary btn-sm"),
        downloadButton(paste0("downloadSelected", tools::toTitleCase(prefix)), "🏷️ Download Selected (PDF)", class="btn-info btn-sm")
      )
    })
  }
  
  output$assemblyLogActionsUI <- render_log_actions("assembly")
  output$testLogActionsUI <- render_log_actions("test")
  output$packageLogActionsUI <- render_log_actions("package")
  
  
  # --- Server Logic for Log Action Buttons ---
  
  # Assembly Log Actions
  observeEvent(input$printSelectedAssembly, {
    req(input$assemblyLogTable_rows_selected, state$printer_ip)
    data <- if (state$role == 'admin') assembly_log_data() else assembly_log_data()[assembly_log_data()$operator_name == state$full_name, ]
    selected_serials <- data[input$assemblyLogTable_rows_selected, "serial_number"]
    
    all_zpl <- sapply(selected_serials, generate_assembly_zpl)
    combined_zpl <- paste(all_zpl, collapse = "\n")
    
    success <- send_zpl_to_printer(combined_zpl, state$printer_ip)
    if (success) {
      showNotification(paste("✅ Sent", length(selected_serials), "labels to printer."), type = "message")
    } else {
      showNotification("❌ Error: Could not send labels to printer.", type = "error")
    }
  })
  
  observeEvent(input$viewZPLSelectedAssembly, {
    req(input$assemblyLogTable_rows_selected)
    data <- if (state$role == 'admin') assembly_log_data() else assembly_log_data()[assembly_log_data()$operator_name == state$full_name, ]
    selected_serials <- data[input$assemblyLogTable_rows_selected, "serial_number"]
    all_zpl <- sapply(selected_serials, generate_assembly_zpl)
    combined_zpl <- paste(all_zpl, collapse = "\n\n---\n\n")
    showModal(modalDialog(title = "Combined ZPL for Selected Assembly Labels",
                          tags$textarea(combined_zpl, rows=15, style="width:100%; font-family:monospace;"),
                          easyClose = TRUE))
  })
  
  output$downloadSelectedAssembly <- downloadHandler(
    filename = function() { paste0("selected-assembly-labels-", Sys.Date(), ".pdf") },
    content = function(file) {
      req(input$assemblyLogTable_rows_selected)
      data <- if (state$role == 'admin') assembly_log_data() else assembly_log_data()[assembly_log_data()$operator_name == state$full_name, ]
      selected_data <- data[input$assemblyLogTable_rows_selected, ]
      withProgress(message = 'Generating Batch PDF...', value = 0.5, {
        create_batch_pdf(labels_to_print = selected_data$serial_number, output_path = file, barcode_type = "linear")
      })
    }
  )
  
  # Test Log Actions (Note: Test labels are the same as assembly labels)
  observeEvent(input$printSelectedTest, {
    req(input$testLogTable_rows_selected, state$printer_ip)
    data <- if (state$role == 'admin') test_log_data() else test_log_data()[test_log_data()$operator_name == state$full_name, ]
    selected_serials <- data[input$testLogTable_rows_selected, "serial_number"]
    all_zpl <- sapply(selected_serials, generate_assembly_zpl)
    combined_zpl <- paste(all_zpl, collapse = "\n")
    success <- send_zpl_to_printer(combined_zpl, state$printer_ip)
    if (success) showNotification(paste("✅ Sent", length(selected_serials), "labels to printer."), type = "message")
    else showNotification("❌ Error sending labels.", type = "error")
  })
  

  output$downloadSelectedTest <- downloadHandler(
    filename = function() { paste0("selected-test-labels-", Sys.Date(), ".pdf") },
    content = function(file) {
      req(input$testLogTable_rows_selected)
      data <- if (state$role == 'admin') test_log_data() else test_log_data()[test_log_data()$operator_name == state$full_name, ]
      selected_data <- data[input$testLogTable_rows_selected, ]
      withProgress(message = 'Generating Batch PDF...', value = 0.5, {
        create_batch_pdf(labels_to_print = selected_data$serial_number, output_path = file, barcode_type = "linear")
      })
    }
  )
  
  # Package Log Actions
  observeEvent(input$printSelectedPackage, {
    req(input$packageLogTable_rows_selected, state$printer_ip)
    data <- if (state$role == 'admin') package_log_data() else package_log_data()[package_log_data()$operator_name == state$full_name, ]
    selected_data <- data[input$packageLogTable_rows_selected, ]
    
    all_zpl <- apply(selected_data, 1, function(row) {
      units <- strsplit(row["unit_serials"], ", ")[[1]]
      generate_package_zpl(row["package_serial"], units)
    })
    combined_zpl <- paste(all_zpl, collapse = "\n")
    
    success <- send_zpl_to_printer(combined_zpl, state$printer_ip)
    if (success) showNotification(paste("✅ Sent", nrow(selected_data), "package labels to printer."), type = "message")
    else showNotification("❌ Error sending labels.", type = "error")
  })
  
  observeEvent(input$viewZPLSelectedPackage, {
    req(input$packageLogTable_rows_selected)
    data <- if (state$role == 'admin') package_log_data() else package_log_data()[package_log_data()$operator_name == state$full_name, ]
    selected_data <- data[input$packageLogTable_rows_selected, ]
    
    all_zpl <- apply(selected_data, 1, function(row) {
      units <- strsplit(row["unit_serials"], ", ")[[1]]
      generate_package_zpl(row["package_serial"], units)
    })
    combined_zpl <- paste(all_zpl, collapse = "\n\n---\n\n")
    showModal(modalDialog(title = "Combined ZPL for Selected Package Labels",
                          tags$textarea(combined_zpl, rows=15, style="width:100%; font-family:monospace;"),
                          easyClose = TRUE))
  })
  
  output$downloadSelectedPackage <- downloadHandler(
    filename = function() { paste0("selected-package-labels-", Sys.Date(), ".pdf") },
    content = function(file) {
      req(input$packageLogTable_rows_selected)
      data <- if (state$role == 'admin') package_log_data() else package_log_data()[package_log_data()$operator_name == state$full_name, ]
      selected_data <- data[input$packageLogTable_rows_selected, ]
      labels_to_print <- paste0(selected_data$package_serial, "\nContains: ", selected_data$unit_serials)
      withProgress(message = 'Generating Batch PDF...', value = 0.5, {
        create_batch_pdf(labels_to_print = labels_to_print, output_path = file, barcode_type = "matrix")
      })
    }
  )
  
  # --- Danger Zone Logic ---
  
  observeEvent(input$deleteAllAssembly, {
    req(state$role == "admin", input$confirmDelete, con)
    tryCatch({
      dbExecute(con, "TRUNCATE TABLE assembly_log RESTART IDENTITY CASCADE;")
      triggers$assembly <- triggers$assembly + 1
      triggers$test <- triggers$test + 1
      triggers$package <- triggers$package + 1
      output$logManagementStatus <- renderUI({
        div(class = "action-feedback feedback-success", "✅ ALL production data has been purged and serial numbers have been reset.")
      })
    }, error = function(e) {
      output$logManagementStatus <- renderUI({div(class = "action-feedback feedback-error", "❌ Failed to purge assembly data.")})
    })
  })
  
  observeEvent(input$deleteAllTest, {
    req(state$role == "admin", input$confirmDelete, con)
    tryCatch({
      dbExecute(con, "TRUNCATE TABLE test_log RESTART IDENTITY;")
      triggers$test <- triggers$test + 1
      output$logManagementStatus <- renderUI({div(class = "action-feedback feedback-success", "✅ All test records purged.")})
    }, error = function(e) {
      output$logManagementStatus <- renderUI({div(class = "action-feedback feedback-error", "❌ Failed to purge test records.")})
    })
  })
  
  observeEvent(input$deleteAllPackage, {
    req(state$role == "admin", input$confirmDelete, con)
    tryCatch({
      dbExecute(con, "TRUNCATE TABLE package_log RESTART IDENTITY CASCADE;")
      triggers$package <- triggers$package + 1
      output$logManagementStatus <- renderUI({div(class = "action-feedback feedback-success", "✅ All package records purged.")})
    }, error = function(e) {
      output$logManagementStatus <- renderUI({div(class = "action-feedback feedback-error", "❌ Failed to purge package records.")})
    })
  })
  
  
  # --- DataTables with Dynamic Page Length & Personalized View ---
  output$assemblyLogTable <- renderDT({
    req(input$logPageLength)
    data <- assembly_log_data()
    if (state$role != 'admin') {
      data <- data[data$operator_name == state$full_name, ]
    }
    datatable(data, extensions = 'Buttons', options = list(pageLength = as.numeric(input$logPageLength), dom = 'Bfrtip', buttons = c('copy', 'csv', 'excel'), scrollX = TRUE, order = list(list(0, 'desc'))), rownames = FALSE) %>%
      formatStyle(columns = colnames(data), fontSize = '90%')
  })
  
  output$testLogTable <- renderDT({
    req(input$logPageLength)
    data <- test_log_data()
    if (state$role != 'admin') {
      data <- data[data$operator_name == state$full_name, ]
    }
    datatable(data, extensions = 'Buttons', options = list(pageLength = as.numeric(input$logPageLength), dom = 'Bfrtip', buttons = c('copy', 'csv', 'excel'), scrollX = TRUE, order = list(list(0, 'desc'))), rownames = FALSE) %>%
      formatStyle("result", backgroundColor = styleEqual(c("PASS", "FAIL"), c("#d4edda", "#f8d7da")), fontWeight = "bold") %>%
      formatStyle(columns = colnames(data), fontSize = '90%')
  })
  
  output$packageLogTable <- renderDT({
    req(input$logPageLength)
    data <- package_log_data()
    if (state$role != 'admin') {
      data <- data[data$operator_name == state$full_name, ]
    }
    datatable(data, extensions = 'Buttons', options = list(pageLength = as.numeric(input$logPageLength), dom = 'Bfrtip', buttons = c('copy', 'csv', 'excel'), scrollX = TRUE, order = list(list(0, 'desc'))), rownames = FALSE) %>%
      formatStyle(columns = colnames(data), fontSize = '90%')
  })
}

# --- Shiny App Initialization ---
shinyApp(ui = ui, server = server)