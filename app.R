library(shiny)
library(bslib)
library(filelock)

# --- Configuration ---
DATA_DIR <- "data"
DATA_FILE <- file.path(DATA_DIR, "responses.csv")
LOCK_FILE <- file.path(DATA_DIR, "responses.csv.lock")

# Define Survey Questions here for easy editing
# Type: text, numeric, select, radio
QUESTIONS <- list(
  list(id = "name", type = "text", label = "Name (Optional)"),
  list(id = "rating", type = "radio", label = "How would you rate the meeting?", 
       choices = c("Excellent", "Good", "Average", "Poor")),
  list(id = "comments", type = "text_area", label = "Any additional feedback?"),
  list(id = "followup", type = "select", label = "Should we schedule a follow-up?", 
       choices = c("Yes", "No", "Maybe"))
)

# --- Helper Functions ---

# Function to safely append data using file locking
save_response <- function(data_list) {
  # Ensure data directory exists
  if (!dir.exists(DATA_DIR)) dir.create(DATA_DIR)
  
  # Create a data frame from the list (ensure all inputs are chars/compatible)
  df <- as.data.frame(data_list, stringsAsFactors = FALSE)
  df$timestamp <- Sys.time()
  
  # Acquire exclusive lock
  lock <- lock(LOCK_FILE, timeout = 10000) # Wait up to 10s
  on.exit(unlock(lock))
  
  # Check if file exists to determine if we need headers
  file_exists <- file.exists(DATA_FILE)
  
  tryCatch({
    write.table(
      df, 
      file = DATA_FILE, 
      append = file_exists, 
      sep = ",", 
      row.names = FALSE, 
      col.names = !file_exists
    )
    return(TRUE)
  }, error = function(e) {
    message("Error writing to file: ", e$message)
    return(FALSE)
  })
}

# --- UI ---
ui <- page_fluid(
  theme = bs_theme(version = 5, bootswatch = "minty"),
  
  titlePanel("Group Meeting Survey"),
  
  layout_columns(
    col_widths = c(12, 8, 12), # Centered column on desktop
    
    # Survey Card
    card(
      card_header("Please fill out the survey below"),
      card_body(
        # Dynamically generate UI elements based on QUESTIONS list
        lapply(QUESTIONS, function(q) {
          if (q$type == "text") {
            textInput(q$id, q$label)
          } else if (q$type == "text_area") {
            textAreaInput(q$id, q$label, rows = 3)
          } else if (q$type == "numeric") {
            numericInput(q$id, q$label, value = 0)
          } else if (q$type == "radio") {
            radioButtons(q$id, q$label, choices = q$choices)
          } else if (q$type == "select") {
            selectInput(q$id, q$label, choices = q$choices)
          }
        }),
        actionButton("submit", "Submit Survey", class = "btn-primary w-100")
      )
    ),
    
    # Admin / Download Section (Usually you might hide this behind a password or URL param)
    card(
      card_header("Admin Actions"),
      card_body(
        p(class = "text-muted", "Export collected data to CSV."),
        downloadButton("download_data", "Download Results")
      )
    )
  )
)

# --- Server ---
server <- function(input, output, session) {
  
  # Handle Submission
  observeEvent(input$submit, {
    # 1. Collect inputs
    response_data <- lapply(QUESTIONS, function(q) {
      val <- input[[q$id]]
      if (is.null(val)) return(NA)
      return(val)
    })
    names(response_data) <- sapply(QUESTIONS, function(q) q$id)
    
    # 2. Save data safely
    success <- save_response(response_data)
    
    # 3. Show feedback
    if (success) {
      showModal(modalDialog(
        title = "Thank You!",
        "Your response has been recorded safely.",
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
      
      # Optional: Reset inputs
      for (q in QUESTIONS) {
        # This is a simple reset, specific reset logic might vary by input type
        if (q$type == "text" || q$type == "text_area") {
          updateTextInput(session, q$id, value = "")
        }
        # Add other resets as needed
      }
    } else {
      showModal(modalDialog(
        title = "Error",
        "There was a problem saving your response. Please try again.",
        easyClose = TRUE
      ))
    }
  })
  
  # Handle Download
  output$download_data <- downloadHandler(
    filename = function() {
      paste("survey-results-", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      # Use the same locking mechanism to read safely if high traffic
      lock <- lock(LOCK_FILE, timeout = 5000)
      on.exit(unlock(lock))
      
      if (file.exists(DATA_FILE)) {
        file.copy(DATA_FILE, file)
      } else {
        # Create empty file with headers if no data yet
        headers <- sapply(QUESTIONS, function(q) q$id)
        headers <- c(headers, "timestamp")
        write.csv(data.frame(matrix(ncol = length(headers), nrow = 0, dimnames=list(NULL, headers))), file)
      }
    }
  )
}

shinyApp(ui, server)
