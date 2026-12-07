# ---------------------------
# Load packages
# ---------------------------

library(shiny)
library(bslib)
library(dplyr)
library(tuneR)
library(seewave)
library(DT)

# ---------------------------
# Audio File locations
# ---------------------------

#Path to audio file folder.
audio_path <- "[LOCAL_PATH]"

# ---------------------------
# Load assessment data
# ---------------------------

#Path to the RDS file containing the assessment data.
assessment_data <- readRDS(
  "[LOCAL_PATH]"
)

# ---------------------------
# Define where assessed data will be stored after the app is closed
# ---------------------------

# Define where assessment data will be saved
# Change "[LOCAL_PATH]" to the desired path on your local machine.
assessment_file <- file.path(
  "[LOCAL_PATH]",
  "Lotti_Assessments.csv"
)

# Create the assessments folder if it doesn't exist
dir.create(
  dirname(assessment_file),
  showWarnings = FALSE,
  recursive = TRUE
)

# ---------------------------
# Selection tables
# ---------------------------

selection_tables <- assessment_data %>%
  filter(!is.na(image_path)) %>%
  distinct(selection_table) %>%
  arrange(selection_table) %>%
  pull(selection_table)

# ---------------------------
# User Interface
# ---------------------------
ui <- fluidPage(

  # Specify some image dimensions.
  tags$head(
  tags$style(HTML("
    #processedPlot img {
      max-width: 100%;
      max-height: 300px;
      width: auto;
      height: auto;
      object-fit: contain;
    }
  "))
 ),

  # Set page theme
  theme = bs_theme(version = 5, bootswatch = "slate"),

  # Set the title
  titlePanel("Lotti App Quality Checker"),

  sidebarLayout(

    # LEFT-HAND SIDEBAR
    sidebarPanel(

      h4("Navigation"),

      actionButton("btn_prev", "Previous"),
      actionButton("btn_next", "Next"),

      br(), br(),

      h4("Call assessment"),

      # Observer identity
      selectInput(
        inputId = "observer_id",
        label = "Observer ID:",
        choices = c("JRE", "AJdC"),
        selected = "JRE"
      ),

      # Overlapping bird call
      radioButtons(
        inputId = "overlapping_call",
        label = "Does another bird call overlap with this call?",
        choices = c("No", "Yes"),
        selected = "No",
        inline = TRUE
      ),

      # Attrition
      selectInput(
        inputId = "attrition",
        label = "Percentage of the call that has undergone attrition?",
        choices = c(
          "Not assessed" = "",
          "0%" = "0",
          "25%" = "25",
          "50%" = "50",
          "75%" = "75",
          "100%" = "100"
        ),
        selected = ""
      ),

      # External noise
      selectInput(
        inputId = "external_noise",
        label = "Percentage of the figure that contains external noise?",
        choices = c(
          "Not assessed" = "",
          "0%" = "0",
          "25%" = "25",
          "50%" = "50",
          "75%" = "75",
          "100%" = "100"
        ),
        selected = ""
      ),

      # Comments
      textAreaInput(
        inputId = "comments",
        label = "Additional comments:",
        placeholder = "Enter any observations here in a concise and repeatable form with an '_' separating each comment.",
        rows = 4,
        width = "100%"
      ),

      br(),

      # Save and download
      actionButton("save", "Save Assessment"),

      br(), br(),

      downloadButton("download", "Download Data")
    ),

    # MAIN PANEL
    mainPanel(

      # Select selection table
      selectInput(
        inputId = "selection_table",
        label = "Select a selection table:",
        choices = selection_tables,
        selected = selection_tables[1]
      ),

      br(),

      # Display spectrograms side by side
      fluidRow(

        column(
          width = 6,
          h4("Original Raven selection"),
          plotOutput("originalPlot",
          height = "300px")
        ),

        column(
          width = 6,
          h4("Processed Lotti output"),
          imageOutput("processedPlot",
          height = "300px")
        )
      ),

      br(),

      h5("Data for current call:"),

      br(),

      # Information about current call
      verbatimTextOutput("info"),
 
      br(),

      h5("Debugging Information for .wav file:"),

      br(),

      # Temporary diagnostic output
      verbatimTextOutput("wav_debug"),
      
      # Displaying already saved data.
      br(),
      hr(),
      
      h3("Saved Assessment Data"),
      
      DTOutput("assessment_table")
    )
  )
)

# ---------------------------
# Server
# ---------------------------

server <- function(input, output, session) {

  # Track the current call
  rv <- reactiveValues(
    index = 1
  )

  # ---------------------------
  # Generate dataframe to store assessments
  # ---------------------------

  # Load existing assessments, or create an empty data frame
  assessment_records <- reactiveVal({
  
    if (file.exists(assessment_file)) {
  
      read.csv(
        assessment_file,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
  
    } else {
  
      assessment_data[0, ] %>%
        mutate(
          observer_id = character(),
          overlapping_call = character(),
          attrition = character(),
          external_noise = character(),
          comments = character(),
          assessment_datetime = character()
        )
  
    }
  
  })

  # ---------------------------
  # Load calls from selected table
  # ---------------------------

  # creates a reactive expression that will only work when the required 'req' selection 
  # table has been provided from the drop-down menu.

  table_data <- reactive({

    req(input$selection_table)

    assessment_data %>%
      filter(
        selection_table == input$selection_table,
        !is.na(image_path)
      ) %>%
      arrange(selection)

  })

  # ---------------------------
  # Reset position when table changes
  # ---------------------------

  # when a user selects a new file to process from the drop-down menu,
  # the index of the image is reset to 1.

  observeEvent(input$selection_table, {

    rv$index <- 1

  }, ignoreInit = TRUE)


  # ---------------------------
  # Previous call
  # ---------------------------

  # regulates the behaviour of the "previous" button.

  observeEvent(input$btn_prev, {

    if (rv$index > 1) {
      rv$index <- rv$index - 1
    }

  })

  # ---------------------------
  # Next call
  # ---------------------------

  # regulates the behaviour of the "next" button.

  observeEvent(input$btn_next, {

    if (rv$index < nrow(table_data())) {
      rv$index <- rv$index + 1
    }

  })

  # ---------------------------
  # Get current call
  # ---------------------------

  # responsible for retrieving the selected churr call but
  # has a fail-safe to stop if no matching call is found.

  current_call <- reactive({

    req(nrow(table_data()) > 0)

    table_data()[rv$index, , drop = FALSE]

  })

  # ---------------------------
  # Reset assessment inputs when call changes
  # ---------------------------

  # Reset assessment fields when moving to a new call
  observeEvent(current_call(), {
  
    # Reset overlap to No
    updateRadioButtons(
      session,
      "overlapping_call",
      selected = "No"
    )
  
    # Reset attrition
    updateSelectInput(
      session,
      "attrition",
      selected = ""
    )
  
    # Reset external noise
    updateSelectInput(
      session,
      "external_noise",
      selected = ""
    )
  
    # Clear comments
    updateTextAreaInput(
      session,
      "comments",
      value = ""
    )
  
  })

  # ---------------------------
  # Display call information
  # ---------------------------

  # Displays the metadata for the current churr call at the
  # bottom of the app.

  output$info <- renderText({

    this_call <- current_call()

    paste0(
      "Call ", rv$index,
      " of ", nrow(table_data()),
      "\nRing ID: ", this_call$id,
      "\nSelection: ", this_call$selection,
      "\nRecording: ", this_call$sound_file
    )

  })

  # ---------------------------
  # Display processed Lotti image
  # ---------------------------
  
  output$processedPlot <- renderImage({
  
    # Retrieve the current call
    this_call <- current_call()
  
    # Get the image path
    img <- this_call$image_path
  
    # Check that the image exists
    req(!is.na(img))
    req(file.exists(img))
  
    # Return image information to Shiny
    list(
      src = img,
      contentType = "image/png",
      alt = "Processed Lotti spectrogram"
    )
  
  }, deleteFile = FALSE)


# ---------------------------
# Load current WAV recording
# ---------------------------

current_wav <- reactive({

  # Retrieve the current call
  this_call <- current_call()

  # Construct the WAV filename
  wav_file <- paste0(
    this_call$sound_file,
    ".wav"
  )

  # Construct the complete file path
  wav_full_path <- file.path(
    audio_path,
    wav_file
  )

  # Check that the WAV file exists
  req(file.exists(wav_full_path))

  # Load the recording
  tuneR::readWave(wav_full_path)
})

# ---------------------------
# Display original Raven selection
# ---------------------------

output$originalPlot <- renderPlot({

  # Retrieve current call and recording
  this_call <- current_call()
  wav <- current_wav()

  # Get sampling frequency
  samp_rate <- wav@samp.rate

  # Extract the selected audio segment
  segment <- seewave::cutw(
    wav,
    from = this_call$start_time,
    to = this_call$end_time,
    output = "Wave"
  )

  # Generate spectrogram
  seewave::spectro(
    segment,
    f = samp_rate,
    flim = c(2.5, 12),
    palette = seewave::reverse.gray.colors.1,
    dB = "max0"
  )

})

# ---------------------------
# Save assessment
# ---------------------------

# Save assessment when button is clicked
observeEvent(input$save, {

  # Get the currently displayed call
  this_call <- current_call()

  # Create a new assessment record
  new_assessment <- this_call %>%
    mutate(
      observer_id = input$observer_id,
      overlapping_call = input$overlapping_call,
      attrition = input$attrition,
      external_noise = input$external_noise,
      comments = input$comments,
      assessment_datetime = format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S")
    )

  # Add the new assessment to the stored records
  updated_records <- bind_rows(
    assessment_records(),
    new_assessment
  )

  # Update the reactive data frame
  assessment_records(updated_records)

  # Write all assessments to the permanent CSV
  write.csv(
    updated_records,
    assessment_file,
    row.names = FALSE,
    na = ""
  )

  # Notify the observer
  showNotification(
    "Assessment saved successfully!",
    type = "message"
  )

})

# ---------------------------
# Download assessment data
# ---------------------------

# Download saved assessments as a CSV
output$download <- downloadHandler(

  filename = function() {
    paste0(
      Sys.Date(),
      "_Lotti_Assessments.csv"
    )
  },

  content = function(file) {

    write.csv(
      assessment_records(),
      file,
      row.names = FALSE,
      na = ""
    )

  }

)

# ---------------------------
# Debug (Audio)
# ---------------------------

output$wav_debug <- renderText({

  this_call <- current_call()

  wav_file <- paste0(this_call$sound_file, ".wav")

  wav_full_path <- file.path(
    audio_path,
    wav_file
  )

  paste(
    "Sound file:", wav_file,
    "\nFull path:", wav_full_path,
    "\nFile exists:", file.exists(wav_full_path)
  )

})

# ---------------------------
# Debug (PNGs)
# ---------------------------

output$png_debug <- renderText({

  this_call <- current_call()

  wav_file <- paste0(this_call$sound_file, ".wav")

  wav_full_path <- file.path(
    audio_path,
    wav_file
  )

  paste(
    "Sound file:", wav_file,
    "\nFull path:", wav_full_path,
    "\nFile exists:", file.exists(wav_full_path)
  )

})

# ---------------------------
# Visualize Saved Data
# ---------------------------

output$assessment_table <- renderDT({

  datatable(
    assessment_records(),

    options = list(
      pageLength = 10,
      scrollX = TRUE,
      autoWidth = TRUE
    ),

    rownames = FALSE
  )

})

}

# ---------------------------
# Run App
# ---------------------------

shinyApp(ui = ui, server = server)