# ---------------------------
# Load packages
# ---------------------------

library(shiny)
library(bslib)
library(dplyr)
library(tuneR)
library(seewave)

# ---------------------------
# Audio File locations
# ---------------------------

audio_path <- "[LOCAL_PATH]"

# ---------------------------
# Load assessment data
# ---------------------------

assessment_data <- readRDS(
  "data/assessment_data.rds"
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
ui <- 
  # set page theme
  fluidPage(theme = bs_theme(version = 5, bootswatch = "slate"),
  # set the title
  titlePanel("Lotti App Quality Checker"),
  
  # set the layout of the page to be a main page with a left-hand sidebar
  sidebarLayout(
    sidebarPanel(
      # set heading of the sidebar
      h4("Controls"),
      # specify a list of all the features the sidebar will contain
      actionButton("btn_prev", "Previous"),
      actionButton("btn_next", "Next"),
      br(), br(),
      actionButton("save", "Save Data"),
      br(), br(),
      downloadButton("download", "Download Data")
    ),

  # set the layout of the main panel of the app

  mainPanel(  
    # set a section which will allow for the user to choose which 
    # selection table will be assessed.
    selectInput(
    inputId = "selection_table",
    label = "Select a selection table:",
    choices = selection_tables,
    selected = selection_tables[1]
    ),
    
    # for this app there should be two columns of the same width that
    # display the original and processed spectrograms for a particular
    # churr call 
    fluidRow(  
      column(
        width = 6,
        h4("Original Raven selection"),
        plotOutput("originalPlot")
      ),
  
      column(
        width = 6,
        h4("Processed Lotti output"),
        imageOutput("processedPlot")
      )  
    ),

  br(),

  h4(textOutput("info")),

  br(),

  verbatimTextOutput("wav_debug")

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
# Debug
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

}

# ---------------------------
# Run App
# ---------------------------

shinyApp(ui = ui, server = server)