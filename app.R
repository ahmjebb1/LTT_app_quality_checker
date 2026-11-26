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

  h4(textOutput("info"))

)
  )
)

# ---------------------------
# Temporary Server
# ---------------------------

server <- function(input, output, session) {
  # Empty for now
}

# ---------------------------
# Run App
# ---------------------------

shinyApp(ui = ui, server = server)