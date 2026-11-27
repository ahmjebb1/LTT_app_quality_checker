# Check working directory is set to the correct location that contains the app.R file
getwd()

# Run the app
shiny::runApp("app.R")

# Testing for detailed error messages
options(shiny.sanitize.errors = FALSE)
shiny::runApp(display.mode = "normal")
