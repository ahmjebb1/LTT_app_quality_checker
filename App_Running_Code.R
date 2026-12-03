# Check working directory is set to the correct location that contains the app.R file
getwd()

# Run while testing for detailed error messages
options(shiny.sanitize.errors = FALSE)
shiny::runApp(display.mode = "normal")
