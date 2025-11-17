# 1. Load the shiny library
# (Install if not present)
if (!require("shiny")) {
  install.packages("shiny")
  library(shiny)
}

# 2. Get the directory of this script
# This helps ensure it finds 'app.R' in the same folder
app_dir <- tryCatch(
  # This works well if running from RStudio
  dirname(rstudioapi::getSourceEditorContext()$path),
  error = function(e) {
    # This is a fallback if not in RStudio
    "." 
  }
)

# 3. Define the path to the app file
# We tell runApp to look at the directory containing app.R
app_file_path <- file.path(app_dir, "app.R")

# 4. Check if app.R exists
if (!file.exists(app_file_path)) {
  stop(paste("Error: Cannot find app.R at", app_file_path,
             "\nPlease make sure 'app.R' and 'run_app.R' are in the same folder."))
}

# 5. Run the app
message(paste("Launching app from:", app_file_path))
message("A new window should open with your app. Press 'Esc' in the console to stop.")

# shiny::runApp can take a file path or a directory
# By pointing it to app.R, it will load the ui and server
# variables from that file.
shiny::runApp(app_file_path, launch.browser = TRUE)