library(rsconnect)

# Deploy app --------------------------------------------------------------

# Don't forget to set working directory to the folder where the app.R is
# Run the line of code below to deploy the app
rsconnect::deployApp(
  account = "conf-sortee", # Deploy from the SORTEE account
  appName = "2026-program-app" # Name of the app (for the URL)
  )