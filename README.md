This code generates a web app for visualising the program of SORTEE conferences.

It was developed by SORTEE members and updated by Adrian Barnett and Lisa Nicvert.

Feel free to use this code for your conference, and don't hesitate to contact us 
if you need help. 

You can credit us with something like "Thanks to SORTEE 
([https://www.sortee.org/](https://www.sortee.org/)) 
for developing and sharing this app"

# File description
## Main files
+ `setup.R` downloads and format the program from an online Google sheet, and writes Program.csv.
+ `app.R` contains the Shiny app code. It reads Program.csv and to display the program. Run this to preview the app locally.
+ `deploy.R` contains the code to deploy the app to shinyapps.io. Run this only once the app is ready to be deployed!
+ `www/background.jpg` and `www/circle_green.png` are images used in the app
+ `www/styles.css` is the CSS styling sheet for the app (read by `app.R` for custom styling).
+ `Program.csv` is an example of the program data used for the SORTEE 2026 conference

## R and git files
+ `.gitignore`
+ `2026-program-app.Rproj`
+ `README.md`
+ `LICENCE`
