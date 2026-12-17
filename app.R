library(shiny)
library(shinythemes)
library(shinyjs)
library(shinycssloaders)
library(dplyr)
library(lubridate) # for the dates
library(DT)

# Force times to be in English
Sys.setlocale("LC_TIME", "C")

# Functions ---------------------------------------------------------------

# Display the colors corresponding to each session type
legend_ui <- function(colors) {
  items <- lapply(names(colors), function(name) {
    tags$div(
      style = "display: flex; align-items: center; gap: 8px; margin-right: 32px; margin-bottom: 6px;",
      tags$div(
        style = sprintf(
          "width: 22px; height: 22px; background-color: %s; border: 1px solid #ccc; border-radius: 3px; flex-shrink: 0;",
          colors[[name]]
        )
      ),
      tags$span(name, style = "font-size: 14px;")
    )
  })

  tags$div(
    style = "display: flex; flex-wrap: wrap; align-items: flex-start;",
    items
  )
}

# Create a slug from a string (for anchoring)
slugify <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "-", x)
  x <- gsub("^-|-$", "", x)
  x
}

# Read program ------------------------------------------------------------

# The program data must store the start and end times as UTC format as "10/15/2024  7:00:00 AM" for example
program <- read.csv("Program.csv")
# program$OSF.link[1] <- "https://osf.io/xxx"

# Format dates
program$Start.Time <- ymd_hms(program$Start.Time)
program$End.Time <- ymd_hms(program$End.Time)


# Add colors --------------------------------------------------------------
# Create custom color dataframe
# Juliette's color palette
# color <- c(
#   "Break" = "#e0e0e0",
#   "Hackathon" = "#eaf9ea",
#   "Introduction to Open Science Practices" = "#eaf9ea",
#   "Opening/Closing" = "#e0e0e0",
#   "Plenary Talk" = "#ebebeb",
#   "Unconference" = "#c",
#   "Workshop" = "#eaf9ea"
# )
color <- c(
  # Light
  "Opening/Closing" = "#F2FFED",
  # Almost white
  "Break" = "#FAFAF0",
  # Pastels
  "Hackathon" = "#EAF2D5",
  "Unconference" = "#E0FFD6",
  "Workshop" = "#D5EBE6",
  # Darker colors
  "Plenary Talk" = "#6FBD84",
  "Introduction to Open Science Practices" = "#B0E69A"
)


colors_df <- data.frame(Type = names(color), Color = color)

program <- merge(
  x = program,
  y = colors_df,
  on = "Type",
  all.x = TRUE,
  sort = FALSE
)

# Check all colors are in program
if (length(unique(program$Color)) != length(unique(colors_df$Color))) {
  c_col <- unique(colors_df$Color)
  p_col <- unique(program$Color)

  c_col_not_in_p_col <- c_col[!c_col %in% p_col]
  if (length(c_col_not_in_p_col) != 0) {
    warning(
      "Some colors present in colors_df are not in final program:",
      paste(c_col_not_in_p_col, collapse = ", ")
    )
  }
}

# Reorder program ---------------------------------------------------------
program <- program[order(program$order), ]

# Get time zone -----------------------------------------------------------

## The following lines extract the time zones of different parts of the world on your meeting date
meeting <- ymd_hms("2026-10-13 07:00:00", tz = "UTC") # add your meeting date here, use UTC
zones <- data.frame(time_zone = OlsonNames()) |>
  dplyr::mutate(
    local = force_tz(meeting, time_zone),
    diff = as.numeric(meeting - local) / (60 * 60), # difference in hours
    plusminus = ifelse(diff < 0, "-", ifelse(diff == 0, "", "+")),
    hours = floor(abs(diff)),
    minutes = round((abs(diff) - hours) * 60),
    utc = sprintf("%s%02d:%02d", plusminus, hours, minutes),
    time_zone_plus = paste(time_zone, " (", utc, ")", sep = "")
  ) |>
  dplyr::select(-plusminus, -hours, -minutes)

timezones <- zones$diff
names(timezones) <- zones$time_zone_plus

# Get session and colors --------------------------------------------------
colors_df_all <- program[, c("order", "Color")]
colors_df_all <- colors_df_all[order(colors_df_all$order), ]
colors_df_all$index <- 1:nrow(colors_df_all)


# Wrap in divs ------------------------------------------------------------
# Wrap Program and Facilitators cells in div to constrain row
program$Program_raw <- program$Program
program$Facilitators_raw <- program$Facilitators
program$Program <- paste0(
  '<div class="cell-content">',
  program$Program,
  '</div>'
)
program$Facilitators <- paste0(
  '<div class="cell-content">',
  program$Facilitators,
  '</div>'
)


# Extract columns ---------------------------------------------------------

# Extract the final columns to be pass to the program table on the web app
dat <- program[, c(
  "row_height",
  "Start.Time",
  "End.Time",
  "Program",
  "Facilitators"
)]

# UI ----------------------------------------------------------------------

ui <- fluidPage(
  # Name to display on the tab
  title = "SORTEE conference program 2026",
  useShinyjs(),
  # theme + logo + title
  theme = shinytheme("united"),
  tags$head(
    # Link CSS styles
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    # Add a small JS script to store closing events of ModalDialog
    tags$script(HTML(
      "
      $(document).on('hidden.bs.modal', '#shiny-modal', function(e) {
      Shiny.setInputValue('modal_closed', Date.now());
      });
    "
    ))
  ),
  div(
    class = "background",
    div(
      tags$img(
        src = "circle_green.png",
        height = "auto",
        width = "150px",
        style = "margin: 10px;"
      )
    ), # logo stored in the www folder
    div(
      class = "container",
      h1("SORTEE 2026 conference program"),
      p(
        strong("Click on any session"),
        " on the table to access its 
        information."
      ),
      p(
        strong("Type and select your time zone below"),
        "to have the program in your local time.",
        br()
      ),
      selectizeInput(
        inputId = "UTC",
        label = NULL,
        choices = zones$time_zone_plus,
        selected = "UCT (00:00)",
        options = list(
          placeholder = "Type or select your country name",
          onDropdownOpen = I(
            "function($dropdown) {
                                            this._previousValue = this.getValue();
                                            this.clear();
                                          }"
          ),
          onDropdownClose = I(
            "function($dropdown) {
                                             if (!this.getValue()) {
                                               this.setValue(this._previousValue);
                                             }
                                           }"
          )
        )
      ),
      p(
        strong("You can then export the detailed program"),
        " in html, 
        or the summarized program in csv, excel or pdf."
      ),
      p(
        "If anything goes wrong during the conference, refer to the 
        conference information pack, section \"Where to go for help\". 
        The available technical assistants are listed in the session 
        information. Contact them via the Slack channel 
        #conf2026-technicalassistance, or by sending them a direct 
        message on Slack or Zoom."
      )
    )
  ),
  tags$div(
    style = "position: absolute; width: 1px; height: 1px; padding: 0; margin: -1px; overflow: hidden; clip: rect(0,0,0,0); white-space: nowrap; border: 0;",
    downloadButton("program_dl", "hidden")
  ),
  # Colors corresponding to session types (custom function)
  column(
    tags$h4("Session types"),
    legend_ui(color),
    style = "margin-bottom: 15px;",
    width = 12
  ),
  # DT table output which shows the schedule
  column(
    DT::dataTableOutput("table"),
    style = "margin-bottom: 15px;",
    width = 12
  )
)


# Server ------------------------------------------------------------------

server <- function(input, output, session) {
  ## Create table -----
  dat_table <- reactive({
    req(input$UTC)

    # Convert the start time and end time depending on the time zone selected

    # Extract offset from the input
    if (input$UTC == "") {
      # if no country is selected, use UTC
      offset <- 0
    } else {
      # get time difference corresponding th selected time zone
      offset <- zones[zones$time_zone_plus == input$UTC, "diff"]
    }

    # Adjust the date
    dat$convert_start <- dat$Start.Time + lubridate::dhours(offset)
    dat$convert_end <- dat$End.Time + lubridate::dhours(offset)

    # Create the columns of the table
    dat$Date <- format(dat$convert_start, "%a, %b %d")
    dat$convert_start <- format.Date(dat$convert_start, "%H:%M")
    dat$convert_end <- format.Date(dat$convert_end, "%H:%M")

    # Subset columns to display
    dat[, c(
      "row_height",
      "Date",
      "convert_start",
      "convert_end",
      "Program",
      "Facilitators"
    )]
  })

  ## DT table output -----
  output$table <- DT::renderDataTable(
    DT::datatable(
      dat_table(),
      # DT table objects
      rownames = FALSE,
      escape = FALSE,
      colnames = c(
        "row_height" = "row_height",
        "Date" = "Date",
        "Start time" = "convert_start",
        "End time" = "convert_end",
        "Program" = "Program",
        "Facilitators" = "Facilitators"
      ),
      extensions = "Buttons",
      options = list(
        scrollX = FALSE,
        lengthMenu = 97,
        rowGroup = list(dataSrc = 1),
        extensions = "RowGroup",
        paging = FALSE,
        searching = TRUE,
        fixedColumns = TRUE,
        autoWidth = FALSE,
        ordering = FALSE,
        dom = "Bftsp",
        columnDefs = list(
          # Center all rows
          list(className = "dt-center", targets = "_all"),
          # Set row width
          list(width = "50%", targets = "Program"),
          list(width = "20%", targets = "Facilitators"),
          list(width = "8%", targets = "Date"),
          # Mask some rows
          list(visible = FALSE, targets = which(names(dat) == "row_height") - 1)
        ),
        buttons = list(
          list(
            extend = "collection",
            text = "Detailed program (HTML)",
            action = DT::JS(
              "function(e, dt, node, config) {",
              "  document.getElementById('program_dl').click();",
              "}"
            )
          ),
          list(
            extend = "csv",
            text = "Program table (CSV)",
            filename = "SORTEE_conference_program",
            exportOptions = list(columns = ":visible")
          ),
          list(
            extend = "excel",
            text = "Program table (Excel)",
            filename = "SORTEE_conference_program",
            title = "SORTEE conference program",
            exportOptions = list(columns = ":visible")
          ),
          list(
            extend = "pdf", # options to export the program table
            text = "Program table (PDF)",
            filename = "SORTEE_conference_program",
            title = "SORTEE conference program",
            pageSize = "A4",
            orientation = "landscape",
            exportOptions = list(columns = ":visible")
          )
        ),
        # Define some options = adapt padding for text inside cells
        initComplete = JS(
          "function(settings) {",
          "  $(this.api().table().node()).css('table-layout', 'fixed');",
          "  $(this.api().table().node()).find('td').css({'padding-top':'2px','padding-bottom':'2px'});",
          "}"
        )
      ),
      class = c("cell-border", "hover"),
      selection = list(
        mode = "single",
        target = "cell",
        selectable = cbind(1:nrow(program), 4)
      )
    ) |>
      formatStyle(
        columns = "Program",
        valueColumns = "row_height",
        target = "row",
        height = JS("value + 'px'")
      ) |>
      formatStyle(
        columns = "Program",
        backgroundColor = styleRow(colors_df_all$index, colors_df_all$Color)
      )
  )

  ## Observe when a cell is clicked -----
  shiny::observeEvent(input$table_cell_clicked, {
    req(length(input$table_cell_clicked) > 0)
    cell.data <- (input$table_cell_clicked)

    # input$table_cell_clicked is a list of 3
    # $ row (int): row number of clicked cell
    # $ col (int): column number of clicked cell
    # $ value (chr): content of the "Program" clicked cell

    # Create popup
    if (cell.data[["value"]] != "" & cell.data[["col"]] == 4) {
      # Only create a popup for non-empty cells (for development phase)
      # and "Program" (fourth) column
      row <- cell.data[["row"]]
      showModal(modalDialog(
        # Popup title
        title = div(
          tags$img(
            src = "circle_green.png",
            height = "50px",
            style = "margin: 3px;"
          ),
          HTML(program$Program_raw[row])
        ),
        # Popup content
        HTML(
          paste("<u>Facilitator(s)</u><br>", program$Facilitators_raw[row]),
          "<br>",
          "<br>",
          ifelse(
            is.na(program$message[row]),
            "",
            paste0(program$message[row], "<br>", "<br>")
          ),
          paste("<u>Topic</u><br>", program$Topic[row]),
          "<br>",
          "<br>",
          paste("<u>Outline</u><br>", program$Outline[row]),
          "<br>",
          "<br>",
          before_attending()[row],
          paste("<u>Audience</u><br>", program$Audience[row]),
          "<br>",
          "<br>",
          paste(
            "<u>Technical assistance</u><br>",
            program$Technical.assistance[row]
          ),
          "<br>"
        ),
        # Popup footer (depends on whether there is an OSF link)
        footer = ifelse(
          grepl("https://osf.io", program$OSF.link[cell.data[["row"]]]),
          # If there is an OSF link : display OSF link + Slack channel
          tagList(div(
            style = "text-align: left;",
            HTML(sprintf(
              'OSF document repository = <a href="%s">%s</a>',
              program$OSF.link[row],
              program$OSF.link[row]
            )),
            tags$br(),
            HTML(paste(
              "Slack channel name =",
              program$Slack.channel.name[row]
            )),
            tags$br(),
            HTML(sprintf(
              'Slack channel link = <a href="%s">%s</a>',
              program$Slack.channel.link[row],
              program$Slack.channel.link[row]
            ))
          )),
          # If there isn't an OSF link : only display Slack channel
          tagList(div(
            style = "text-align: left;",
            HTML(paste(
              "Slack channel name =",
              program$Slack.channel.name[row]
            )),
            tags$br(),
            HTML(sprintf(
              'Slack channel link = <a href="%s">%s</a>',
              program$Slack.channel.link[row],
              program$Slack.channel.link[row]
            ))
          ))
        ),
        easyClose = TRUE,
        size = "l"
      ))
    }
  })

  ## Deselect cells -----
  # Create proxy for the table to manipulate it (for deselect cells)
  proxy <- dataTableProxy("table")

  # Deselect cell when modal is closed
  # This relies on the script defined in the HTML header
  # (tags$script, line 117)
  shiny::observeEvent(input$modal_closed, {
    selectCells(proxy, NULL)
  })

  # Dynamic section for "before attending" (leave blank if row is empty)
  before_attending <- reactive({
    ifelse(
      program$Before.attending == "",
      "",
      paste(
        "☝️<u>Before attending</u><br>",
        program$Before.attending,
        "<br><br>"
      )
    )
  })

  ## Export HTML program -----

  # Build program string in Markdown
  md_program <- reactive({
    # Title
    logo_base64 <- base64enc::dataURI(
      file = "www/circle_green.png",
      mime = "image/png"
    ) # Encode logo in base 64 for embedding
    title <- paste0(
      "# ![Logo](",
      logo_base64,
      ") SORTEE 2026 conference program<br>"
    )

    # Header
    header <- paste0(
      "Below are the sessions of the 2026 SORTEE conference. 
      Refer to the [program app](https://conf-sortee.shinyapps.io/2026-program-app/) 
      for more details on the session times.\n\n",
      "All times below are in ",
      input$UTC,
      ".\n\n<br>"
    )

    # Summary table
    table <- dat_table()
    table$Program <- program$Program_raw
    table$Facilitators <- program$Facilitators_raw

    table <- table[, -1]

    # Define anchors for links
    slugs <- sapply(table$Program, slugify) # For the headers
    slugs_tabs <- paste(slugs, "tab", sep = "-") # For the table cells

    # Transform title to links
    table$Program <- paste0(
      '<a id="',
      slugs_tabs,
      '"></a>',
      "[",
      table$Program,
      "](#",
      slugs,
      ")"
    )

    # Format Markdown table
    table_md <- knitr::kable(
      table,
      format = "markdown",
      row.names = FALSE,
      col.names = c(
        "Date",
        "Start time",
        "End time",
        "Program",
        "Facilitators"
      )
    )

    # Format sessions details
    all_sessions <- c()
    for (i in 1:nrow(program)) {
      slug <- slugs[i]
      slug_tab <- slugs_tabs[i]

      session <- paste0(
        '<a id="',
        slug,
        '"></a>\n\n',
        "## ",
        program$Program_raw[i],
        " <a href='#",
        slug_tab,
        "' class='back-link' title='Back to table'>",
        "↑</a>",
        "\n\n",
        "**Facilitator(s):** ",
        program$Facilitators_raw[i],
        "\n\n",
        "**When:** ",
        dat_table()$Date[i],
        " ",
        dat_table()$convert_start[i],
        "-",
        dat_table()$convert_end[i],
        "\n\n",
        "### Topic\n\n",
        program$Topic[i],
        "\n\n",
        "### Outline\n",
        program$Outline[i],
        "\n\n",
        ifelse(
          program$Before.attending[i] == "",
          "",
          paste0(
            "### ☝️ Before attending\n\n",
            program$Before.attending[i],
            "\n\n"
          )
        ),
        "\n<br>\n"
      )

      all_sessions <- paste(all_sessions, session, sep = "\n")
    }

    # Assemble program
    text <- paste0(
      title,
      "\n\n",
      header,
      "\n\n",
      "## Sessions summary\n",
      paste(table_md, collapse = "\n"),
      "\n\n",
      "<br>",
      "\n\n",
      all_sessions
    )

    return(text)
  })

  # Generate HTML
  output$program_dl <- downloadHandler(
    filename = "SORTEE_conference_program.html",
    content = function(file) {
      req(input$UTC) # Make sure time is defined

      # Markdown to HTML
      html_body <- commonmark::markdown_html(md_program(), extensions = TRUE)

      # Theming
      theme <- bslib::bs_theme(bootswatch = "cosmo")
      css_theme <- sass::sass(
        theme,
        options = sass::sass_options(output_style = "compressed")
      )

      custom_css <- "
      /* Headers */
      h3 {
        font-size: 1.5rem;
      }
      h1, h2, h3, h4, h5, h6 {
        color: #0A5400 !important;
      }
      
      /* Links color */
      a {   
        color: #0A5400;
        text-decoration-line: underline;
      }
      a:hover {
        color: #21A300; 
      }
      
      /* Summary table */
      table {
        table-layout: fixed;
        width: 100%;
        border-collapse: collapse;
      }
      
      th, td {
        border: 1px solid #ddd;
        padding: 8px;
        overflow-wrap: break-word; /* prevents long text from blowing out fixed-width cells */
      }

      th:nth-child(1), td:nth-child(1) { width: 10%; }  /* Date */
      th:nth-child(4), td:nth-child(4) { width: 45%; }  /* Program */
      th:nth-child(5), td:nth-child(5) { width: 30%; }  /* Facilitators */
      
      /* Arrow to go back to summary */
      .back-link {
        font-size: 0.9rem;
        font-weight: normal;
        text-decoration: none;
        margin-left: 8px;
        vertical-align: middle;
      }
      
      /* SORTEE logo */
      h1 img { 
        height: 150px; 
        vertical-align: middle; 
        padding: 20px;
      }
      "

      # Build complete HTML
      html_content <- htmltools::tagList(
        htmltools::tags$html(
          htmltools::tags$head(
            htmltools::tags$title("SORTEE 2026 conference program"),
            htmltools::tags$style(htmltools::HTML(css_theme)),
            htmltools::tags$style(htmltools::HTML(custom_css)),
            htmltools::tags$link(
              rel = "stylesheet",
              href = "https://fonts.googleapis.com/css?family=Source+Sans+Pro:300,400,700"
            )
          ),
          htmltools::tags$body(
            class = "container",
            htmltools::HTML(html_body)
          )
        )
      )

      # Export HTML file
      htmltools::save_html(html_content, file)
    }
  )
}


# Run the application -----------------------------------------------------

shinyApp(ui = ui, server = server)
