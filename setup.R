library(googlesheets4)
library(lubridate)

# The following lines upload the program data from a Google Sheets write it as a csv file on your computer
# When it is the first time, run $gs4_auth()$ to authenticate with your Google account

# Load data ---------------------------------------------------------------
# Get times
program_times <- read_sheet(
  "https://docs.google.com/spreadsheets/d/10oc-Kawi-MPV2KzDPt7cEjUL1_hTjO8t1b8tVRl8AQo/edit?gid=510110456#gid=510110456",
  skip = 2
) # skip the first 2 lines
# Get program (details about each session)
program_info <- read_sheet(
  "https://docs.google.com/spreadsheets/d/10oc-Kawi-MPV2KzDPt7cEjUL1_hTjO8t1b8tVRl8AQo/edit?gid=510110456#gid=510110456",
  sheet = "Program_info"
) # skip the first line


# Subset useful columns ----------------------------------------------------

# Get global start/end times of events 
start <- as.POSIXct(tapply(program_times$`Start Time`, program_times$ID, min),
                    tz = "UTC"
)
end <- as.POSIXct(tapply(program_times$`End Time`, program_times$ID, max),
                  tz = "UTC"
)

# Merge rows containing the same event ------------------------------------

# Get unique IDs (+ technical assistance)
program_times <- program_times[, c("ID", "Technical assistance")]
program_times <- program_times[!duplicated(program_times), ]

# Repace with global end/start
program_times$`Start Time` <- start[match(program_times$ID, names(start))]
program_times$`End Time` <- end[match(program_times$ID, names(end))]


# Add useful columns ------------------------------------------------------

# Get duration (in minutes)
duration <- as.numeric(
  program_times$`End Time` - program_times$`Start Time`,
  "mins"
)
program_times$Duration <- duration

# Convert to row height in pixels
program_times$row_height <- duration + 5

# Format data -------------------------------------------------------------

# Format times
program_times$`Start Time` <- as.character(format(program_times$`Start Time`)) ## to solve the problem with write.csv and the entry "2025-10-15 00:00:00"
program_times$`End Time` <- as.character(format(program_times$`End Time`))

# Add times order (to keep ordering of the sessons)
program_times$order <- 1:nrow(program_times)

# Merge details and times
program <- merge(
  x = program_times, y = program_info, by = "ID",
  all.x = TRUE
)

# Check row number
if (nrow(program) != nrow(program_times)) {
  warning(
    "Some rows of the program were lost in the merge: ",
    paste(program_times$ID[!program_times$ID %in% program$ID], collapse = ", ")
  )
}

# Check all sessions are in program
if (length(unique(program$ID)) != length(unique(program_info$ID))) {
  pi_id <- unique(program_info$ID)
  p_id <- unique(program$ID)

  pi_id_not_in_p_id <- pi_id[!pi_id %in% p_id]
  if (length(pi_id_not_in_p_id) != 0) {
    warning(
      "Some IDs present in program_info are not in final program:",
      paste(pi_id_not_in_p_id, collapse = ", ")
    )
  }

  p_id_not_in_pi_id <- p_id[!p_id %in% pi_id]
  if (length(p_id_not_in_pi_id) != 0) {
    warning(
      "Some IDs present in the final program are not in program_info:",
      paste(p_id_not_in_pi_id, collapse = ", ")
    )
  }
}

program[is.na(program)] <- "" # replace NA by ""

# Reorder program
program <- program[order(program$order), ]

# Add sessions numbers
program <- program |> 
  dplyr::group_by(Type) |> 
  dplyr::mutate(session_number = dplyr::row_number()) |> 
  dplyr::ungroup()


# Add session type before "Title"
program$Program <- sapply(
  1:nrow(program),
  function(i) {
    if (program$Type[i] != "" & program$Type[i] != "Opening/Closing") { # Add only of non-empty and not opening_closing
      paste0(program$Type[i], " ", program$session_number[i], ": ", program$Title[i])
    } else {
      # Was empty
      program$Title[i]
    }
  }
)

# Cancelled worhskop
program[program$ID == "hack_Soares", "Program"] <- paste0("<del>",
                                                          program[program$ID == "hack_Soares", "Program"], "</del> (Cancelled)")

program[program$ID == "hack_Soares", "message"] <- "⚠️ This workshop has been cancelled ⚠️"

# Write csv ---------------------------------------------------------------
write.csv(program, file = "Program.csv", row.names = FALSE)
