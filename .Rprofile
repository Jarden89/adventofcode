# 0. Initialising ----

## 0.1 renv ----

source("renv/activate.R")


## 0.1 Quarto ----

# Will check for new version of Quarto when the project is opened. Result is
# printed in the console.
quarto::check_newer_version()




# 1. Packages, Location, & Options ----

## 1.1 Packages ----

suppressPackageStartupMessages({
  library(here)
  library(logger)
  library(checkmate)
})


## 1.2 Location ----

suppressMessages({here::i_am(".Rprofile")})


## 1.3 Options ----

logger::log_layout(layout_glue_colors)
logger::log_threshold(TRACE)




# 2. Functions ----

# Function to load the input data for the day from the local directory Inputs/.
# 
# If the data does not exist locally the function will attempt to download it
# and save it in the appropriate folder. This requires saving a copy of the
# adventofcode.com session cookie in your .Renviron - see README for more
# details.
get_input <- function(year = NULL, day = NULL, cookie = Sys.getenv("AdventOfCode_COOKIE"), user_agent = Sys.getenv("AdventOfCode_USER_AGENT")) {
  
  # Arguments year and day should both be integer-ish.
  coll <- checkmate::makeAssertCollection()
  checkmate::assertInt(x = year, lower = 2015, null.ok = FALSE, coerce = FALSE, add = coll)
  checkmate::assertInt(x = day, lower = 1, upper = 25, null.ok = FALSE, coerce = FALSE, add = coll)
  checkmate::reportAssertions(collection = coll)
  
  
  # Format strings for the year and day.
  daystr <- sprintf(fmt = "%02d", day)
  yearstr <- sprintf(fmt = "%04d", year)
  
  # Format file name and path.
  input_name <- paste0(yearstr, "_", daystr, "_input.txt")
  input_path <- here::here("Inputs", yearstr, input_name)
  
  
  # If the input is not saved locally, we need to attempt to download it.
  if (!file.exists(input_path)) {
    
    # Check that there's an AOC cookie and User Agent. These should be at least
    # 10 characters long I think?
    coll <- checkmate::makeAssertCollection()
    checkmate::assertCharacter(x = cookie, min.chars = 10, len = 1, null.ok = FALSE, add = coll)
    checkmate::assertCharacter(x = user_agent, min.chars = 10, len = 1, null.ok = FALSE, add = coll)
    checkmate::reportAssertions(collection = coll)
    
    
    # Format for the input URL.
    input_url <- paste0("https://adventofcode.com/", as.integer(year), "/day/", as.integer(day), "/input")
    
    
    # Download the input. This will throw an error if the page 404's.
    logger::log_debug("Downloading puzzle input for {year} day {day}...")
    logger::log_debug("Puzzle input url: {input_url}")
    input_string <- httr2::request(input_url) |>
      httr2::req_cookies_set(session = cookie) |>
      httr2::req_user_agent(string = user_agent) |>
      httr2::req_perform() |>
      httr2::resp_body_string()
    logger::log_debug("Puzzle input for {year} day {day} downloaded. Saving to file...")
    
    
    # We make sure a directory to save the input in exists.
    # Turn off warnings as these appear if the directory already exists.
    dir.create(path = here::here("Inputs"), showWarnings = FALSE)
    dir.create(path = here::here("Inputs", yearstr), showWarnings = FALSE)
    
    
    # Write the string to the file.
    local_txt_con <- file(input_path)
    writeLines(text = input_string, con = local_txt_con, sep = "")
    close(local_txt_con)
    
    
    logger::log_debug("Puzzle input for {year} day {day} saved to: {input_path}")
  }
  
  # Load the file from the local directory.
  # Turn off warnings about "incomplete final line found".
  input <- readLines(input_path, warn = FALSE)
  
  return(input)
}




# A small function to format the units output for microbenchmark results.
fmt_microbenchmark_unit <- function(unit) {
  dplyr::case_when(
    unit == "nanoseconds" ~ "ns",
    unit == "microseconds" ~ "\U00B5s",
    unit == "milliseconds" ~ "ms",
    unit == "seconds" ~ "s",
    .default = unit
  )
}

# A small function to format the time strings for microbenchmark results.
fmt_microbenchmark_strings <- function(benchmark) {
  unit <- attr(benchmark, "unit")
  
  p1_soln <- benchmark$mean[1] |> sprintf(fmt = "%.3g")
  p1_soln_sec <- dplyr::case_when(
    unit == "nanoseconds" ~ benchmark$mean[1]/1000000000,
    unit == "microseconds" ~ benchmark$mean[1]/1000000,
    unit == "milliseconds" ~ benchmark$mean[1]/1000,
    unit == "seconds" ~ benchmark$mean[1],
    .default = benchmark$mean[1]
  ) |> sprintf(fmt = "%.1g")

  p2_soln <- benchmark$mean[2] |> sprintf(fmt = "%.3g")
  p2_soln_sec <- dplyr::case_when(
    unit == "nanoseconds" ~ benchmark$mean[2]/1000000000,
    unit == "microseconds" ~ benchmark$mean[2]/1000000,
    unit == "milliseconds" ~ benchmark$mean[2]/1000,
    unit == "seconds" ~ benchmark$mean[2],
    .default = benchmark$mean[2]
  ) |> sprintf(fmt = "%.1g")
  
  return(c(p1_soln, p1_soln_sec, p2_soln, p2_soln_sec))
}




