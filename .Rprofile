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

# Function to download the input for the day from adventofcode.com/ and save it
# in the local Inputs/ directory as a .txt file.
# 
# If the data does not exist locally the function will attempt to download it
# and save it in the appropriate folder. This requires saving a copy of the
# adventofcode.com session cookie in your .Renviron - see README for more
# details.
get_input <- function(year = NULL,
                      day = NULL,
                      cookie = Sys.getenv("AdventOfCode_COOKIE"),
                      user_agent = Sys.getenv("AdventOfCode_USER_AGENT")) {
  
  # Arguments year and day should both be integer-ish.
  coll <- checkmate::makeAssertCollection()
  checkmate::assertInt(x = year, lower = 2015, null.ok = FALSE, coerce = FALSE, add = coll)
  checkmate::assertInt(x = day, lower = 1, upper = 25, null.ok = FALSE, coerce = FALSE, add = coll)
  checkmate::reportAssertions(collection = coll)
  
  # Format strings for the year and day.
  day_str <- sprintf(fmt = "%02d", day)
  year_str <- sprintf(fmt = "%04d", year)
  
  # Format file name and path.
  input_name <- paste0(year_str, "_", day_str, "_input.txt")
  input_path <- here::here("Inputs", input_name)
  
  if (!file.exists(input_path)) {
    
    # Check that there's an AOC cookie and User Agent. These should be at least
    # ~10 characters long I think?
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
    
    # Write the string to the file.
    local_txt_con <- file(input_path)
    writeLines(text = input_string, con = local_txt_con, sep = "")
    close(local_txt_con)
    
    logger::log_debug("Puzzle input for {year} day {day} saved to: {input_path}")
  }
  return(invisible(NULL))
}


# Format the results from a microbenchmark object to strings.
get_benchmark_res <- function(bench) {
  
  bench <- bench |> summary()
  time <- bench$mean[1]
  
  unit <- attr(bench, "unit")
  unit_fmt <- dplyr::case_when(
    unit == "nanoseconds" ~ "ns",
    unit == "microseconds" ~ "\U00B5s",
    unit == "milliseconds" ~ "ms",
    unit == "seconds" ~ "s",
    .default = unit
  )
  
  time_fmt <- time |> janitor::round_half_up()
  time_sec_fmt <- dplyr::case_when(
    unit == "nanoseconds" ~ signif(time_fmt, digits = 1)/1000000000,
    unit == "microseconds" ~ signif(time_fmt, digits = 1)/1000000,
    unit == "milliseconds" ~ signif(time_fmt, digits = 1)/1000,
    unit == "seconds" ~ signif(time_fmt, digits = 1),
    .default = signif(time_fmt, digits = 1)
  ) |> format(scientific = FALSE, trim = TRUE)
  
  return(c(time_fmt, unit_fmt, time_sec_fmt))
}


# Show microbenchmark results in a page.
cat_benchmark_res <- function(total_bench) {
  values <- get_benchmark_res(total_bench)
  
  text <- paste0(values[1], " ", values[2])
  if (values[2] != "s") {
    text <- paste0(text, " (~", values[3], " s)")
  }

  cat(text)
}
