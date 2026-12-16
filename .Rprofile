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


# Function to format `bench` results.
cat_benchmark_res <- function(benchmark,
                              short = FALSE,
                              dp = 3,
                              memory = TRUE,
                              short_text = NULL) {
    # `short` is used to summarise results - this will just return the median
  # runtime, along with the value in seconds (if they are different strings).
  if (short) {
    median_seconds <- benchmark$median[1] |> as.numeric()
    median_seconds_fmt <- median_seconds |>
      format(scientific = FALSE, trim = TRUE, digits = 1L)
    
    median_unit <- dplyr::case_when(
      median_seconds < 0.000001 ~ "ns",
      median_seconds < 0.001 ~ "\U00B5s",
      median_seconds < 1 ~ "ms",
      median_seconds >= 1 ~ "s",
      .default = "ns"
    )
    median_fmt <- dplyr::case_when(
      median_seconds < 0.000001 ~ median_seconds * 1000000000,
      median_seconds < 0.001 ~ median_seconds * 1000000,
      median_seconds < 1 ~ median_seconds * 1000,
      median_seconds >= 1 ~ median_seconds,
      .default = median_seconds
    ) |> sprintf(fmt = "%.3g")
    
    res <- paste0(median_fmt, " ", median_unit)
    if (median_unit != "s") {
      res <- paste0(res, " (~", median_seconds_fmt, " s)")
    }
    if (!is.null(short_text)) {
      res <- paste0(short_text, res)
    }
    return(cat(res))
  }
  
  # Full table of results (the default).
  fmt_str <- paste0("%.", dp, "f")
  
  min_time <- benchmark$time |> unlist() |> as.numeric() |> min()
  
  multiplier <- dplyr::case_when(
    min_time < 0.000001 ~ 1000000000L,
    min_time < 0.001 ~ 1000000L,
    min_time < 1 ~ 1000L,
    min_time >= 1 ~ 1L,
    .default = 1L
  )
  table_unit <- dplyr::case_when(
    min_time < 0.000001 ~ "nanoseconds",
    min_time < 0.001 ~ "microseconds",
    min_time < 1 ~ "milliseconds",
    min_time >= 1 ~ "seconds",
    .default = "seconds"
  )
  
  table_sunit <- dplyr::case_when(
    min_time < 0.000001 ~ "ns",
    min_time < 0.001 ~ "\U00B5s",
    min_time < 1 ~ "ms",
    min_time >= 1 ~ "s",
    .default = "s"
  )
  
  # Get all of the columns from the `bench` object.
  benchmark_min <- benchmark$min |> as.numeric()
  
  benchmark_mean <- benchmark$time |>
    lapply(as.numeric) |>
    lapply(mean) |>
    unlist()
  
  benchmark_median <- benchmark$median |> as.numeric()
  
  benchmark_max <- benchmark$time |>
    lapply(as.numeric) |>
    lapply(max) |>
    unlist()
  
  
  benchmark_quartiles <- benchmark$time |>
    lapply(as.numeric) |>
    lapply(quantile)
  
  benchmark_l_quartile <- benchmark_quartiles |>
    lapply(function(x) x[2]) |>
    unlist() |>
    unname()
  
  benchmark_u_quartile <- benchmark_quartiles |>
    lapply(function(x) x[4]) |>
    unlist() |>
    unname()
  
  
  # Format the numbers
  benchmark_min <- (benchmark_min * multiplier) |> sprintf(fmt = fmt_str)
  benchmark_l_quartile <- (benchmark_l_quartile * multiplier) |> sprintf(fmt = fmt_str)
  benchmark_mean <- (benchmark_mean * multiplier) |> sprintf(fmt = fmt_str)
  benchmark_median <- (benchmark_median * multiplier) |> sprintf(fmt = fmt_str)
  benchmark_u_quartile <- (benchmark_u_quartile * multiplier) |> sprintf(fmt = fmt_str)
  benchmark_max <- (benchmark_max * multiplier) |> sprintf(fmt = fmt_str)
  
  df <- data.frame(
    expr = benchmark$expression |> as.character(),
    min = benchmark_min,
    lq = benchmark_l_quartile,
    mean = benchmark_mean,
    median = benchmark_median,
    uq = benchmark_u_quartile,
    max = benchmark_max
  )
  
  if (memory) {
    df <- cbind(df, data.frame(mem_alloc = benchmark$mem_alloc |> as.character()))
  }
  
  table_info <- paste0("Units: ", table_unit, " (", table_sunit, ")")
  cat(table_info, sep = "\n")
  print.data.frame(df, row.names = FALSE)
  return(invisible(NULL))
}
