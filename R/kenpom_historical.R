# R/scrape_kenpom_historical.R
# Scrape historical ratings and results from KenPom archives

library(rvest)
library(dplyr)
library(readr)
library(stringr)
library(lubridate)

# ============================================================================
# SCRAPE HISTORICAL RATINGS (from archive page)
# ============================================================================

scrape_kenpom_historical_ratings <- function(year = 2024, 
                                             save_dir = "data/historical/kenpom") {
  
  # KenPom archive URL format
  url <- paste0("https://kenpom.com/index.php?y=", year)
  
  message("Scraping KenPom ratings for ", year, " season...")
  message("URL: ", url)
  
  tryCatch({
    page <- read_html(url)
    
    # Get the ratings table
    table <- page %>%
      html_node("#ratings-table") %>%
      html_table()
    
    if(is.null(table) || nrow(table) == 0) {
      stop("Could not find ratings table. You may need to log in to KenPom.")
    }
    
    # Clean column names
    names(table) <- c("rank", "team", "conf", "w_l", "adj_em", 
                      "adj_o", "adj_o_rank", "adj_d", "adj_d_rank",
                      "adj_t", "adj_t_rank", "luck", "luck_rank",
                      "sos_adj_em", "sos_rank", "opp_o", "opp_o_rank",
                      "opp_d", "opp_d_rank", "ncsos_adj_em", "ncsos_rank")
    
    # Extract just what we need
    ratings <- table %>%
      transmute(
        year = year,
        team = str_squish(str_remove(team, "\\s*\\d+$")),  # Remove trailing numbers
        adj_o = as.numeric(adj_o),
        adj_d = as.numeric(adj_d),
        adj_t = as.numeric(adj_t),
        adj_em = as.numeric(adj_em)
      ) %>%
      filter(!is.na(adj_o))
    
    # Save
    dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
    out_file <- file.path(save_dir, paste0(year, "_ratings.csv"))
    write_csv(ratings, out_file)
    
    message("✓ Saved ", nrow(ratings), " teams to ", out_file)
    return(ratings)
    
  }, error = function(e) {
    message("✗ Error scraping ", year, ": ", e$message)
    message("You may need to:")
    message("  1. Log in to KenPom in your browser")
    message("  2. Use a different scraping approach")
    return(NULL)
  })
}

# ============================================================================
# SCRAPE GAME RESULTS (from kenpom.com game log pages)
# ============================================================================

scrape_kenpom_game_results <- function(year = 2024,
                                       start_date = NULL,
                                       end_date = NULL,
                                       save_dir = "data/historical/results") {
  
  message("Scraping game results for ", year, " season...")
  
  # KenPom game log URL
  url <- paste0("https://kenpom.com/games.php?y=", year)
  
  tryCatch({
    page <- read_html(url)
    
    # Get games table
    games_table <- page %>%
      html_node("table") %>%
      html_table()
    
    if(is.null(games_table) || nrow(games_table) == 0) {
      stop("Could not find games table")
    }
    
    # Clean and parse
    # Note: KenPom game logs have columns like: Date, Team1, Score1, Team2, Score2
    # Adjust column parsing based on actual structure
    
    results <- games_table %>%
      mutate(
        year = year,
        date = mdy(Date),  # Adjust date parsing as needed
        # Parse other columns...
      )
    
    # Save
    dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
    out_file <- file.path(save_dir, paste0(year, "_games.csv"))
    write_csv(results, out_file)
    
    message("✓ Saved ", nrow(results), " games to ", out_file)
    return(results)
    
  }, error = function(e) {
    message("✗ Error scraping game results: ", e$message)
    return(NULL)
  })
}

# ============================================================================
# MANUAL IMPORT FROM CLIPBOARD (easier if scraping blocked)
# ============================================================================

import_kenpom_historical_clipboard <- function(year = 2024,
                                               save_dir = "data/historical/kenpom") {
  
  message("\n=== MANUAL IMPORT ===")
  message("1. Go to: https://kenpom.com/index.php?y=", year)
  message("2. Select the ENTIRE ratings table (Ctrl+A or Cmd+A)")
  message("3. Copy (Ctrl+C or Cmd+C)")
  message("4. Press [Enter] here when ready\n")
  
  readline(prompt = "Press [Enter] after copying...")
  
  # Read from clipboard (same as current KenPom import)
  sys <- Sys.info()[["sysname"]]
  txt <- if (sys == "Darwin") readLines(pipe("pbpaste")) else readLines("clipboard")
  txt <- txt[nzchar(txt)]
  
  tab_rows <- txt[grepl("\t", txt)]
  
  # Remove headers
  header_patterns <- c("^Rk\t", "^Rank\t", "Strength of Schedule", "^Team\t", "NCSOS")
  for(pattern in header_patterns) {
    tab_rows <- tab_rows[!grepl(pattern, tab_rows, ignore.case = TRUE)]
  }
  
  # Write temp file
  tmp <- tempfile(fileext = ".tsv")
  writeLines(tab_rows, tmp)
  
  # Read TSV
  df <- read.delim(tmp, header = FALSE, sep = "\t", stringsAsFactors = FALSE, 
                   fill = TRUE, quote = "")
  
  # Extract ratings (columns 2, 6, 8, 10 like current import)
  ratings <- data.frame(
    year = year,
    team = df[[2]],
    adj_o = df[[6]],
    adj_d = df[[8]],
    adj_t = df[[10]],
    stringsAsFactors = FALSE
  ) %>%
    mutate(
      team = str_squish(team),
      across(c(adj_o, adj_d, adj_t), ~ as.numeric(str_replace_all(as.character(.x), ",", "")))
    ) %>%
    filter(!is.na(team), nzchar(team), !is.na(adj_o))
  
  # Save
  dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
  out_file <- file.path(save_dir, paste0(year, "_ratings.csv"))
  write_csv(ratings, out_file)
  
  message("\n✓ SUCCESS!")
  message("  Saved ", nrow(ratings), " teams")
  message("  File: ", out_file)
  
  return(ratings)
}

# ============================================================================
# IMPORT MULTIPLE SEASONS
# ============================================================================

import_multiple_seasons <- function(years = c(2024, 2023, 2022),
                                    save_dir = "data/historical/kenpom") {
  
  all_ratings <- list()
  
  for(year in years) {
    message("\n", rep("=", 60))
    message("IMPORTING ", year, " SEASON")
    message(rep("=", 60))
    
    ratings <- import_kenpom_historical_clipboard(year, save_dir)
    
    if(!is.null(ratings)) {
      all_ratings[[as.character(year)]] <- ratings
    }
  }
  
  # Combine all seasons
  if(length(all_ratings) > 0) {
    combined <- bind_rows(all_ratings)
    combined_file <- file.path(save_dir, "all_historical_ratings.csv")
    write_csv(combined, combined_file)
    
    message("\n✓ ALL SEASONS IMPORTED!")
    message("  Total teams: ", nrow(combined))
    message("  Years: ", paste(unique(combined$year), collapse = ", "))
    message("  File: ", combined_file)
  }
  
  return(all_ratings)
}

# ============================================================================
# USAGE EXAMPLES
# ============================================================================

# Option 1: Try automated scraping (may not work if login required)
# ratings_2024 <- scrape_kenpom_historical_ratings(2024)

# Option 2: Manual clipboard import (RECOMMENDED)
# ratings_2024 <- import_kenpom_historical_clipboard(2024)

# Option 3: Import multiple seasons at once
# all_ratings <- import_multiple_seasons(years = c(2024, 2023, 2022, 2021))

# ============================================================================
# GET HISTORICAL GAME RESULTS FROM SPORTS REFERENCE (easier)
# ============================================================================

scrape_sports_reference_results <- function(year = 2024,
                                            save_dir = "data/historical/results") {
  
  message("Scraping game results from Sports-Reference for ", year, "...")
  
  # Sports-Reference has easier access to game logs
  # Format: basketball-reference.com or sports-reference.com/cbb
  
  base_url <- "https://www.sports-reference.com/cbb/seasons/"
  url <- paste0(base_url, year, "-schedule.html")
  
  message("URL: ", url)
  
  tryCatch({
    page <- read_html(url)
    
    # Get the schedule table
    schedule <- page %>%
      html_node("#schedule") %>%
      html_table()
    
    if(is.null(schedule)) {
      stop("Could not find schedule table")
    }
    
    # Clean and save
    results <- schedule %>%
      filter(!is.na(Date)) %>%
      transmute(
        date = mdy(Date),
        away_team = Visitor,
        away_score = as.numeric(`Visitor Pts`),
        home_team = Home,
        home_score = as.numeric(`Home Pts`)
      ) %>%
      filter(!is.na(away_score), !is.na(home_score))
    
    # Save
    dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
    out_file <- file.path(save_dir, paste0(year, "_games.csv"))
    write_csv(results, out_file)
    
    message("✓ Saved ", nrow(results), " games to ", out_file)
    return(results)
    
  }, error = function(e) {
    message("✗ Error: ", e$message)
    message("Sports-Reference may require a different approach")
    return(NULL)
  })
}

# ============================================================================
# QUICK START GUIDE
# ============================================================================

# For best results with KenPom historical data:
# 1. Import ratings manually (clipboard method)
# 2. Get game results from Sports-Reference (easier to scrape)
# 3. Match them together using team names

# Example workflow:
# historical_ratings <- import_multiple_seasons(c(2024, 2023, 2022))
# historical_games <- scrape_sports_reference_results(2024)