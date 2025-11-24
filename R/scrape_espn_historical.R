# R/scrape_espn_historical.R ...Fixed version
scrape_espn_historical_season <- function(start_date = "2024-11-01", 
                                          end_date = "2025-04-10",
                                          save_path = "data/historical/results/2024_season.csv") {
  
  # Convert to Date objects
  start_dt <- as.Date(start_date)
  end_dt <- as.Date(end_date)
  
  message("Scraping ESPN for full season: ", start_date, " to ", end_date)
  
  # Generate all dates in the season
  dates <- seq(start_dt, end_dt, by = "day")
  
  all_games <- list()
  groups <- c(50, 51, 52, 53, 54, 55, 56, 57, 58, 59, 60, 100)
  
  for(i in seq_along(dates)) {
    date <- dates[i]
    date_str <- format(date, "%Y%m%d")
    date_display <- format(date, "%Y-%m-%d")
    
    message("\n[", i, "/", length(dates), "] Scraping ", date_display, "...")
    
    day_games <- list()
    
    for(group in groups) {
      url <- paste0("https://www.espn.com/mens-college-basketball/scoreboard/_/group/", 
                    group, "/date/", date_str)
      
      tryCatch({
        page <- read_html(url)
        
        teams <- page %>% html_nodes(".ScoreCell__TeamName") %>% html_text(trim = TRUE)
        scores <- page %>% html_nodes(".ScoreCell__Score") %>% html_text(trim = TRUE)
        
        if(length(teams) >= 2 && length(scores) >= 2) {
          num_games <- min(length(teams) / 2, length(scores) / 2)
          
          if(num_games > 0) {
            game_data <- data.frame(
              date = date,
              away_team = teams[seq(1, length(teams), 2)][1:floor(num_games)],
              home_team = teams[seq(2, length(teams), 2)][1:floor(num_games)],
              away_score = as.numeric(scores[seq(1, length(scores), 2)])[1:floor(num_games)],
              home_score = as.numeric(scores[seq(2, length(scores), 2)])[1:floor(num_games)],
              stringsAsFactors = FALSE
            )
            
            day_games[[length(day_games) + 1]] <- game_data
          }
        }
        
        Sys.sleep(0.3)
      }, error = function(e) {})
    }
    
    if(length(day_games) > 0) {
      day_combined <- bind_rows(day_games) %>%
        distinct(away_team, home_team, .keep_all = TRUE) %>%
        filter(!is.na(away_score) & !is.na(home_score))
      
      all_games[[length(all_games) + 1]] <- day_combined
      message("  Found ", nrow(day_combined), " games (Total so far: ", 
              sum(sapply(all_games, nrow)), ")")
    } else {
      message("  No games found")
    }
    
    # Save progress every 20 days
    if(i %% 20 == 0 && length(all_games) > 0) {
      temp_save <- bind_rows(all_games)
      dir.create(dirname(save_path), recursive = TRUE, showWarnings = FALSE)
      write_csv(temp_save, save_path)
      message("  ✓ Progress saved: ", nrow(temp_save), " total games")
    }
    
    Sys.sleep(1)
  }
  
  # Final save
  if(length(all_games) > 0) {
    final_data <- bind_rows(all_games) %>%
      distinct(date, away_team, home_team, .keep_all = TRUE)
    
    dir.create(dirname(save_path), recursive = TRUE, showWarnings = FALSE)
    write_csv(final_data, save_path)
    
    message("\n✓ COMPLETE!")
    message("  Total games: ", nrow(final_data))
    message("  Date range: ", min(final_data$date), " to ", max(final_data$date))
    message("  Saved to: ", save_path)
    
    return(final_data)
  }
  
  return(NULL)
}

# Now run it
games_2024 <- scrape_espn_historical_season(
  start_date = "2024-11-01", 
  end_date = "2025-04-15"
)


# Scrape multiple seasons
scrape_all_seasons <- function() {
  
  seasons <- list(
    list(year = 2022, start = "2021-11-01", end = "2022-04-10"),
    list(year = 2023, start = "2022-11-01", end = "2023-04-10"),
    list(year = 2024, start = "2023-11-01", end = "2024-04-10"),
    list(year = 2025, start = "2024-11-01", end = "2025-04-10")
  )
  
  for(season in seasons) {
    cat("\n")
    cat(rep("=", 70), "\n", sep = "")
    cat("SCRAPING ", season$year-1, "-", season$year, " SEASON\n", sep = "")
    cat(rep("=", 70), "\n\n", sep = "")
    
    save_path <- paste0("data/historical/results/", season$year, "_season.csv")
    
    # Check if already exists
    if(file.exists(save_path)) {
      existing <- read_csv(save_path, show_col_types = FALSE)
      message("✓ Already have ", nrow(existing), " games for ", season$year)
      response <- readline(prompt = "Re-scrape this season? (y/n): ")
      if(tolower(response) != "y") {
        next
      }
    }
    
    # Scrape the season
    games <- scrape_espn_historical_season(
      start_date = season$start,
      end_date = season$end,
      save_path = save_path
    )
    
    if(!is.null(games)) {
      message("\n✓ ", season$year, " complete: ", nrow(games), " games")
    }
    
    # Take a break between seasons
    Sys.sleep(5)
  }
  
  cat("\n")
  cat(rep("=", 70), "\n", sep = "")
  cat("ALL SEASONS COMPLETE!\n")
  cat(rep("=", 70), "\n", sep = "")
}

# Run all seasons
scrape_all_seasons()