# R/neutral_site_detector.R
# Detect neutral site games from known tournament schedules

library(dplyr)
library(readr)
library(lubridate)
library(stringr)

get_neutral_site_tournaments <- function(year = 2025) {
  
  # Major neutral site tournaments/events by date range
  tournaments <- tibble::tribble(
    ~start_date, ~end_date, ~tournament, ~location,
    
    # November tournaments
    "2024-11-25", "2024-11-27", "Maui Invitational", "Maui, HI",
    "2024-11-28", "2024-11-30", "Battle 4 Atlantis", "Paradise Island, Bahamas",
    "2024-11-28", "2024-11-30", "Phil Knight Invitational", "Portland, OR",
    "2024-11-28", "2024-11-30", "Myrtle Beach Invitational", "Myrtle Beach, SC",
    "2024-11-21", "2024-11-23", "Feast Week Tournaments", "Various",
    
    # Early season events
    "2024-11-04", "2024-11-04", "Champions Classic", "Atlanta, GA",
    "2024-11-11", "2024-11-11", "Legends Classic", "Brooklyn, NY",
    "2024-11-18", "2024-11-18", "Wooden Legacy", "Anaheim, CA",
    
    # December tournaments
    "2024-12-19", "2024-12-22", "Diamond Head Classic", "Honolulu, HI",
    "2024-12-26", "2024-12-28", "Legends Classic", "Newark, NJ",
    "2024-12-28", "2024-12-30", "Holiday tournaments", "Various",
    
    # Conference tournaments (March)
    "2025-03-10", "2025-03-16", "Conference Tournaments", "Various",
    
    # NCAA Tournament (March Madness)
    "2025-03-18", "2025-03-19", "First Four", "Dayton, OH",
    "2025-03-20", "2025-03-23", "NCAA Round 1 & 2", "Various",
    "2025-03-27", "2025-03-30", "Sweet 16 & Elite 8", "Various",
    "2025-04-05", "2025-04-05", "Final Four", "TBD",
    "2025-04-07", "2025-04-07", "National Championship", "TBD"
  ) %>%
    mutate(
      start_date = as.Date(start_date),
      end_date = as.Date(end_date)
    )
  
  return(tournaments)
}

mark_neutral_site_games <- function(schedule_df, year = 2025) {
  
  cat("\n=== DETECTING NEUTRAL SITE GAMES ===\n")
  
  # Ensure date is Date type
  schedule_df <- schedule_df %>%
    mutate(date = as.Date(date))
  
  # Get tournament calendar
  tournaments <- get_neutral_site_tournaments(year)
  
  # Check each game against tournament dates
  schedule_df <- schedule_df %>%
    rowwise() %>%
    mutate(
      is_neutral_tournament = any(
        tournaments$start_date <= date & tournaments$end_date >= date
      )
    ) %>%
    ungroup()
  
  # Override is_neutral if game falls in tournament window
  schedule_df <- schedule_df %>%
    mutate(
      is_neutral = if_else(is_neutral_tournament, 1L, is_neutral)
    )
  
  # Summary
  neutral_count <- sum(schedule_df$is_neutral == 1, na.rm = TRUE)
  neutral_tournament_count <- sum(schedule_df$is_neutral_tournament, na.rm = TRUE)
  
  cat("  Total games: ", nrow(schedule_df), "\n")
  cat("  Neutral site games: ", neutral_count, "\n")
  cat("  (", neutral_tournament_count, " from tournament calendar)\n\n")
  
  if(neutral_tournament_count > 0) {
    cat("Games in neutral site tournaments:\n")
    neutral_games <- schedule_df %>%
      filter(is_neutral_tournament) %>%
      select(date, away, home)
    print(neutral_games)
  }
  
  # Remove temporary column
  schedule_df <- schedule_df %>%
    select(-is_neutral_tournament)
  
  return(schedule_df)
}

# Function to integrate with your existing workflow
build_schedule_with_neutral_detection <- function(date_ymd,
                                                  xwalk_path = "data/xwalk/espn_to_kp.csv",
                                                  out_path = "data/games/schedule.csv",
                                                  detect_neutral = TRUE) {
  
  # Source the original schedule builder
  source("R/schedule_espn.R")
  
  # Build schedule normally
  schedule <- build_schedule_for_date(date_ymd, xwalk_path, out_path)
  
  if(nrow(schedule) == 0) {
    return(schedule)
  }
  
  # Apply neutral site detection if enabled
  if(detect_neutral) {
    year <- year(as.Date(date_ymd))
    schedule <- mark_neutral_site_games(schedule, year)
    
    # Save updated schedule
    write_csv(schedule, out_path)
    cat("✓ Saved schedule with neutral site detection: ", out_path, "\n")
  }
  
  return(schedule)
}

# Manual marking function if you need to mark specific games
mark_specific_games_neutral <- function(schedule_path = "data/games/schedule.csv",
                                        team_pairs = NULL) {
  
  schedule <- read_csv(schedule_path, show_col_types = FALSE)
  
  if(is.null(team_pairs)) {
    cat("No team pairs specified. Returning schedule unchanged.\n")
    return(schedule)
  }
  
  for(pair in team_pairs) {
    team1 <- pair[1]
    team2 <- pair[2]
    
    # Mark as neutral regardless of home/away order
    schedule <- schedule %>%
      mutate(
        is_neutral = if_else(
          (home == team1 & away == team2) | (home == team2 & away == team1),
          1L,
          is_neutral
        )
      )
    
    cat("✓ Marked ", team1, " vs ", team2, " as neutral site\n")
  }
  
  write_csv(schedule, schedule_path)
  cat("\n✓ Updated schedule saved\n")
  
  return(schedule)
}