# R/workflow_integrated.R
# Complete automated workflow for CBB predictions

source("R/schedule_espn.R")
source("R/cbb_model.R")

library(dplyr)
library(readr)
library(lubridate)
library(rvest)

# ============================================================================
# RESULTS SCRAPER (from our earlier work)
# ============================================================================

scrape_espn_api_style <- function(date = Sys.Date()) {
  date_str <- format(as.Date(date), "%Y%m%d")
  groups <- c(50, 51, 52, 53, 54, 55, 56, 57, 58, 59, 60, 100)
  all_games <- list()
  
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
            date = as.Date(date),
            away_team = teams[seq(1, length(teams), 2)][1:floor(num_games)],
            home_team = teams[seq(2, length(teams), 2)][1:floor(num_games)],
            away_score = as.numeric(scores[seq(1, length(scores), 2)])[1:floor(num_games)],
            home_score = as.numeric(scores[seq(2, length(scores), 2)])[1:floor(num_games)],
            stringsAsFactors = FALSE
          )
          
          all_games[[length(all_games) + 1]] <- game_data
        }
      }
      
      Sys.sleep(0.5)
    }, error = function(e) {})
  }
  
  if(length(all_games) > 0) {
    combined <- bind_rows(all_games) %>%
      distinct(away_team, home_team, .keep_all = TRUE) %>%
      filter(!is.na(away_score) & !is.na(home_score))
    return(combined)
  }
  
  return(NULL)
}

# ============================================================================
# WORKFLOW FUNCTIONS
# ============================================================================

# Step 1: Update historical results database
update_results_database <- function(days_back = 7,
                                    results_path = "data/games/results.csv",
                                    xwalk_path = "data/xwalk/espn_to_kp.csv") {
  
  message("\n=== UPDATING RESULTS DATABASE ===")
  
  # Load crosswalk for name mapping
  if (!file.exists(xwalk_path)) {
    message("Warning: No crosswalk found. Results will use ESPN names.")
    xwalk <- NULL
  } else {
    xwalk <- read_csv(xwalk_path, show_col_types = FALSE)
  }
  
  # Scrape recent results
  end_date <- Sys.Date() - 1  # Yesterday
  start_date <- end_date - days_back + 1
  
  all_results <- list()
  for(date in seq(start_date, end_date, by = "day")) {
    message("Scraping results for ", date, "...")
    result <- scrape_espn_api_style(date)
    if(!is.null(result) && nrow(result) > 0) {
      all_results[[length(all_results) + 1]] <- result
    }
    Sys.sleep(2)
  }
  
  if(length(all_results) == 0) {
    message("No new results found.")
    return(NULL)
  }
  
  new_results <- bind_rows(all_results)
  
  # Map to KenPom names if crosswalk exists
  if(!is.null(xwalk)) {
    map_name <- function(espn_name) {
      match <- xwalk %>% filter(espn == espn_name) %>% pull(kp)
      if(length(match) > 0 && !is.na(match[1])) return(match[1])
      return(espn_name)  # Keep ESPN name if no match
    }
    
    new_results <- new_results %>%
      mutate(
        home_team = sapply(home_team, map_name),
        away_team = sapply(away_team, map_name)
      )
  }
  
  # Merge with existing results
  if(file.exists(results_path)) {
    existing <- read_csv(results_path, show_col_types = FALSE)
    existing$date <- as.Date(existing$date)
    
    # Remove duplicates
    existing <- existing %>%
      anti_join(new_results, by = c("date", "home_team", "away_team"))
    
    updated <- bind_rows(existing, new_results) %>%
      arrange(date)
  } else {
    updated <- new_results
  }
  
  # Save
  dir.create(dirname(results_path), recursive = TRUE, showWarnings = FALSE)
  write_csv(updated, results_path)
  
  message("Results database updated: ", nrow(new_results), " new games")
  message("Total games in database: ", nrow(updated))
  
  return(updated)
}

# Step 2: Full daily workflow
run_daily_workflow <- function(date = as.character(Sys.Date()),
                               update_results = TRUE,
                               days_back = 3,
                               kp_dir = "data/vendor/kenpom",
                               xwalk_path = "data/xwalk/espn_to_kp.csv",
                               results_path = "data/games/results.csv",
                               out_path = "outputs/projections.csv",
                               w_def_pull = 0.5) {
  
  message("\n" , rep("=", 70))
  message("DAILY CBB WORKFLOW - ", date)
  message(rep("=", 70), "\n")
  
  # Step 1: Update results database (if enabled)
  if(update_results) {
    update_results_database(days_back, results_path, xwalk_path)
  }
  
  # Step 2: Build today's schedule
  message("\n=== BUILDING SCHEDULE ===")
  tryCatch({
    build_schedule_for_date(
      date_ymd = date,
      xwalk_path = xwalk_path,
      out_path = "data/games/schedule.csv"
    )
  }, error = function(e) {
    message("Error building schedule: ", e$message)
    message("You may need to update the crosswalk file.")
    stop(e)
  })
  
  # Step 3: Generate projections
  message("\n=== GENERATING PROJECTIONS ===")
  projections <- run_model(
    sched_path = "data/games/schedule.csv",
    kp_dir = kp_dir,
    out_path = out_path,
    w_def_pull = w_def_pull
  )
  
  # Step 4: Display summary
  if(nrow(projections) > 0) {
    message("\n=== TODAY'S PROJECTIONS SUMMARY ===")
    
    summary <- projections %>%
      summarise(
        games = n(),
        avg_total = mean(total, na.rm = TRUE),
        avg_spread = mean(abs(spread), na.rm = TRUE),
        close_games = sum(abs(spread) <= 3, na.rm = TRUE),
        high_scoring = sum(total >= 150, na.rm = TRUE)
      )
    
    message("Total games: ", summary$games)
    message("Average total: ", round(summary$avg_total, 1))
    message("Average spread: ", round(summary$avg_spread, 1))
    message("Close games (≤3 pts): ", summary$close_games)
    message("High-scoring games (≥150): ", summary$high_scoring)
    
    # Show top games
    message("\n=== TOP GAMES BY INTEREST ===")
    top_games <- projections %>%
      filter(!is.na(spread)) %>%
      arrange(abs(spread)) %>%
      head(5) %>%
      select(away, home, away_score, home_score, spread, total, home_win_prob)
    
    print(top_games, n = 5)
  }
  
  message("\n", rep("=", 70))
  message("WORKFLOW COMPLETE")
  message(rep("=", 70), "\n")
  
  invisible(projections)
}

# Quick helper: Run everything for today
run_today <- function() {
  run_daily_workflow(
    date = as.character(Sys.Date()),
    update_results = TRUE,
    days_back = 3
  )
}

# Quick helper: Just get projections (no results update)
quick_projections <- function(date = as.character(Sys.Date())) {
  run_daily_workflow(
    date = date,
    update_results = FALSE
  )
}