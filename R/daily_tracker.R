# R/daily_tracker.R
# Automated daily tracking and reporting system

library(dplyr)
library(readr)
library(lubridate)

# ============================================================================
# MAIN DAILY WORKFLOW WITH TRACKING
# ============================================================================

run_daily_with_tracking <- function(date = as.character(Sys.Date())) {
  
  cat("\n")
  cat(rep("=", 80), "\n", sep = "")
  cat("AUTOMATED DAILY CBB MODEL TRACKER - ", format(Sys.Date(), "%A, %B %d, %Y"), "\n")
  cat(rep("=", 80), "\n\n", sep = "")
  
  # Step 1: Run the daily workflow (results + schedule + projections)
  source("R/workflow_integrated.R")
  run_today()
  
  # Step 2: Match yesterday's projections to actual results
  yesterday <- as.character(Sys.Date() - 1)
  track_yesterday(yesterday)
  
  # Step 3: Generate performance report
  generate_daily_report()
  
  # Step 4: Show today's games summary
  show_todays_slate()
  
  cat("\n")
  cat(rep("=", 80), "\n", sep = "")
  cat("TRACKING COMPLETE - Ready to analyze today's games!\n")
  cat(rep("=", 80), "\n\n", sep = "")
}

# ============================================================================
# TRACK YESTERDAY'S PERFORMANCE
# ============================================================================

track_yesterday <- function(date_str) {
  
  cat("\n--- TRACKING YESTERDAY'S PERFORMANCE ---\n")
  
  # Wrap entire function in tryCatch to avoid breaking the workflow
  tryCatch({
    
    # Load yesterday's projections (if they exist)
    proj_file <- "outputs/projections_archive.csv"
    
    # Check if we have archived projections
    if(!file.exists(proj_file)) {
      cat("No archived projections found. Run archive_projections() to enable tracking.\n")
      return(invisible(NULL))
    }
    
    # Parse date properly with error handling
    target_date <- tryCatch(
      as.Date(date_str, format = "%Y-%m-%d"),
      error = function(e) {
        tryCatch(ymd(date_str), error = function(e2) NULL)
      }
    )
    
    if(is.null(target_date) || is.na(target_date)) {
      cat("Could not parse date:", date_str, "\n")
      return(invisible(NULL))
    }
    
    cat("Looking for projections from:", as.character(target_date), "\n")
    
    # Read and parse projections archive
    yesterday_projs <- read_csv(proj_file, show_col_types = FALSE) %>%
      mutate(date = as.Date(date, format = "%m/%d/%y")) %>%
      filter(date == target_date)
    
    if(nrow(yesterday_projs) == 0) {
      cat("No projections found for", as.character(target_date), "\n")
      cat("(Run archive_projections() after making picks to enable tracking)\n")
      return(invisible(NULL))
    }
    
    # Load actual results
    if(!file.exists("data/games/results.csv")) {
      cat("No results file found yet.\n")
      return(invisible(NULL))
    }
    
    results <- read_csv("data/games/results.csv", show_col_types = FALSE) %>%
      mutate(date = as.Date(date, format = "%Y-%m-%d")) %>%
      filter(date == target_date)
    
    if(nrow(results) == 0) {
      cat("No results found for", as.character(target_date), "yet.\n")
      return(invisible(NULL))
    }
    
    # Match projections to results
    matched <- yesterday_projs %>%
      inner_join(results, 
                 by = c("home", "away"),
                 suffix = c("_proj", "_res"))
    
    if(nrow(matched) == 0) {
      cat("Could not match any games (team name mismatch).\n")
      return(invisible(NULL))
    }
    
    cat("Matched", nrow(matched), "games\n")
    
    # Calculate performance - flexible column handling
    performance <- matched %>%
      mutate(
        # Find the score columns (they might have different names after join)
        actual_home = if("home_score_res" %in% names(.)) home_score_res else 
          if("home_score" %in% names(.)) home_score else NA_real_,
        actual_away = if("away_score_res" %in% names(.)) away_score_res else
          if("away_score" %in% names(.)) away_score else NA_real_,
        proj_home = if("home_score_proj" %in% names(.)) home_score_proj else home_score,
        proj_away = if("away_score_proj" %in% names(.)) away_score_proj else away_score,
        
        actual_total = actual_home + actual_away,
        actual_spread = actual_home - actual_away,
        proj_total = if("total_proj" %in% names(.)) total_proj else total,
        proj_spread = if("spread_proj" %in% names(.)) spread_proj else spread,
        
        total_error = proj_total - actual_total,
        spread_error = proj_spread - actual_spread,
        abs_total_error = abs(total_error),
        abs_spread_error = abs(spread_error),
        correct_winner = (proj_spread > 0 & actual_spread > 0) | 
          (proj_spread < 0 & actual_spread < 0)
      )
    
    # Print summary
    cat("\n", as.character(target_date), " Performance:\n", sep = "")
    cat("  Games tracked:", nrow(performance), "\n")
    cat("  Total MAE:", round(mean(performance$abs_total_error, na.rm = TRUE), 2), "\n")
    cat("  Spread MAE:", round(mean(performance$abs_spread_error, na.rm = TRUE), 2), "\n")
    cat("  Winner Accuracy:", round(mean(performance$correct_winner, na.rm = TRUE) * 100, 1), "%\n")
    
    # Save to log
    log_path <- "outputs/daily_performance_log.csv"
    if(file.exists(log_path)) {
      log <- read_csv(log_path, show_col_types = FALSE)
      log <- bind_rows(log, performance) %>%
        distinct(date.x, home, away, .keep_all = TRUE)
    } else {
      log <- performance
    }
    write_csv(log, log_path)
    
    invisible(performance)
    
  }, error = function(e) {
    cat("Error tracking yesterday's performance:", e$message, "\n")
    cat("Skipping tracking (this won't affect today's projections)\n")
    return(invisible(NULL))
  })
}

# ============================================================================
# GENERATE ROLLING PERFORMANCE REPORT
# ============================================================================

generate_daily_report <- function(last_n_days = 7) {
  
  cat("\n--- ROLLING ", last_n_days, "-DAY PERFORMANCE REPORT ---\n", sep = "")
  
  log_path <- "outputs/daily_performance_log.csv"
  
  if(!file.exists(log_path)) {
    cat("No performance data yet. Run tracking for a few days first.\n")
    return(invisible(NULL))
  }
  
  log <- read_csv(log_path, show_col_types = FALSE) %>%
    mutate(date = as.Date(date))
  
  # Filter to last N days
  cutoff <- Sys.Date() - last_n_days
  recent <- log %>% filter(date >= cutoff)
  
  if(nrow(recent) == 0) {
    cat("Not enough recent data (need ", last_n_days, " days).\n")
    return(invisible(NULL))
  }
  
  # Overall metrics
  cat("\nOverall (last ", last_n_days, " days, ", nrow(recent), " games):\n", sep = "")
  cat("  Total MAE: ", round(mean(recent$abs_total_error, na.rm = TRUE), 2), "\n")
  cat("  Spread MAE: ", round(mean(recent$abs_spread_error, na.rm = TRUE), 2), "\n")
  cat("  Winner Accuracy: ", round(mean(recent$correct_winner, na.rm = TRUE) * 100, 1), "%\n")
  cat("  Side Accuracy: ", round(mean(recent$correct_side, na.rm = TRUE) * 100, 1), "%\n")
  cat("  Total Bias: ", round(mean(recent$total_error, na.rm = TRUE), 2), 
      " (", ifelse(mean(recent$total_error) > 0, "Over", "Under"), ")\n", sep = "")
  
  # Daily breakdown
  cat("\nDaily breakdown:\n")
  daily <- recent %>%
    group_by(date) %>%
    summarise(
      games = n(),
      total_mae = round(mean(abs_total_error, na.rm = TRUE), 1),
      spread_mae = round(mean(abs_spread_error, na.rm = TRUE), 1),
      win_pct = round(mean(correct_winner, na.rm = TRUE) * 100, 0),
      .groups = "drop"
    )
  
  print(daily, n = Inf)
  
  # Trend
  if(nrow(daily) >= 3) {
    recent_3 <- tail(daily, 3)
    earlier_3 <- head(daily, min(3, nrow(daily) - 3))
    
    if(nrow(earlier_3) > 0) {
      recent_mae <- mean(recent_3$total_mae)
      earlier_mae <- mean(earlier_3$total_mae)
      trend <- recent_mae - earlier_mae
      
      cat("\nTrend: ", ifelse(trend < 0, "📈 IMPROVING", "📉 DECLINING"), 
          " (", round(abs(trend), 1), " pts)\n", sep = "")
    }
  }
  
  invisible(recent)
}

# ============================================================================
# SHOW TODAY'S SLATE
# ============================================================================

show_todays_slate <- function() {
  
  cat("\n--- TODAY'S GAMES ---\n")
  
  proj <- read_csv("outputs/projections.csv", show_col_types = FALSE)
  
  cat("Total games: ", nrow(proj), "\n\n")
  
  # Highlight interesting games
  cat("Games to watch (close spreads):\n")
  close_games <- proj %>%
    filter(!is.na(spread), abs(spread) <= 5) %>%
    arrange(abs(spread)) %>%
    select(away, home, spread, total, home_win_prob) %>%
    head(5)
  
  if(nrow(close_games) > 0) {
    print(close_games, n = 5)
  } else {
    cat("  No close games today.\n")
  }
  
  cat("\nBig favorites (spread > 15):\n")
  blowouts <- proj %>%
    filter(!is.na(spread), abs(spread) > 15) %>%
    arrange(desc(abs(spread))) %>%
    select(away, home, spread, total) %>%
    head(5)
  
  if(nrow(blowouts) > 0) {
    print(blowouts, n = 5)
  } else {
    cat("  No big favorites today.\n")
  }
}

# ============================================================================
# ARCHIVE TODAY'S PROJECTIONS (for tracking tomorrow)
# ============================================================================

archive_projections <- function() {
  
  proj <- read_csv("outputs/projections.csv", show_col_types = FALSE)
  archive_path <- "outputs/projections_archive.csv"
  
  if(file.exists(archive_path)) {
    archive <- read_csv(archive_path, show_col_types = FALSE)
    # Remove today's date if it already exists, then add new
    archive <- archive %>% filter(date != proj$date[1])
    archive <- bind_rows(archive, proj)
  } else {
    archive <- proj
  }
  
  write_csv(archive, archive_path)
  message("✓ Archived today's projections for tomorrow's tracking")
}

# ============================================================================
# QUICK COMMANDS
# ============================================================================

# Run complete daily workflow with tracking
# run_daily_with_tracking()

# Archive today's projections (run this after making your picks)
# archive_projections()

# View just the performance report
# generate_daily_report(last_n_days = 7)