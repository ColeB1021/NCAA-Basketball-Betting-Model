# R/performance_tracker.R
# Backtest model against historical results and track ongoing performance

library(dplyr)
library(readr)
library(lubridate)
library(ggplot2)

source("R/cbb_model.R")

# ============================================================================
# BACKTESTING - Test model against historical results
# ============================================================================

backtest_against_results <- function(results_path = "data/games/results.csv",
                                     kp_dir = "data/vendor/kenpom",
                                     xwalk_path = "data/xwalk/espn_to_kp.csv",
                                     output_path = "outputs/backtest_results.csv",
                                     w_def_pull = 0.5) {
  
  message("\n=== BACKTESTING MODEL ===")
  
  # Load results
  if(!file.exists(results_path)) {
    stop("No results file found at ", results_path)
  }
  
  results <- read_csv(results_path, show_col_types = FALSE) %>%
    mutate(date = as.Date(date))
  
  message("Found ", nrow(results), " historical games")
  
  # Load KenPom data
  kp <- load_latest_kenpom(kp_dir)
  if(is.null(kp)) {
    stop("No KenPom data found")
  }
  
  # Load crosswalk to map ESPN names to KenPom names
  if(!file.exists(xwalk_path)) {
    warning("No crosswalk found. Using ESPN names as-is.")
    xwalk <- NULL
  } else {
    xwalk <- read_csv(xwalk_path, show_col_types = FALSE)
  }
  
  # Map team names
  if(!is.null(xwalk)) {
    map_name <- function(espn_name) {
      match <- xwalk %>% filter(espn == espn_name) %>% pull(kp)
      if(length(match) > 0 && !is.na(match[1])) return(match[1])
      return(espn_name)
    }
    
    results <- results %>%
      mutate(
        home_kp = sapply(home_team, map_name),
        away_kp = sapply(away_team, map_name)
      )
  } else {
    results <- results %>%
      mutate(
        home_kp = home_team,
        away_kp = away_team
      )
  }
  
  # Generate projections for each game
  message("Generating projections for ", nrow(results), " games...")
  
  backtested <- results %>%
    rowwise() %>%
    mutate(
      proj = list(project_game(home_kp, away_kp, 0, kp, w_def_pull))
    ) %>%
    ungroup() %>%
    tidyr::unnest(proj, names_sep = "_")
  
  # Calculate actual totals and spreads
  backtested <- backtested %>%
    mutate(
      actual_total = home_score + away_score,
      actual_spread = home_score - away_score,
      proj_total = proj_home_score + proj_away_score,
      proj_spread = proj_home_score - proj_away_score
    )
  
  # Calculate errors
  backtested <- backtested %>%
    mutate(
      total_error = proj_total - actual_total,
      spread_error = proj_spread - actual_spread,
      abs_total_error = abs(total_error),
      abs_spread_error = abs(spread_error),
      correct_side = (proj_spread > 0 & actual_spread > 0) | 
        (proj_spread < 0 & actual_spread < 0) |
        (proj_spread == 0 & actual_spread == 0),
      home_win_actual = home_score > away_score,
      home_win_proj = proj_home_score > proj_away_score,
      correct_winner = home_win_actual == home_win_proj
    )
  
  # Save detailed results
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  write_csv(backtested, output_path)
  
  # Calculate summary statistics
  valid_games <- backtested %>%
    filter(!is.na(proj_home_score) & !is.na(proj_away_score))
  
  summary <- tibble(
    games = nrow(valid_games),
    mae_total = mean(valid_games$abs_total_error, na.rm = TRUE),
    mae_spread = mean(valid_games$abs_spread_error, na.rm = TRUE),
    rmse_total = sqrt(mean(valid_games$total_error^2, na.rm = TRUE)),
    rmse_spread = sqrt(mean(valid_games$spread_error^2, na.rm = TRUE)),
    side_accuracy = mean(valid_games$correct_side, na.rm = TRUE),
    winner_accuracy = mean(valid_games$correct_winner, na.rm = TRUE),
    avg_total_bias = mean(valid_games$total_error, na.rm = TRUE),
    avg_spread_bias = mean(valid_games$spread_error, na.rm = TRUE)
  )
  
  # Print results
  message("\n=== BACKTEST RESULTS ===")
  message("Games analyzed: ", summary$games)
  message("\nTotal Points:")
  message("  MAE: ", round(summary$mae_total, 2), " points")
  message("  RMSE: ", round(summary$rmse_total, 2), " points")
  message("  Bias: ", round(summary$avg_total_bias, 2), " (", 
          ifelse(summary$avg_total_bias > 0, "Over", "Under"), ")")
  
  message("\nSpread:")
  message("  MAE: ", round(summary$mae_spread, 2), " points")
  message("  RMSE: ", round(summary$rmse_spread, 2), " points")
  message("  Side Accuracy: ", round(summary$side_accuracy * 100, 1), "%")
  message("  Winner Accuracy: ", round(summary$winner_accuracy * 100, 1), "%")
  
  message("\nDetailed results saved to: ", output_path)
  
  return(list(
    results = backtested,
    summary = summary
  ))
}

# ============================================================================
# PERFORMANCE TRACKING - Compare new projections to actual results
# ============================================================================

track_performance <- function(proj_path = "outputs/projections.csv",
                              results_path = "data/games/results.csv",
                              tracker_path = "outputs/performance_log.csv") {
  
  message("\n=== TRACKING PERFORMANCE ===")
  
  # Load projections
  if(!file.exists(proj_path)) {
    message("No projections file found. Run projections first.")
    return(NULL)
  }
  
  projections <- read_csv(proj_path, show_col_types = FALSE) %>%
    mutate(date = as.Date(date))
  
  # Load results
  if(!file.exists(results_path)) {
    message("No results file found yet. Run when games complete.")
    return(NULL)
  }
  
  results <- read_csv(results_path, show_col_types = FALSE) %>%
    mutate(date = as.Date(date))
  
  # Match projections to results
  # Use fuzzy matching on team names since ESPN vs KenPom names might differ slightly
  matched <- projections %>%
    inner_join(
      results,
      by = c("date" = "date", "home" = "home_team", "away" = "away_team"),
      suffix = c("_proj", "_actual")
    )
  
  if(nrow(matched) == 0) {
    message("No matching games found between projections and results.")
    message("This is normal if games haven't been played yet.")
    return(NULL)
  }
  
  # Calculate performance metrics
  performance <- matched %>%
    mutate(
      actual_total = home_score + away_score,
      proj_total = home_score_proj + away_score_proj,
      actual_spread = home_score - away_score,
      proj_spread = home_score_proj - away_score_proj,
      total_error = proj_total - actual_total,
      spread_error = proj_spread - actual_spread,
      abs_total_error = abs(total_error),
      abs_spread_error = abs(spread_error),
      correct_side = sign(proj_spread) == sign(actual_spread),
      correct_winner = (home_score_proj > away_score_proj) == (home_score > away_score)
    )
  
  # Update performance log
  if(file.exists(tracker_path)) {
    log <- read_csv(tracker_path, show_col_types = FALSE)
    log <- bind_rows(log, performance) %>%
      distinct(date, home, away, .keep_all = TRUE)
  } else {
    log <- performance
  }
  
  write_csv(log, tracker_path)
  
  message("Tracked ", nrow(performance), " completed games")
  message("Performance log updated: ", tracker_path)
  
  return(performance)
}

# ============================================================================
# ANALYSIS & REPORTING
# ============================================================================

analyze_performance <- function(tracker_path = "outputs/performance_log.csv",
                                last_n_days = NULL) {
  
  if(!file.exists(tracker_path)) {
    message("No performance log found. Track some games first.")
    return(NULL)
  }
  
  log <- read_csv(tracker_path, show_col_types = FALSE) %>%
    mutate(date = as.Date(date))
  
  # Filter to recent games if specified
  if(!is.null(last_n_days)) {
    cutoff <- Sys.Date() - last_n_days
    log <- log %>% filter(date >= cutoff)
  }
  
  message("\n=== PERFORMANCE ANALYSIS ===")
  message("Games: ", nrow(log))
  message("Date range: ", min(log$date), " to ", max(log$date))
  
  # Overall metrics
  message("\n--- Overall Performance ---")
  message("Total MAE: ", round(mean(log$abs_total_error, na.rm = TRUE), 2))
  message("Spread MAE: ", round(mean(log$abs_spread_error, na.rm = TRUE), 2))
  message("Side Accuracy: ", round(mean(log$correct_side, na.rm = TRUE) * 100, 1), "%")
  message("Winner Accuracy: ", round(mean(log$correct_winner, na.rm = TRUE) * 100, 1), "%")
  
  # Bias analysis
  message("\n--- Bias Analysis ---")
  message("Avg Total Error: ", round(mean(log$total_error, na.rm = TRUE), 2),
          " (", ifelse(mean(log$total_error) > 0, "tends to project OVER", "tends to project UNDER"), ")")
  message("Avg Spread Error: ", round(mean(log$spread_error, na.rm = TRUE), 2))
  
  # Performance by game total
  message("\n--- Performance by Game Type ---")
  
  log <- log %>%
    mutate(
      total_category = case_when(
        actual_total < 135 ~ "Low Scoring (<135)",
        actual_total < 150 ~ "Medium Scoring (135-150)",
        TRUE ~ "High Scoring (>150)"
      )
    )
  
  by_total <- log %>%
    group_by(total_category) %>%
    summarise(
      games = n(),
      mae_total = mean(abs_total_error, na.rm = TRUE),
      mae_spread = mean(abs_spread_error, na.rm = TRUE),
      .groups = "drop"
    )
  
  print(by_total)
  
  # Best and worst projections
  message("\n--- Best Projections (smallest total error) ---")
  best <- log %>%
    arrange(abs_total_error) %>%
    select(date, away, home, proj_total, actual_total, abs_total_error) %>%
    head(5)
  print(best)
  
  message("\n--- Worst Projections (largest total error) ---")
  worst <- log %>%
    arrange(desc(abs_total_error)) %>%
    select(date, away, home, proj_total, actual_total, abs_total_error) %>%
    head(5)
  print(worst)
  
  return(log)
}

# ============================================================================
# VISUALIZATION
# ============================================================================

plot_performance <- function(tracker_path = "outputs/performance_log.csv") {
  
  if(!file.exists(tracker_path)) {
    message("No performance log found.")
    return(NULL)
  }
  
  log <- read_csv(tracker_path, show_col_types = FALSE) %>%
    mutate(date = as.Date(date))
  
  # Plot 1: Error distribution
  p1 <- ggplot(log, aes(x = total_error)) +
    geom_histogram(bins = 30, fill = "steelblue", alpha = 0.7) +
    geom_vline(xintercept = 0, color = "red", linetype = "dashed") +
    labs(title = "Total Points Error Distribution",
         x = "Error (Projected - Actual)",
         y = "Count") +
    theme_minimal()
  
  # Plot 2: Spread error distribution
  p2 <- ggplot(log, aes(x = spread_error)) +
    geom_histogram(bins = 30, fill = "darkgreen", alpha = 0.7) +
    geom_vline(xintercept = 0, color = "red", linetype = "dashed") +
    labs(title = "Spread Error Distribution",
         x = "Error (Projected - Actual)",
         y = "Count") +
    theme_minimal()
  
  # Plot 3: Performance over time
  daily_performance <- log %>%
    group_by(date) %>%
    summarise(
      mae_total = mean(abs_total_error, na.rm = TRUE),
      mae_spread = mean(abs_spread_error, na.rm = TRUE),
      games = n(),
      .groups = "drop"
    )
  
  p3 <- ggplot(daily_performance, aes(x = date, y = mae_total)) +
    geom_line(color = "steelblue", size = 1) +
    geom_point(aes(size = games), color = "steelblue") +
    labs(title = "Total Points MAE Over Time",
         x = "Date",
         y = "MAE (points)",
         size = "Games") +
    theme_minimal()
  
  print(p1)
  readline(prompt = "Press [enter] for next plot")
  print(p2)
  readline(prompt = "Press [enter] for next plot")
  print(p3)
  
  return(list(p1 = p1, p2 = p2, p3 = p3))
}

# ============================================================================
# QUICK COMMANDS
# ============================================================================

# Run full backtest on all historical data
# backtest <- backtest_against_results()

# Track today's performance (after games complete)
# track_performance()

# Analyze all tracked performance
# analyze_performance()

# Visualize performance
# plot_performance()