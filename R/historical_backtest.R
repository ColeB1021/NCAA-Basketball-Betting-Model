# R/historical_backtest_enhanced.R
# Enhanced version with Vegas line comparison and value betting analysis
rm(list = ls())

library(dplyr)
library(readr)
library(lubridate)

# Load your model functions
source("R/cbb_model.R")

# ============================================================================
# PREPARE DATA FUNCTION
# ============================================================================

prep_hist_data <- function(year) {
  
  # Load ratings
  ratings <- read_csv(paste0("data/historical/kenpom/", year, "_ratings.csv"), 
                      show_col_types = FALSE) %>%
    transmute(
      team = TeamName,
      adj_o = AdjOE,
      adj_d = AdjDE,
      adj_t = AdjTempo,
      adj_em = AdjOE - AdjDE,  # Add efficiency margin
      hca_pp100 = 4.0  # Updated from 3.5
    ) %>%
    filter(!is.na(adj_o))
  
  # Load games
  games <- read_csv(paste0("data/historical/results/", year, "_season.csv"), 
                    show_col_types = FALSE)
  
  # Load crosswalk
  xwalk <- read_csv("data/xwalk/espn_to_kp.csv", show_col_types = FALSE)
  
  # Map names
  map_name <- function(espn_name) {
    match <- xwalk %>% filter(espn == espn_name) %>% pull(kp)
    if(length(match) > 0 && !is.na(match[1])) return(match[1])
    return(espn_name)
  }
  
  games <- games %>%
    mutate(
      home_kp = sapply(home_team, map_name),
      away_kp = sapply(away_team, map_name)
    )
  
  return(list(ratings = ratings, games = games))
}

# ============================================================================
# BACKTEST ONE SEASON
# ============================================================================

backtest_season <- function(year, w_def_pull = 0.35) {
  
  message("\n=== BACKTESTING ", year, " ===")
  
  data <- prep_hist_data(year)
  
  message("Projecting ", nrow(data$games), " games...")
  
  # Project each game
  results <- data$games %>%
    rowwise() %>%
    mutate(
      proj = list(project_game(home_kp, away_kp, 0, data$ratings, w_def_pull))
    ) %>%
    ungroup() %>%
    tidyr::unnest(proj, names_sep = "_") %>%
    mutate(
      actual_total = home_score + away_score,
      actual_spread = home_score - away_score,
      proj_total = proj_home_score + proj_away_score,
      proj_spread = proj_home_score - proj_away_score,
      total_error = proj_total - actual_total,
      spread_error = proj_spread - actual_spread,
      abs_total_error = abs(total_error),
      abs_spread_error = abs(spread_error),
      correct_winner = (proj_spread > 0 & actual_spread > 0) | 
        (proj_spread < 0 & actual_spread < 0)
    ) %>%
    filter(!is.na(proj_home_score))
  
  # Summary
  message("\n", year, " RESULTS:")
  message("  Games: ", nrow(results))
  message("  Total MAE: ", round(mean(results$abs_total_error), 2))
  message("  Spread MAE: ", round(mean(results$abs_spread_error), 2))
  message("  Winner Acc: ", round(mean(results$correct_winner) * 100, 1), "%")
  
  # Save
  write_csv(results, paste0("outputs/backtest_", year, ".csv"))
  
  return(results)
}

# ============================================================================
# NEW: VEGAS COMPARISON ANALYSIS
# ============================================================================

vegas_value_analysis <- function(backtest_results, vegas_lines) {
  
  # Merge backtest with Vegas lines
  comparison <- backtest_results %>%
    left_join(vegas_lines, by = c("date", "home_kp" = "home", "away_kp" = "away")) %>%
    filter(!is.na(vegas_spread)) %>%
    mutate(
      # Calculate disagreement
      model_vegas_diff = abs(proj_spread - vegas_spread),
      
      # Identify which side model likes
      model_more_conservative = abs(proj_spread) < abs(vegas_spread),
      
      # Determine bet side when disagreement >= 5
      bet_side = case_when(
        model_vegas_diff < 5 ~ "PASS",
        model_more_conservative ~ "UNDERDOG",  # Model sees smaller spread = take dog
        TRUE ~ "FAVORITE"  # Model sees bigger spread = take favorite
      ),
      
      # Determine if bet would have covered
      underdog_covered = case_when(
        vegas_spread > 0 ~ actual_spread > vegas_spread,  # Away dog
        vegas_spread < 0 ~ actual_spread < vegas_spread,  # Home dog
        TRUE ~ NA
      ),
      
      favorite_covered = !underdog_covered,
      
      bet_won = case_when(
        bet_side == "PASS" ~ NA,
        bet_side == "UNDERDOG" ~ underdog_covered,
        bet_side == "FAVORITE" ~ favorite_covered,
        TRUE ~ NA
      )
    )
  
  return(comparison)
}

# ============================================================================
# NEW: VALUE BET PERFORMANCE REPORT
# ============================================================================

value_bet_report <- function(comparison_data) {
  
  cat("\n")
  cat("═══════════════════════════════════════════════════════════════════════\n")
  cat("                    VALUE BETTING ANALYSIS                              \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  
  # Filter for value bets (5+ point disagreements)
  value_bets <- comparison_data %>%
    filter(bet_side != "PASS", !is.na(bet_won))
  
  if(nrow(value_bets) == 0) {
    cat("No value bets found (need Vegas lines data)\n")
    return(NULL)
  }
  
  # Overall performance
  overall <- value_bets %>%
    summarise(
      total_bets = n(),
      wins = sum(bet_won),
      losses = sum(!bet_won),
      win_rate = mean(bet_won),
      breakeven_rate = 0.524,
      edge = win_rate - breakeven_rate,
      roi = (wins * 0.91 - losses) / total_bets  # -110 juice
    )
  
  cat("OVERALL VALUE BET PERFORMANCE:\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  cat("Total Bets:     ", overall$total_bets, "\n")
  cat("Win Rate:       ", round(overall$win_rate * 100, 1), "%\n")
  cat("Breakeven:      52.4%\n")
  cat("Edge:           ", ifelse(overall$edge > 0, "+", ""), 
      round(overall$edge * 100, 1), "%\n")
  cat("ROI:            ", ifelse(overall$roi > 0, "+", ""), 
      round(overall$roi * 100, 1), "%\n\n")
  
  if(overall$win_rate > 0.55) {
    cat("✅ STRONG EDGE - Model has significant predictive value!\n\n")
  } else if(overall$win_rate > 0.524) {
    cat("✓ PROFITABLE - Model beats the juice\n\n")
  } else {
    cat("⚠️  UNPROFITABLE - Model needs improvement\n\n")
  }
  
  # By bet type
  cat("BY BET TYPE:\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  by_type <- value_bets %>%
    group_by(bet_side) %>%
    summarise(
      bets = n(),
      wins = sum(bet_won),
      win_rate = mean(bet_won),
      roi = (wins * 0.91 - (bets - wins)) / bets,
      .groups = "drop"
    )
  print(by_type)
  cat("\n")
  
  # By disagreement size
  cat("BY DISAGREEMENT SIZE:\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  by_diff <- value_bets %>%
    mutate(
      diff_bucket = cut(model_vegas_diff, 
                        breaks = c(5, 7, 10, 15, 100),
                        labels = c("5-7 pts", "7-10 pts", "10-15 pts", "15+ pts"))
    ) %>%
    group_by(diff_bucket) %>%
    summarise(
      bets = n(),
      wins = sum(bet_won),
      win_rate = mean(bet_won),
      avg_diff = mean(model_vegas_diff),
      .groups = "drop"
    )
  print(by_diff)
  cat("\n")
  
  # By spread size
  cat("BY VEGAS SPREAD SIZE:\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  by_spread <- value_bets %>%
    mutate(
      spread_bucket = cut(abs(vegas_spread),
                          breaks = c(0, 10, 20, 30, 100),
                          labels = c("<10", "10-20", "20-30", "30+"))
    ) %>%
    group_by(spread_bucket) %>%
    summarise(
      bets = n(),
      wins = sum(bet_won),
      win_rate = mean(bet_won),
      .groups = "drop"
    )
  print(by_spread)
  cat("\n")
  
  # Best performing scenarios
  cat("BEST VALUE OPPORTUNITIES:\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  
  best_scenarios <- value_bets %>%
    mutate(
      scenario = paste0(bet_side, " / ", 
                        cut(abs(vegas_spread), breaks = c(0, 10, 20, 100),
                            labels = c("<10", "10-20", "20+")))
    ) %>%
    group_by(scenario) %>%
    summarise(
      bets = n(),
      win_rate = mean(bet_won),
      .groups = "drop"
    ) %>%
    filter(bets >= 10) %>%  # At least 10 bets
    arrange(desc(win_rate)) %>%
    head(5)
  
  print(best_scenarios)
  cat("\n")
  
  # Save detailed results
  write_csv(value_bets, "outputs/value_bets_analysis.csv")
  cat("Detailed results saved to: outputs/value_bets_analysis.csv\n\n")
  
  return(list(
    overall = overall,
    by_type = by_type,
    by_diff = by_diff,
    by_spread = by_spread,
    best_scenarios = best_scenarios
  ))
}

# ============================================================================
# NEW: FIND TODAY'S VALUE BETS
# ============================================================================

find_todays_value <- function(model_projections, vegas_lines, min_edge = 5) {
  
  comparison <- model_projections %>%
    left_join(vegas_lines, by = c("home", "away")) %>%
    filter(!is.na(vegas_spread)) %>%
    mutate(
      model_vegas_diff = abs(spread - vegas_spread),
      model_more_conservative = abs(spread) < abs(vegas_spread),
      
      bet_recommendation = case_when(
        model_vegas_diff < min_edge ~ "PASS",
        model_more_conservative & model_vegas_diff >= 7 ~ "STRONG VALUE - DOG",
        model_more_conservative & model_vegas_diff >= 5 ~ "VALUE - DOG",
        !model_more_conservative & model_vegas_diff >= 7 ~ "STRONG VALUE - FAV",
        !model_more_conservative & model_vegas_diff >= 5 ~ "VALUE - FAV",
        TRUE ~ "PASS"
      ),
      
      bet_side = if_else(vegas_spread > 0, away, home),
      bet_line = abs(vegas_spread)
    ) %>%
    filter(bet_recommendation != "PASS") %>%
    arrange(desc(model_vegas_diff))
  
  if(nrow(comparison) > 0) {
    cat("\n═══════════════════════════════════════════════════════════════════════\n")
    cat("                    TODAY'S VALUE BETS                                  \n")
    cat("═══════════════════════════════════════════════════════════════════════\n\n")
    
    for(i in 1:nrow(comparison)) {
      game <- comparison[i,]
      cat(i, ". ", game$away, " @ ", game$home, "\n", sep = "")
      cat("   BET: ", game$bet_side, " ", 
          ifelse(game$vegas_spread > 0, "+", ""), game$bet_line, "\n", sep = "")
      cat("   Model: ", game$spread, " | Vegas: ", game$vegas_spread, 
          " | Edge: ", round(game$model_vegas_diff, 1), " pts\n", sep = "")
      cat("   ", game$bet_recommendation, "\n\n", sep = "")
    }
  } else {
    cat("\nNo value bets found today (no 5+ point disagreements)\n\n")
  }
  
  return(comparison)
}

# ============================================================================
# RUN BACKTESTS
# ============================================================================

cat("\n")
cat("═══════════════════════════════════════════════════════════════════════\n")
cat("              RUNNING HISTORICAL BACKTESTS                              \n")
cat("═══════════════════════════════════════════════════════════════════════\n")

# Run with current model settings
bt_2024 <- backtest_season(2024)
bt_2023 <- backtest_season(2023)

# Combined results
combined <- bind_rows(
  bt_2024 %>% mutate(year = 2024),
  bt_2023 %>% mutate(year = 2023)
)

cat("\n═══════════════════════════════════════════════════════════════════════\n")
cat("                    COMBINED BACKTEST RESULTS                           \n")
cat("═══════════════════════════════════════════════════════════════════════\n\n")
cat("Total Games:       ", nrow(combined), "\n")
cat("Overall Total MAE: ", round(mean(combined$abs_total_error), 2), "\n")
cat("Overall Spread MAE:", round(mean(combined$abs_spread_error), 2), "\n")
cat("Winner Accuracy:   ", round(mean(combined$correct_winner) * 100, 1), "%\n\n")

# ============================================================================
# VEGAS VALUE ANALYSIS (IF VEGAS DATA AVAILABLE)
# ============================================================================

# Check if Vegas lines exist
vegas_file <- "data/historical/vegas/vegas_lines_2024.csv"

if(file.exists(vegas_file)) {
  
  cat("\n═══════════════════════════════════════════════════════════════════════\n")
  cat("              LOADING VEGAS LINES FOR VALUE ANALYSIS                    \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  
  vegas_lines <- read_csv(vegas_file, show_col_types = FALSE)
  
  comparison <- vegas_value_analysis(bt_2024, vegas_lines)
  value_report <- value_bet_report(comparison)
  
  # If profitable, show betting strategy
  if(!is.null(value_report) && value_report$overall$win_rate > 0.524) {
    cat("═══════════════════════════════════════════════════════════════════════\n")
    cat("                    RECOMMENDED BETTING STRATEGY                        \n")
    cat("═══════════════════════════════════════════════════════════════════════\n\n")
    
    if(value_report$overall$win_rate > 0.55) {
      cat("Bet Size: 2-3% of bankroll per play\n")
      cat("Min Edge: 5 points\n")
      cat("Focus on: ", value_report$best_scenarios$scenario[1], "\n")
    } else {
      cat("Bet Size: 1% of bankroll per play\n")
      cat("Min Edge: 7 points (be more selective)\n")
    }
    cat("\n")
  }
  
} else {
  cat("\n⚠️  No Vegas lines found at: ", vegas_file, "\n")
  cat("To enable value betting analysis:\n")
  cat("1. Create data/historical/vegas/ directory\n")
  cat("2. Add vegas_lines_2024.csv with columns: date, home, away, vegas_spread\n\n")
}

# ============================================================================
# MODEL OPTIMIZATION (OPTIONAL - COMMENT OUT IF SLOW)
# ============================================================================

run_optimization <- FALSE  # Set to TRUE to run w_def_pull optimization

if(run_optimization) {
  cat("\n═══════════════════════════════════════════════════════════════════════\n")
  cat("              OPTIMIZING w_def_pull PARAMETER                           \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  cat("Testing values: 0.30, 0.35, 0.40, 0.45, 0.50\n")
  cat("This will take ~5 minutes...\n\n")
  
  w_values <- c(0.30, 0.35, 0.40, 0.45, 0.50)
  w_results <- tibble()
  
  for(w in w_values) {
    cat("Testing w_def_pull =", w, "...")
    test_bt <- backtest_season(2024, w_def_pull = w)
    
    w_results <- bind_rows(w_results, tibble(
      w_def_pull = w,
      spread_mae = mean(test_bt$abs_spread_error),
      total_mae = mean(test_bt$abs_total_error),
      winner_pct = mean(test_bt$correct_winner) * 100
    ))
    
    cat(" MAE:", round(mean(test_bt$abs_spread_error), 2), "\n")
  }
  
  cat("\n═══════════════════════════════════════════════════════════════════════\n")
  cat("                    OPTIMIZATION RESULTS                                 \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  print(w_results %>% arrange(spread_mae))
  
  best_w <- w_results %>% arrange(spread_mae) %>% head(1)
  cat("\n✓ OPTIMAL w_def_pull:", best_w$w_def_pull, "\n")
  cat("  Spread MAE:", round(best_w$spread_mae, 2), "\n\n")
}

cat("═══════════════════════════════════════════════════════════════════════\n")
cat("                    BACKTEST COMPLETE                                   \n")
cat("═══════════════════════════════════════════════════════════════════════\n\n")