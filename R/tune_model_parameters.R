# R/tune_model_parameters.R
# Fine-tune model parameters based on historical performance

library(dplyr)
library(readr)

tune_model_parameters <- function() {
  
  cat("\n")
  cat(rep("=", 80), "\n", sep = "")
  cat("MODEL PARAMETER TUNING GUIDE\n")
  cat(rep("=", 80), "\n\n", sep = "")
  
  log_path <- "outputs/daily_performance_log.csv"
  
  if(!file.exists(log_path)) {
    cat("❌ Need performance log to tune parameters.\n")
    return(invisible(NULL))
  }
  
  log <- read_csv(log_path, show_col_types = FALSE) %>%
    filter(!is.na(total_error), !is.na(spread_error))
  
  if(nrow(log) < 50) {
    cat("⚠️  Need at least 50 games. Currently:", nrow(log), "\n")
    return(invisible(NULL))
  }
  
  # Analyze current issues
  total_bias <- mean(log$total_error, na.rm = TRUE)
  spread_bias <- mean(log$spread_error, na.rm = TRUE)
  total_mae <- mean(abs(log$total_error), na.rm = TRUE)
  spread_mae <- mean(abs(log$spread_error), na.rm = TRUE)
  
  cat("CURRENT PARAMETERS IN cbb_model.R:\n")
  cat(rep("-", 80), "\n", sep = "")
  cat("hca_base:    4.0 points (home court advantage)\n")
  cat("w_def_pull:  0.35 (defensive weight in matchups)\n")
  cat("Tempo adj:   1.0 (no reduction currently)\n\n")
  
  cat("CURRENT PERFORMANCE:\n")
  cat(rep("-", 80), "\n", sep = "")
  cat("Total Bias:  ", round(total_bias, 1), " pts\n")
  cat("Spread Bias: ", round(spread_bias, 1), " pts\n")
  cat("Total MAE:   ", round(total_mae, 1), " pts\n")
  cat("Spread MAE:  ", round(spread_mae, 1), " pts\n\n")
  
  # Parameter recommendations
  cat(rep("=", 80), "\n", sep = "")
  cat("PARAMETER TUNING RECOMMENDATIONS:\n")
  cat(rep("=", 80), "\n\n", sep = "")
  
  # 1. TEMPO ADJUSTMENT
  cat("1. TEMPO MULTIPLIER\n")
  cat(rep("-", 40), "\n", sep = "")
  cat("Current: base_tempo * 1.0\n")
  
  if(total_bias < -25) {
    cat("Recommendation: base_tempo * 0.88 (12% reduction)\n")
    cat("Reason: Projecting totals ~", round(-total_bias, 0), " points too HIGH\n")
  } else if(total_bias < -15) {
    cat("Recommendation: base_tempo * 0.90 (10% reduction)\n")
    cat("Reason: Projecting totals ~", round(-total_bias, 0), " points too HIGH\n")
  } else if(total_bias < -5) {
    cat("Recommendation: base_tempo * 0.95 (5% reduction)\n")
    cat("Reason: Slight over-projection\n")
  } else if(total_bias > 15) {
    cat("Recommendation: base_tempo * 1.08 (8% increase)\n")
    cat("Reason: Projecting totals ~", round(total_bias, 0), " points too LOW\n")
  } else {
    cat("Recommendation: Keep at 1.0 (tempo is good)\n")
  }
  cat("\n")
  
  # 2. HOME COURT ADVANTAGE
  cat("2. HOME COURT ADVANTAGE (hca_base)\n")
  cat(rep("-", 40), "\n", sep = "")
  cat("Current: 4.0 points\n")
  
  # Analyze home vs road performance
  if("actual_home" %in% names(log) && "actual_away" %in% names(log)) {
    home_bias <- log %>%
      filter(!is.na(actual_home), !is.na(actual_away)) %>%
      mutate(home_margin = actual_home - actual_away,
             proj_margin = proj_home - proj_away) %>%
      summarise(bias = mean(proj_margin - home_margin, na.rm = TRUE)) %>%
      pull(bias)
    
    if(abs(home_bias) > 2) {
      new_hca <- 4.0 - home_bias
      cat("Recommendation: ", round(new_hca, 1), " points\n", sep = "")
      if(home_bias > 0) {
        cat("Reason: Home teams underperforming by ~", round(home_bias, 1), " pts\n")
      } else {
        cat("Reason: Home teams overperforming by ~", round(-home_bias, 1), " pts\n")
      }
    } else {
      cat("Recommendation: Keep at 4.0 (HCA is good)\n")
    }
  } else {
    cat("Recommendation: Keep at 4.0 (standard for college basketball)\n")
    cat("Note: 3.5-4.5 is typical range\n")
  }
  cat("\n")
  
  # 3. DEFENSIVE WEIGHT
  cat("3. DEFENSIVE WEIGHT (w_def_pull)\n")
  cat(rep("-", 40), "\n", sep = "")
  cat("Current: 0.35 (35% defensive adjustment)\n")
  
  if(spread_mae > 17) {
    cat("Recommendation: 0.40 (increase to 40%)\n")
    cat("Reason: High spread MAE suggests not enough defensive adjustment\n")
  } else if(spread_mae > 15) {
    cat("Recommendation: 0.38 (slight increase)\n")
    cat("Reason: Moderate spread MAE\n")
  } else if(spread_mae < 12) {
    cat("Recommendation: 0.32 (slight decrease)\n")
    cat("Reason: Very accurate spreads, may be over-adjusting\n")
  } else {
    cat("Recommendation: Keep at 0.35 (good balance)\n")
  }
  cat("\n")
  
  # 4. EFFICIENCY REGRESSION
  cat("4. EFFICIENCY REGRESSION TO MEAN\n")
  cat(rep("-", 40), "\n", sep = "")
  cat("Current: Not implemented\n")
  cat("Recommendation: Add 10% regression for mismatches\n")
  cat("Code: home_eff <- home_eff * 0.90 + 100 * 0.10\n")
  cat("Reason: Prevents over-confident predictions in blowouts\n\n")
  
  # Show example code
  cat(rep("=", 80), "\n", sep = "")
  cat("IMPLEMENTATION CODE:\n")
  cat(rep("=", 80), "\n\n", sep = "")
  
  cat("In R/cbb_model.R, find the project_game function and update:\n\n")
  
  cat("# Current code:\n")
  cat("base_tempo <- (home_tempo + away_tempo) / 2\n")
  cat("proj_tempo <- base_tempo\n\n")
  
  cat("# Updated code:\n")
  tempo_mult <- if(total_bias < -25) 0.88 else if(total_bias < -15) 0.90 else if(total_bias < -5) 0.95 else 1.0
  cat("base_tempo <- (home_tempo + away_tempo) / 2\n")
  cat("proj_tempo <- base_tempo * ", tempo_mult, "  # CALIBRATION\n\n", sep = "")
  
  cat("# For efficiency regression (after calculating home_eff, away_eff):\n")
  cat("home_eff <- home_eff * 0.90 + 100 * 0.10  # 10% regression to mean\n")
  cat("away_eff <- away_eff * 0.90 + 100 * 0.10\n\n")
  
  cat(rep("=", 80), "\n", sep = "")
  cat("TESTING:\n")
  cat(rep("=", 80), "\n\n", sep = "")
  
  cat("After making changes:\n")
  cat("1. source('R/cbb_model.R')\n")
  cat("2. source('R/daily_routine.R')\n")
  cat("3. Compare new projections to Vegas lines\n")
  cat("4. Track for 7 days\n")
  cat("5. Run test_model_improvements() to see if MAE decreased\n\n")
  
  invisible(log)
}

# Run it
# tune_model_parameters()