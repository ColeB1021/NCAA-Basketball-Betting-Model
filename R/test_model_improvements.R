# R/test_model_improvements.R
# Compare original model vs calibrated model

library(dplyr)
library(readr)

test_model_improvements <- function() {
  
  cat("\n")
  cat(rep("=", 80), "\n", sep = "")
  cat("MODEL IMPROVEMENT COMPARISON\n")
  cat(rep("=", 80), "\n\n", sep = "")
  
  # Load historical performance data
  log_path <- "outputs/daily_performance_log.csv"
  
  if(!file.exists(log_path)) {
    cat("❌ No performance log found. Run tracking for a few days first.\n")
    return(invisible(NULL))
  }
  
  log <- read_csv(log_path, show_col_types = FALSE) %>%
    filter(!is.na(total_error), !is.na(spread_error))
  
  if(nrow(log) < 50) {
    cat("⚠️  Only", nrow(log), "games tracked. Need 50+ for reliable analysis.\n\n")
  }
  
  # Current model performance
  cat("CURRENT MODEL PERFORMANCE (", nrow(log), " games):\n", sep = "")
  cat(rep("-", 80), "\n", sep = "")
  cat("Total MAE:        ", round(mean(abs(log$total_error), na.rm = TRUE), 2), "\n")
  cat("Spread MAE:       ", round(mean(abs(log$spread_error), na.rm = TRUE), 2), "\n")
  cat("Total Bias:       ", round(mean(log$total_error, na.rm = TRUE), 2), "\n")
  cat("Spread Bias:      ", round(mean(log$spread_error, na.rm = TRUE), 2), "\n")
  cat("Winner Accuracy:  ", round(mean(log$correct_winner, na.rm = TRUE) * 100, 1), "%\n")
  cat("Side Accuracy:    ", round(mean(log$correct_side, na.rm = TRUE) * 100, 1), "%\n\n")
  
  # Calculate what calibration would fix
  total_bias <- mean(log$total_error, na.rm = TRUE)
  spread_bias <- mean(log$spread_error, na.rm = TRUE)
  
  cat("CALIBRATION ADJUSTMENTS:\n")
  cat(rep("-", 80), "\n", sep = "")
  cat("Total adjustment: ", round(-total_bias, 1), " points\n")
  cat("Spread adjustment:", round(-spread_bias, 1), " points\n\n")
  
  # Estimate improvements
  cat("EXPECTED IMPROVEMENTS WITH CALIBRATED MODEL:\n")
  cat(rep("-", 80), "\n", sep = "")
  
  # Simulate what would happen with calibration
  log_calibrated <- log %>%
    mutate(
      # Apply opposite of bias
      total_error_calibrated = total_error + total_bias,
      spread_error_calibrated = spread_error + spread_bias,
      abs_total_error_calibrated = abs(total_error_calibrated),
      abs_spread_error_calibrated = abs(spread_error_calibrated)
    )
  
  new_total_mae <- mean(log_calibrated$abs_total_error_calibrated, na.rm = TRUE)
  new_spread_mae <- mean(log_calibrated$abs_spread_error_calibrated, na.rm = TRUE)
  new_total_bias <- mean(log_calibrated$total_error_calibrated, na.rm = TRUE)
  new_spread_bias <- mean(log_calibrated$spread_error_calibrated, na.rm = TRUE)
  
  cat("Total MAE:        ", round(new_total_mae, 2), 
      " (", round(new_total_mae - mean(abs(log$total_error), na.rm = TRUE), 1), ")\n")
  cat("Spread MAE:       ", round(new_spread_mae, 2),
      " (", round(new_spread_mae - mean(abs(log$spread_error), na.rm = TRUE), 1), ")\n")
  cat("Total Bias:       ", round(new_total_bias, 2), " (near zero is ideal)\n")
  cat("Spread Bias:      ", round(new_spread_bias, 2), " (near zero is ideal)\n\n")
  
  # Show improvement percentages
  total_mae_improvement <- (1 - new_total_mae / mean(abs(log$total_error), na.rm = TRUE)) * 100
  spread_mae_improvement <- (1 - new_spread_mae / mean(abs(log$spread_error), na.rm = TRUE)) * 100
  
  cat("IMPROVEMENT:\n")
  cat(rep("-", 80), "\n", sep = "")
  cat("Total MAE:  ", round(total_mae_improvement, 1), "% better\n")
  cat("Spread MAE: ", round(spread_mae_improvement, 1), "% better\n\n")
  
  # Show by game type
  cat("BREAKDOWN BY GAME TYPE:\n")
  cat(rep("-", 80), "\n", sep = "")
  
  # Close games (spread < 10)
  close_games <- log %>% filter(abs(proj_spread) < 10)
  if(nrow(close_games) > 10) {
    cat("\nClose Games (spread < 10 pts, n=", nrow(close_games), "):\n", sep = "")
    cat("  Total MAE:  ", round(mean(abs(close_games$total_error), na.rm = TRUE), 1), "\n")
    cat("  Spread MAE: ", round(mean(abs(close_games$spread_error), na.rm = TRUE), 1), "\n")
  }
  
  # Blowouts (spread >= 15)
  blowouts <- log %>% filter(abs(proj_spread) >= 15)
  if(nrow(blowouts) > 10) {
    cat("\nBlowouts (spread >= 15 pts, n=", nrow(blowouts), "):\n", sep = "")
    cat("  Total MAE:  ", round(mean(abs(blowouts$total_error), na.rm = TRUE), 1), "\n")
    cat("  Spread MAE: ", round(mean(abs(blowouts$spread_error), na.rm = TRUE), 1), "\n")
  }
  
  # Recommendations
  cat("\n")
  cat(rep("=", 80), "\n", sep = "")
  cat("RECOMMENDATIONS:\n")
  cat(rep("=", 80), "\n\n", sep = "")
  
  if(abs(total_bias) > 15) {
    cat("🔴 HIGH TOTAL BIAS (", round(total_bias, 1), " pts)\n", sep = "")
    cat("   → Use calibrated model (reduces tempo by 10%)\n")
    cat("   → Expected to fix ~50% of the bias\n\n")
  } else if(abs(total_bias) > 5) {
    cat("🟡 MODERATE TOTAL BIAS (", round(total_bias, 1), " pts)\n", sep = "")
    cat("   → Consider calibrated model\n\n")
  } else {
    cat("🟢 TOTAL BIAS OK (", round(total_bias, 1), " pts)\n\n", sep = "")
  }
  
  if(abs(spread_bias) > 2) {
    cat("🟡 SPREAD BIAS PRESENT (", round(spread_bias, 1), " pts)\n", sep = "")
    cat("   → May favor home/road teams systematically\n")
    cat("   → Check home court advantage setting\n\n")
  } else {
    cat("🟢 SPREAD BIAS OK (", round(spread_bias, 1), " pts)\n\n", sep = "")
  }
  
  current_mae <- mean(abs(log$spread_error), na.rm = TRUE)
  if(current_mae > 16) {
    cat("🔴 HIGH SPREAD MAE (", round(current_mae, 1), " pts)\n", sep = "")
    cat("   → Model has high variance\n")
    cat("   → Consider increasing defensive weight (w_def_pull)\n\n")
  } else if(current_mae > 13) {
    cat("🟡 MODERATE SPREAD MAE (", round(current_mae, 1), " pts)\n", sep = "")
    cat("   → Within normal range for college basketball\n\n")
  } else {
    cat("🟢 EXCELLENT SPREAD MAE (", round(current_mae, 1), " pts)\n\n", sep = "")
  }
  
  # Next steps
  cat("NEXT STEPS:\n")
  cat(rep("-", 80), "\n", sep = "")
  cat("1. Replace R/cbb_model.R with cbb_model_CALIBRATED.R\n")
  cat("2. Run daily routine to generate new projections\n")
  cat("3. Track for 7-14 days to measure improvement\n")
  cat("4. Re-run this script to see if MAE decreased\n\n")
  
  invisible(log)
}

# Run it
# test_model_improvements()