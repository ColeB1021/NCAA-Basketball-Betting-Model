# R/run_daily_analysis.R
# Master script - runs complete daily analysis with Vegas integration

rm(list = ls())

cat("\n")
cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
cat("║                                                                       ║\n")
cat("║                    CBB MODEL - DAILY ANALYSIS                         ║\n")
cat("║                                                                       ║\n")
cat("╚═══════════════════════════════════════════════════════════════════════╝\n")

# ============================================================================
# STEP 1: Generate Projections with Vegas Integration
# ============================================================================

source("R/generate_projections_with_vegas.R")
projections <- generate_projections_with_vegas()

# ============================================================================
# STEP 2: Display Betting Dashboard
# ============================================================================

source("R/display_betting_dashboard.R")
display_betting_dashboard()

# ============================================================================
# DONE
# ============================================================================

cat("\n")
cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
cat("║                       DAILY ANALYSIS COMPLETE                         ║\n")
cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")

cat("FILES GENERATED:\n")
cat("─────────────────────────────────────────────────────────────────────\n")
cat("1. outputs/projections.csv              (Standard format)\n")
cat("2. outputs/projections_with_vegas.csv   (Full data with edges)\n")
cat("3. outputs/value_plays_", Sys.Date(), ".csv  (Today's opportunities)\n\n", sep = "")

cat("NEXT STEPS:\n")
cat("─────────────────────────────────────────────────────────────────────\n")
cat("• Review value plays in the dashboard above\n")
cat("• Check outputs/value_plays_", Sys.Date(), ".csv for full details\n", sep = "")
cat("• Track your plays in a betting log\n")
cat("• After 30+ days, run backtest to validate edge\n\n")

cat("═══════════════════════════════════════════════════════════════════════\n\n")

cat("💡 TIP: Run this script every morning for:\n")
cat("   • Fresh projections\n")
cat("   • Live Vegas lines\n")
cat("   • Value betting opportunities\n\n")