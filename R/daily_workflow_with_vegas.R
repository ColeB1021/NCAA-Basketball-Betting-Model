# R/daily_workflow_with_vegas.R
# Complete daily workflow: Generate projections → Fetch Vegas → Find value bets

rm(list = ls())
library(dplyr)
library(readr)

cat("\n")
cat("═══════════════════════════════════════════════════════════════════════\n")
cat("              DAILY BETTING WORKFLOW - CBB MODEL                        \n")
cat("═══════════════════════════════════════════════════════════════════════\n\n")

# ============================================================================
# CONFIGURATION
# ============================================================================

# Set your API key here (or load from environment variable)
ODDS_API_KEY <- Sys.getenv("ODDS_API_KEY")  # Set in your .Renviron file
# Or hardcode (not recommended for sharing code):
# ODDS_API_KEY <- "your_key_here"

if(ODDS_API_KEY == "" || is.na(ODDS_API_KEY)) {
  cat("⚠️  WARNING: No API key set!\n\n")
  cat("Option 1 (Recommended): Set environment variable\n")
  cat('  1. Edit ~/.Renviron file\n')
  cat('  2. Add line: ODDS_API_KEY=your_key_here\n')
  cat('  3. Restart R\n\n')
  cat("Option 2: Hardcode in this script (line 15)\n\n")
  USE_API <- FALSE
} else {
  USE_API <- TRUE
}

# ============================================================================
# STEP 1: GENERATE MODEL PROJECTIONS
# ============================================================================

cat("STEP 1: Generating model projections\n")
cat("─────────────────────────────────────────────────────────────────────\n")

source("R/workflow_integrated.R")
projections <- run_today()

cat("✓ Model projections generated\n")
cat("  File: outputs/projections.csv\n")
cat("  Games: ", nrow(projections), "\n\n")

# ============================================================================
# STEP 2: FETCH VEGAS LINES (IF API KEY SET)
# ============================================================================

if(USE_API) {
  cat("STEP 2: Fetching Vegas lines from The Odds API\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  
  source("outputs/scrape_vegas_lines_api_enhanced.R")
  
  vegas <- fetch_todays_lines(ODDS_API_KEY)
  
  if(!is.null(vegas) && nrow(vegas) > 0) {
    cat("✓ Vegas lines fetched and saved\n\n")
  } else {
    cat("❌ Failed to fetch Vegas lines\n\n")
    USE_API <- FALSE
  }
} else {
  cat("STEP 2: Skipping Vegas lines (no API key)\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  cat("Using manual Vegas lines if available...\n\n")
  
  # Try to use manual lines if they exist
  if(file.exists("outputs/vegas_lines_today.csv")) {
    vegas <- read_csv("outputs/vegas_lines_today.csv", show_col_types = FALSE)
    cat("✓ Using manual Vegas lines from: outputs/vegas_lines_today.csv\n\n")
  } else {
    vegas <- NULL
    cat("⚠️  No Vegas lines available\n")
    cat("To compare to Vegas:\n")
    cat("1. Get free API key: https://the-odds-api.com/\n")
    cat("2. Set ODDS_API_KEY environment variable\n")
    cat("   OR manually create outputs/vegas_lines_today.csv\n\n")
  }
}

# ============================================================================
# STEP 3: COMPARE TO VEGAS AND FIND VALUE
# ============================================================================

if(!is.null(vegas) && nrow(vegas) > 0) {
  cat("STEP 3: Finding value betting opportunities\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  
  source("outputs/vegas_lines_importer.R")
  
  value_bets <- compare_to_vegas_today(
    model_projections = "outputs/projections.csv",
    vegas_lines = "outputs/vegas_lines_today.csv"
  )
  
  if(!is.null(value_bets) && nrow(value_bets) > 0) {
    cat("\n✓ Value bets identified and saved\n")
    cat("  File: outputs/value_bets_", Sys.Date(), ".csv\n\n", sep = "")
    
    # Quick summary
    cat("═══════════════════════════════════════════════════════════════════════\n")
    cat("                      TODAY'S BETTING CARD                             \n")
    cat("═══════════════════════════════════════════════════════════════════════\n\n")
    
    strong <- sum(grepl("STRONG", value_bets$bet_recommendation))
    value <- nrow(value_bets) - strong
    
    cat("STRONG plays (7+ pts): ", strong, "\n")
    cat("VALUE plays (5-7 pts): ", value, "\n")
    cat("TOTAL plays today:     ", nrow(value_bets), "\n\n")
    
    # Save a summary
    summary <- value_bets %>%
      select(matchup, bet, edge, bet_recommendation) %>%
      arrange(desc(edge))
    
    write_csv(summary, paste0("outputs/betting_card_", Sys.Date(), ".csv"))
    
    cat("Betting card saved: outputs/betting_card_", Sys.Date(), ".csv\n\n", sep = "")
    
  } else {
    cat("\n⚠️  No value bets found today (no 5+ point disagreements)\n\n")
  }
} else {
  cat("STEP 3: Skipped (no Vegas lines available)\n")
  cat("─────────────────────────────────────────────────────────────────────\n\n")
}

# ============================================================================
# STEP 4: UPDATE TRACKING LOG
# ============================================================================

cat("STEP 4: Updating tracking logs\n")
cat("─────────────────────────────────────────────────────────────────────\n")

# Keep a running log of all projections
log_file <- "outputs/logs/projections_log.csv"
dir.create(dirname(log_file), recursive = TRUE, showWarnings = FALSE)

projections_with_date <- projections %>%
  mutate(projection_date = Sys.Date())

if(file.exists(log_file)) {
  existing_log <- read_csv(log_file, show_col_types = FALSE)
  # Don't duplicate today's projections
  existing_log <- existing_log %>% filter(projection_date != Sys.Date())
  updated_log <- bind_rows(existing_log, projections_with_date)
} else {
  updated_log <- projections_with_date
}

write_csv(updated_log, log_file)
cat("✓ Projections logged to: ", log_file, "\n\n")

# ============================================================================
# SUMMARY
# ============================================================================

cat("═══════════════════════════════════════════════════════════════════════\n")
cat("                        DAILY WORKFLOW COMPLETE                         \n")
cat("═══════════════════════════════════════════════════════════════════════\n\n")

cat("Generated files:\n")
cat("  • outputs/projections.csv           - Today's model projections\n")
if(!is.null(vegas)) {
  cat("  • outputs/vegas_lines_today.csv     - Today's Vegas lines\n")
  if(!is.null(value_bets) && nrow(value_bets) > 0) {
    cat("  • outputs/betting_card_", Sys.Date(), ".csv - Today's value bets\n", sep = "")
  }
}
cat("  • outputs/logs/projections_log.csv  - Running log of all projections\n\n")

if(!USE_API) {
  cat("═══════════════════════════════════════════════════════════════════════\n")
  cat("                           NEXT STEPS                                  \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  cat("To enable automatic Vegas line fetching:\n")
  cat("1. Sign up for free API key: https://the-odds-api.com/\n")
  cat("2. Set environment variable: ODDS_API_KEY=your_key\n")
  cat("3. Re-run this script\n\n")
}

cat("═══════════════════════════════════════════════════════════════════════\n\n")