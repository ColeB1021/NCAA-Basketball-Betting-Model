# R/generate_projections_with_vegas.R
# Enhanced projections that include Vegas lines and edge calculations

library(dplyr)
library(readr)

# ============================================================================
# GENERATE PROJECTIONS WITH VEGAS INTEGRATION
# ============================================================================

generate_projections_with_vegas <- function(api_key = Sys.getenv("ODDS_API_KEY")) {
  
  cat("\n═══════════════════════════════════════════════════════════════════════\n")
  cat("           GENERATING PROJECTIONS WITH VEGAS INTEGRATION               \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  
  # ============================================================================
  # STEP 1: Generate Model Projections
  # ============================================================================
  
  cat("STEP 1: Generating model projections\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  
  if(file.exists("R/daily_routine.R")) {
    source("R/daily_routine.R")
  } else if(file.exists("R/workflow_integrated.R")) {
    source("R/workflow_integrated.R")
  } else {
    stop("Could not find daily_routine.R or workflow_integrated.R")
  }
  
  model_proj <- run_today()
  cat("✓ Model projections generated:", nrow(model_proj), "games\n\n")
  
  # ============================================================================
  # STEP 2: Fetch Vegas Lines
  # ============================================================================
  
  cat("STEP 2: Fetching Vegas lines\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  
  source("R/scrape_vegas_lines_api.R")
  
  if(api_key == "" || is.na(api_key)) {
    cat("⚠️  No API key - checking for manual Vegas lines...\n")
    
    if(file.exists("outputs/vegas_lines_today.csv")) {
      vegas <- read_csv("outputs/vegas_lines_today.csv", show_col_types = FALSE)
      cat("✓ Using manual Vegas lines\n\n")
    } else {
      cat("❌ No Vegas lines available\n")
      cat("Saving projections without Vegas data...\n\n")
      write_csv(model_proj, "outputs/projections.csv")
      return(model_proj)
    }
  } else {
    vegas_raw <- scrape_odds_api(api_key)
    
    if(is.null(vegas_raw) || nrow(vegas_raw) == 0) {
      cat("❌ Failed to fetch Vegas lines\n")
      cat("Saving projections without Vegas data...\n\n")
      write_csv(model_proj, "outputs/projections.csv")
      return(model_proj)
    }
    
    # Map team names and format for merging
    vegas <- vegas_raw %>%
      select(home = home_team, away = away_team, 
             vegas_spread = spread_home, vegas_total = total) %>%
      mutate(
        # Apply any team name mappings needed
        home = case_when(
          home == "Arizona State" ~ "Arizona St.",
          home == "Southern California" ~ "USC",
          home == "Texas Christian" ~ "TCU",
          home == "Central Florida" ~ "UCF",
          home == "Miami FL" ~ "Miami",
          home == "UConn" ~ "Connecticut",
          home == "St. John's" ~ "St. John's",
          TRUE ~ home
        ),
        away = case_when(
          away == "Arizona State" ~ "Arizona St.",
          away == "Southern California" ~ "USC",
          away == "Texas Christian" ~ "TCU",
          away == "Central Florida" ~ "UCF",
          away == "Miami FL" ~ "Miami",
          away == "UConn" ~ "Connecticut",
          away == "St. John's" ~ "St. John's",
          TRUE ~ away
        )
      )
    
    cat("✓ Vegas lines fetched and mapped\n\n")
  }
  
  # ============================================================================
  # STEP 3: Merge and Calculate Edges
  # ============================================================================
  
  cat("STEP 3: Merging projections with Vegas and calculating edges\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  
  enhanced_proj <- model_proj %>%
    left_join(vegas, by = c("home", "away")) %>%
    mutate(
      # Spread edge (positive = model likes home more than Vegas does)
      spread_edge = if_else(!is.na(vegas_spread), spread - vegas_spread, NA_real_),
      spread_edge_abs = abs(spread_edge),
      
      # Total edge (positive = model projects higher than Vegas)
      total_edge = if_else(!is.na(vegas_total), total - vegas_total, NA_real_),
      total_edge_abs = abs(total_edge),
      
      # Team total edges
      home_team_total = home_score,
      away_team_total = away_score,
      
      # Calculate implied Vegas team totals (if we have spread and total)
      vegas_home_team_total = if_else(
        !is.na(vegas_spread) & !is.na(vegas_total),
        (vegas_total - vegas_spread) / 2,
        NA_real_
      ),
      vegas_away_team_total = if_else(
        !is.na(vegas_spread) & !is.na(vegas_total),
        (vegas_total + vegas_spread) / 2,
        NA_real_
      ),
      
      # Team total edges
      home_team_total_edge = if_else(
        !is.na(vegas_home_team_total),
        home_team_total - vegas_home_team_total,
        NA_real_
      ),
      away_team_total_edge = if_else(
        !is.na(vegas_away_team_total),
        away_team_total - vegas_away_team_total,
        NA_real_
      ),
      
      # Value flags (5+ point disagreement)
      spread_value = case_when(
        is.na(spread_edge_abs) ~ "NO VEGAS LINE",
        spread_edge_abs >= 10 ~ "STRONG VALUE",
        spread_edge_abs >= 7 ~ "VALUE",
        spread_edge_abs >= 5 ~ "LEAN",
        TRUE ~ "PASS"
      ),
      
      total_value = case_when(
        is.na(total_edge_abs) ~ "NO VEGAS LINE",
        total_edge_abs >= 10 ~ "STRONG VALUE",
        total_edge_abs >= 7 ~ "VALUE",
        total_edge_abs >= 5 ~ "LEAN",
        TRUE ~ "PASS"
      ),
      
      # Betting recommendations
      spread_bet = case_when(
        spread_value == "NO VEGAS LINE" ~ "NO LINE",
        spread_value == "PASS" ~ "PASS",
        spread_edge < 0 ~ paste0(away, " +", abs(vegas_spread)),  # Model likes away
        spread_edge > 0 ~ paste0(home, " ", vegas_spread),         # Model likes home
        TRUE ~ "PASS"
      ),
      
      total_bet = case_when(
        total_value == "NO VEGAS LINE" ~ "NO LINE",
        total_value == "PASS" ~ "PASS",
        total_edge > 0 ~ paste0("OVER ", vegas_total),
        total_edge < 0 ~ paste0("UNDER ", vegas_total),
        TRUE ~ "PASS"
      )
    ) %>%
    # Reorder columns for readability
    select(
      # Game info
      game_id, date, home, away, is_neutral,
      
      # Model projections
      home_score, away_score, tempo, spread, total,
      home_win_prob, away_win_prob, em_weight,
      
      # Vegas lines
      vegas_spread, vegas_total,
      
      # Spread analysis
      spread_edge, spread_edge_abs, spread_value, spread_bet,
      
      # Total analysis  
      total_edge, total_edge_abs, total_value, total_bet,
      
      # Team totals
      home_team_total, vegas_home_team_total, home_team_total_edge,
      away_team_total, vegas_away_team_total, away_team_total_edge
    )
  
  # Summary
  games_with_vegas <- sum(!is.na(enhanced_proj$vegas_spread))
  spread_value_bets <- sum(enhanced_proj$spread_value %in% c("LEAN", "VALUE", "STRONG VALUE"))
  total_value_bets <- sum(enhanced_proj$total_value %in% c("LEAN", "VALUE", "STRONG VALUE"))
  
  cat("✓ Merge complete\n")
  cat("  Total games:", nrow(enhanced_proj), "\n")
  cat("  Games with Vegas lines:", games_with_vegas, "\n")
  cat("  Spread value opportunities:", spread_value_bets, "\n")
  cat("  Total value opportunities:", total_value_bets, "\n\n")
  
  # ============================================================================
  # STEP 4: Save Files
  # ============================================================================
  
  cat("STEP 4: Saving files\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  
  # Full enhanced projections
  write_csv(enhanced_proj, "outputs/projections_with_vegas.csv")
  cat("✓ Full projections: outputs/projections_with_vegas.csv\n")
  
  # Also save standard projections (backwards compatibility)
  standard_proj <- enhanced_proj %>%
    select(game_id, date, home, away, is_neutral, home_score, away_score,
           tempo, em_weight, spread, total, home_win_prob, away_win_prob)
  write_csv(standard_proj, "outputs/projections.csv")
  cat("✓ Standard projections: outputs/projections.csv\n")
  
  # Value bets only
  value_plays <- enhanced_proj %>%
    filter(spread_value %in% c("LEAN", "VALUE", "STRONG VALUE") |
             total_value %in% c("LEAN", "VALUE", "STRONG VALUE")) %>%
    select(date, home, away, 
           # Spread info
           spread, vegas_spread, spread_edge, spread_value, spread_bet,
           # Total info
           total, vegas_total, total_edge, total_value, total_bet,
           # Team totals
           home_team_total, vegas_home_team_total, home_team_total_edge,
           away_team_total, vegas_away_team_total, away_team_total_edge)
  
  if(nrow(value_plays) > 0) {
    write_csv(value_plays, paste0("outputs/value_plays_", Sys.Date(), ".csv"))
    cat("✓ Value plays: outputs/value_plays_", Sys.Date(), ".csv\n\n", sep = "")
  } else {
    cat("  No value plays today\n\n")
  }
  
  # ============================================================================
  # STEP 5: Display Value Plays
  # ============================================================================
  
  if(nrow(value_plays) > 0) {
    cat("═══════════════════════════════════════════════════════════════════════\n")
    cat("                     TODAY'S VALUE PLAYS                               \n")
    cat("═══════════════════════════════════════════════════════════════════════\n\n")
    
    for(i in 1:nrow(value_plays)) {
      game <- value_plays[i,]
      cat(i, ". ", game$away, " @ ", game$home, "\n", sep = "")
      
      # Show spread value if exists
      if(game$spread_value != "PASS" && game$spread_value != "NO VEGAS LINE") {
        cat("   SPREAD: ", game$spread_bet, 
            " (Model: ", round(game$spread, 1), 
            " | Vegas: ", round(game$vegas_spread, 1),
            " | Edge: ", round(game$spread_edge, 1), ")\n", sep = "")
        cat("   Rating: ", game$spread_value, "\n", sep = "")
      }
      
      # Show total value if exists
      if(game$total_value != "PASS" && game$total_value != "NO VEGAS LINE") {
        cat("   TOTAL: ", game$total_bet,
            " (Model: ", round(game$total, 1),
            " | Vegas: ", round(game$vegas_total, 1),
            " | Edge: ", round(game$total_edge, 1), ")\n", sep = "")
        cat("   Rating: ", game$total_value, "\n", sep = "")
      }
      
      # Show team total edges if significant
      if(!is.na(game$home_team_total_edge) && abs(game$home_team_total_edge) >= 3) {
        cat("   ", game$home, " team total: Model ", round(game$home_team_total, 1),
            " vs Vegas ~", round(game$vegas_home_team_total, 1),
            " (", ifelse(game$home_team_total_edge > 0, "+", ""),
            round(game$home_team_total_edge, 1), ")\n", sep = "")
      }
      
      if(!is.na(game$away_team_total_edge) && abs(game$away_team_total_edge) >= 3) {
        cat("   ", game$away, " team total: Model ", round(game$away_team_total, 1),
            " vs Vegas ~", round(game$vegas_away_team_total, 1),
            " (", ifelse(game$away_team_total_edge > 0, "+", ""),
            round(game$away_team_total_edge, 1), ")\n", sep = "")
      }
      
      cat("\n")
    }
    
    cat("═══════════════════════════════════════════════════════════════════════\n\n")
  }
  
  # Return enhanced projections
  return(enhanced_proj)
}

# ============================================================================
# QUICK START
# ============================================================================

cat("\n═══════════════════════════════════════════════════════════════════════\n")
cat("         ENHANCED PROJECTIONS WITH VEGAS - READY TO USE                \n")
cat("═══════════════════════════════════════════════════════════════════════\n\n")

cat("USAGE:\n")
cat("  projections <- generate_projections_with_vegas()\n\n")

cat("This will:\n")
cat("  1. Generate your model projections\n")
cat("  2. Fetch Vegas lines (spread + total)\n")
cat("  3. Calculate all edges (spread, total, team totals)\n")
cat("  4. Flag value opportunities\n")
cat("  5. Save multiple files:\n")
cat("     • projections_with_vegas.csv (full data)\n")
cat("     • projections.csv (standard format)\n")
cat("     • value_plays_YYYY-MM-DD.csv (today's bets)\n\n")

cat("═══════════════════════════════════════════════════════════════════════\n\n")