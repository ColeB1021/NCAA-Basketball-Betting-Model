# ============================================================================
# DAILY CBB MODEL ROUTINE
# R/daily_routine.R
# Run this script every morning to update your model and track performance
# ============================================================================

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════════╗\n")
cat("║                   DAILY CBB MODEL ROUTINE                                ║\n")
cat("║                  ", format(Sys.Date(), "%A, %B %d, %Y"), "                        ║\n")
cat("╚══════════════════════════════════════════════════════════════════════════╝\n")
cat("\n")

# ----------------------------------------------------------------------------
# STEP 1: Update KenPom Data (Do this FIRST, once per day)
# ----------------------------------------------------------------------------

cat("STEP 1: Update KenPom Data\n")
cat("──────────────────────────────────────────────────────────\n")
cat("1. Go to kenpom.com\n")
cat("2. Select ALL the ratings table (Cmd+A or Ctrl+A)\n")
cat("3. Copy (Cmd+C or Ctrl+C)\n")
cat("4. Come back here and run:\n\n")

cat("   source('R/kp_ingest_clipboard.R')\n")
cat("   kp_ingest_clipboard_fixed()\n\n")

readline(prompt = "Press [Enter] after you've updated KenPom data...")

# Run the KenPom import
source("R/kp_ingest_clipboard.R")
kp_ingest_clipboard_fixed()

cat("\n✓ KenPom data updated!\n\n")

# ----------------------------------------------------------------------------
# STEP 2: Run Daily Workflow (Automated)
# ----------------------------------------------------------------------------

cat("STEP 2: Run Daily Workflow\n")
cat("──────────────────────────────────────────────────────────\n")
cat("Running automated workflow...\n\n")

# Load and run the daily tracker
source("R/daily_tracker.R")
run_daily_with_tracking()

cat("\n✓ Daily workflow complete!\n\n")

# ----------------------------------------------------------------------------
# STEP 3: Fetch Vegas Lines and Calculate Edges
# ----------------------------------------------------------------------------

cat("STEP 3: Fetch Vegas Lines and Calculate Edges\n")
cat("──────────────────────────────────────────────────────────\n")

# Load necessary libraries
library(dplyr)
library(readr)

# Load projections
if(!file.exists("outputs/projections.csv")) {
  cat("❌ No projections found. Something went wrong.\n")
} else {
  model_proj <- read_csv("outputs/projections.csv", show_col_types = FALSE)
  cat("✓ Loaded projections:", nrow(model_proj), "games\n\n")
  
  # Fetch Vegas lines from ESPN
  cat("Fetching Vegas lines from ESPN (free)...\n")
  source("R/scrape_espn_comprehensive.R")
  vegas_raw <- scrape_espn_comprehensive()
  
  if(!is.null(vegas_raw) && nrow(vegas_raw) > 0) {
    
    # Clean team names function
    # Load comprehensive ESPN to KenPom name mapping
    source("R/espn_to_kenpom_names.R")
    
    # Clean Vegas team names using comprehensive mapping
    vegas <- vegas_raw %>%
      select(home, away, vegas_spread, vegas_total) %>%
      mutate(
        home = espn_to_kenpom(home),
        away = espn_to_kenpom(away)
      )
    
    cat("\n✓ Cleaned", nrow(vegas), "Vegas lines\n")
    
    # Merge with projections - try normal match first
    enhanced <- model_proj %>%
      left_join(vegas, by = c("home", "away"))
    
    initial_matches <- sum(!is.na(enhanced$vegas_spread))
    cat("  Initial matches:", initial_matches, "\n")
    
    # For games that didn't match, try swapped home/away (neutral sites)
    # Create a swapped version of Vegas lines
    vegas_swapped <- vegas %>%
      rename(home_swap = away, away_swap = home) %>%
      mutate(vegas_spread = -vegas_spread) %>%  # Flip spread sign when swapping
      rename(home = home_swap, away = away_swap)
    
    # Find unmatched games and try to match them with swapped teams
    unmatched_ids <- which(is.na(enhanced$vegas_spread))
    
    if(length(unmatched_ids) > 0) {
      cat("  Trying swap for", length(unmatched_ids), "unmatched games...\n")
      
      # Get the unmatched games
      unmatched <- enhanced[unmatched_ids, ]
      
      # Try matching with swapped Vegas lines
      matched_swapped <- unmatched %>%
        select(-vegas_spread, -vegas_total) %>%
        left_join(vegas_swapped, by = c("home", "away"))
      
      # Update the enhanced dataframe with swapped matches
      enhanced$vegas_spread[unmatched_ids] <- matched_swapped$vegas_spread
      enhanced$vegas_total[unmatched_ids] <- matched_swapped$vegas_total
      
      swap_matches <- sum(!is.na(matched_swapped$vegas_spread))
      cat("  Matched", swap_matches, "additional games via swap\n")
    }
    
    cat("\n")
    
    # Calculate edges
    enhanced <- enhanced %>%
      mutate(
        # Convert model spread to Vegas convention
        model_spread_vegas = -spread,
        
        # Spread edge
        spread_edge = if_else(!is.na(vegas_spread), model_spread_vegas - vegas_spread, NA_real_),
        spread_edge_abs = abs(spread_edge),
        
        spread_value = case_when(
          is.na(spread_edge) ~ "NO LINE",
          spread_edge_abs >= 10 ~ "STRONG",
          spread_edge_abs >= 7 ~ "VALUE", 
          spread_edge_abs >= 5 ~ "LEAN",
          TRUE ~ "PASS"
        ),
        
        spread_bet = case_when(
          spread_value %in% c("NO LINE", "PASS") ~ "PASS",
          spread_edge > 0 & vegas_spread < 0 ~ paste0(away, " +", abs(vegas_spread)),
          spread_edge > 0 & vegas_spread > 0 ~ paste0(home, " +", abs(vegas_spread)),
          spread_edge < 0 & vegas_spread < 0 ~ paste0(home, " ", vegas_spread),
          spread_edge < 0 & vegas_spread > 0 ~ paste0(away, " ", vegas_spread),
          TRUE ~ "PASS"
        ),
        
        # Total edge
        total_edge = if_else(!is.na(vegas_total), total - vegas_total, NA_real_),
        total_edge_abs = abs(total_edge),
        
        total_value = case_when(
          is.na(total_edge) ~ "NO LINE",
          total_edge_abs >= 10 ~ "STRONG",
          total_edge_abs >= 7 ~ "VALUE",
          total_edge_abs >= 5 ~ "LEAN",
          TRUE ~ "PASS"
        ),
        
        total_bet = case_when(
          total_value %in% c("NO LINE", "PASS") ~ "PASS",
          total_edge > 0 ~ paste0("OVER ", vegas_total),
          total_edge < 0 ~ paste0("UNDER ", vegas_total),
          TRUE ~ "PASS"
        ),
        
        # Team totals
        home_team_total = home_score,
        away_team_total = away_score,
        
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
        
        home_team_total_edge = home_team_total - vegas_home_team_total,
        away_team_total_edge = away_team_total - vegas_away_team_total
      )
    
    # Save enhanced projections
    write_csv(enhanced, "outputs/projections_with_vegas.csv")
    
    # Calculate summary
    games_with_vegas <- sum(!is.na(enhanced$vegas_spread))
    spread_plays <- sum(enhanced$spread_value %in% c("STRONG", "VALUE", "LEAN"))
    total_plays <- sum(enhanced$total_value %in% c("STRONG", "VALUE", "LEAN"))
    
    cat("\n✓ Vegas integration complete!\n")
    cat("  Games matched:", games_with_vegas, "of", nrow(enhanced), "\n")
    cat("  Spread opportunities:", spread_plays, "\n")
    cat("  Total opportunities:", total_plays, "\n\n")
    
    # Save value plays
    value_plays <- enhanced %>%
      filter(spread_value %in% c("STRONG", "VALUE", "LEAN") |
               total_value %in% c("STRONG", "VALUE", "LEAN"))
    
    if(nrow(value_plays) > 0) {
      write_csv(value_plays, paste0("outputs/value_plays_", Sys.Date(), ".csv"))
      
      # Display value plays
      cat("═══════════════════════════════════════════════════════════════════════\n")
      cat("                    TODAY'S VALUE PLAYS                                \n")
      cat("═══════════════════════════════════════════════════════════════════════\n\n")
      
      for(i in 1:nrow(value_plays)) {
        game <- value_plays[i,]
        cat(sprintf("%2d.", i), game$away, "@", game$home, "\n")
        
        if(game$spread_value != "PASS" && game$spread_value != "NO LINE") {
          cat("    📊 SPREAD:", game$spread_bet, "\n")
          cat("       Model:", sprintf("%+.1f", game$spread),
              "| Vegas:", sprintf("%+.1f", game$vegas_spread),
              "| Edge:", sprintf("%+.1f", game$spread_edge),
              "| Rating:", game$spread_value, "\n")
        }
        
        if(game$total_value != "PASS" && game$total_value != "NO LINE") {
          cat("    📈 TOTAL:", game$total_bet, "\n")
          cat("       Model:", sprintf("%.1f", game$total),
              "| Vegas:", sprintf("%.1f", game$vegas_total),
              "| Edge:", sprintf("%+.1f", game$total_edge),
              "| Rating:", game$total_value, "\n")
        }
        cat("\n")
      }
      
      cat("═══════════════════════════════════════════════════════════════════════\n\n")
    } else {
      cat("  No value plays today\n\n")
    }
    
  } else {
    cat("❌ Could not fetch Vegas lines from ESPN\n\n")
  }
}

# ----------------------------------------------------------------------------
# STEP 4: Review Your Projections
# ----------------------------------------------------------------------------

cat("STEP 4: Files Created\n")
cat("──────────────────────────────────────────────────────────\n")
cat("Your projections are ready:\n\n")

cat("  • outputs/projections.csv (base model)\n")
cat("  • outputs/projections_with_vegas.csv (with Vegas lines & edges)\n")
if(file.exists(paste0("outputs/value_plays_", Sys.Date(), ".csv"))) {
  cat("  • outputs/value_plays_", Sys.Date(), ".csv (today's bets)\n", sep = "")
}
cat("  • outputs/daily_performance_log.csv (tracking history)\n\n")

cat("To view in R:\n")
cat("  View(read_csv('outputs/projections_with_vegas.csv'))\n\n")

# ----------------------------------------------------------------------------
# STEP 5: Archive Projections (Do this AFTER making your bets)
# ----------------------------------------------------------------------------

cat("STEP 5: Archive Today's Projections\n")
cat("──────────────────────────────────────────────────────────\n")
cat("⚠️  DO THIS AFTER YOU'VE MADE YOUR PICKS!\n\n")

cat("This saves today's projections so they can be tracked tomorrow.\n")
cat("Run this command when you're done analyzing:\n\n")

cat("   archive_projections()\n\n")

# ----------------------------------------------------------------------------
# OPTIONAL: Quick Performance Check
# ----------------------------------------------------------------------------

cat("OPTIONAL: Check Recent Performance\n")
cat("──────────────────────────────────────────────────────────\n")
cat("To see your rolling 7-day performance:\n\n")

cat("   generate_daily_report(last_n_days = 7)\n\n")

cat("To see full season performance:\n\n")

cat("   generate_daily_report(last_n_days = 365)\n\n")

# ----------------------------------------------------------------------------
# SUMMARY
# ----------------------------------------------------------------------------

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════════╗\n")
cat("║                            ROUTINE COMPLETE!                             ║\n")
cat("╚══════════════════════════════════════════════════════════════════════════╝\n")
cat("\n")

cat("✓ KenPom data updated\n")
cat("✓ Results scraped and tracked\n")
cat("✓ Today's projections generated\n")
cat("✓ Vegas lines fetched and edges calculated\n")
cat("✓ Value plays identified\n")
cat("\n")

cat("📊 Ready to make your picks!\n")
cat("\n")

cat("Remember:\n")
cat("  1. Review outputs/value_plays_", format(Sys.Date(), "%Y-%m-%d"), ".csv\n", sep = "")
cat("  2. Focus on STRONG and VALUE ratings\n")
cat("  3. Run archive_projections() after you bet\n")
cat("\n")

# ----------------------------------------------------------------------------
# ARCHIVE FUNCTION (Fixed version included here)
# ----------------------------------------------------------------------------

archive_projections <- function() {
  cat("\n═══════════════════════════════════════════════════════════════════════\n")
  cat("                    ARCHIVING TODAY'S PROJECTIONS                      \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  
  if(!file.exists("outputs/projections.csv")) {
    cat("❌ No projections found.\n")
    return(invisible(NULL))
  }
  
  proj <- read_csv("outputs/projections.csv", show_col_types = FALSE) %>%
    mutate(date = as.character(as.Date(date, format = "%m/%d/%y")))
  
  today_date <- unique(proj$date)[1]
  cat("Archiving", nrow(proj), "games for:", today_date, "\n")
  
  archive_path <- "outputs/projections_archive.csv"
  
  if(file.exists(archive_path)) {
    archive <- read_csv(archive_path, show_col_types = FALSE) %>%
      mutate(date = as.character(as.Date(date))) %>%
      filter(date != today_date)  # Remove if exists
    archive <- bind_rows(archive, proj)
  } else {
    archive <- proj
  }
  
  write_csv(archive, archive_path)
  cat("✅ Archived! Total:", nrow(archive), "games across", length(unique(archive$date)), "dates\n\n")
  invisible(archive)
}

# ----------------------------------------------------------------------------
# END OF DAILY ROUTINE
# ----------------------------------------------------------------------------