# R/quick_test_improvements.R
# SIMPLE TEST: Compare old vs new model on a specific game

library(dplyr)
library(readr)
library(stringr)

cat("\n")
cat("═══════════════════════════════════════════════════════\n")
cat("  QUICK TEST: Old Model vs Improved Model\n")
cat("═══════════════════════════════════════════════════════\n\n")

# ============================================================================
# Load the improved model code from wherever it is
# ============================================================================

cat("Step 1: Loading model functions...\n")

# Load KenPom data
load_latest_kenpom <- function(kp_dir = "data/vendor/kenpom") {
  files <- list.files(kp_dir, pattern = "_teams\\.csv$", full.names = TRUE)
  if (length(files) == 0) {
    stop("No KenPom data found in ", kp_dir)
  }
  
  latest <- files[order(file.info(files)$mtime, decreasing = TRUE)[1]]
  cat("  Using KenPom data: ", basename(latest), "\n")
  
  kp <- read_csv(latest, show_col_types = FALSE) %>%
    mutate(team = str_squish(team))
  
  return(kp)
}

# Project game with OLD model (HCA=3.5, no scaling)
project_game_old <- function(home_team, away_team, is_neutral, kp) {
  
  home_stats <- kp %>% filter(team == home_team)
  away_stats <- kp %>% filter(team == away_team)
  
  if (nrow(home_stats) == 0 || nrow(away_stats) == 0) {
    return(list(home_score = NA, away_score = NA, spread = NA, total = NA))
  }
  
  home_off <- home_stats$adj_o[1]
  home_def <- home_stats$adj_d[1]
  home_tempo <- home_stats$adj_t[1]
  
  away_off <- away_stats$adj_o[1]
  away_def <- away_stats$adj_d[1]
  away_tempo <- away_stats$adj_t[1]
  
  # OLD: HCA = 3.5
  hca <- if (is_neutral == 1) 0 else 3.5
  
  proj_tempo <- (home_tempo + away_tempo) / 2
  
  # OLD: w_def_pull = 0.35, no blowout adjustment
  w_def_pull <- 0.35
  home_eff <- home_off - (away_def - 100) * w_def_pull + (hca / 2)
  away_eff <- away_off - (home_def - 100) * w_def_pull - (hca / 2)
  
  home_score <- (home_eff * proj_tempo) / 100
  away_score <- (away_eff * proj_tempo) / 100
  
  return(list(
    home_score = round(home_score, 1),
    away_score = round(away_score, 1),
    spread = round(home_score - away_score, 1),
    total = round(home_score + away_score, 1)
  ))
}

# Project game with NEW model (HCA=4.0, with scaling)
project_game_new <- function(home_team, away_team, is_neutral, kp) {
  
  home_stats <- kp %>% filter(team == home_team)
  away_stats <- kp %>% filter(team == away_team)
  
  if (nrow(home_stats) == 0 || nrow(away_stats) == 0) {
    return(list(home_score = NA, away_score = NA, spread = NA, total = NA, scaling = NA))
  }
  
  home_off <- home_stats$adj_o[1]
  home_def <- home_stats$adj_d[1]
  home_tempo <- home_stats$adj_t[1]
  home_em <- home_stats$adj_o[1] - home_stats$adj_d[1]
  
  away_off <- away_stats$adj_o[1]
  away_def <- away_stats$adj_d[1]
  away_tempo <- away_stats$adj_t[1]
  away_em <- away_stats$adj_o[1] - away_stats$adj_d[1]
  
  # Calculate efficiency gap
  efficiency_gap <- abs(home_em - away_em)
  
  # NEW: HCA = 4.0
  hca <- if (is_neutral == 1) 0 else 4.0
  
  base_tempo <- (home_tempo + away_tempo) / 2
  
  # NEW: Tempo boost for big mismatches
  tempo_multiplier <- if (efficiency_gap > 25) 1.03 else 1.0
  proj_tempo <- base_tempo * tempo_multiplier
  
  # Calculate base efficiency
  w_def_pull <- 0.35
  home_eff_base <- home_off - (away_def - 100) * w_def_pull + (hca / 2)
  away_eff_base <- away_off - (home_def - 100) * w_def_pull - (hca / 2)
  
  base_spread_eff <- home_eff_base - away_eff_base
  
  # NEW: Gradual scaling for blowouts
  scaling_factor <- 1.0
  blowout_threshold <- 15
  blowout_multiplier_max <- 1.3
  
  if (efficiency_gap > blowout_threshold) {
    excess_gap <- efficiency_gap - blowout_threshold
    slope <- (blowout_multiplier_max - 1.0) / 30
    scaling_factor <- 1.0 + (excess_gap * slope)
    scaling_factor <- min(scaling_factor, blowout_multiplier_max)
  }
  
  # Apply scaling
  adjusted_spread_eff <- base_spread_eff * scaling_factor
  
  # Convert back to individual efficiencies
  total_eff <- home_eff_base + away_eff_base
  home_eff_adj <- (total_eff + adjusted_spread_eff) / 2
  away_eff_adj <- (total_eff - adjusted_spread_eff) / 2
  
  home_score <- (home_eff_adj * proj_tempo) / 100
  away_score <- (away_eff_adj * proj_tempo) / 100
  
  return(list(
    home_score = round(home_score, 1),
    away_score = round(away_score, 1),
    spread = round(home_score - away_score, 1),
    total = round(home_score + away_score, 1),
    scaling = round(scaling_factor, 3),
    eff_gap = round(efficiency_gap, 1)
  ))
}

cat("✓ Model functions loaded\n\n")

# ============================================================================
# Load KenPom data and test
# ============================================================================

cat("Step 2: Loading KenPom data...\n")
kp <- load_latest_kenpom()
cat("✓ Loaded ", nrow(kp), " teams\n\n")

# ============================================================================
# Test on games from your analysis
# ============================================================================

cat("Step 3: Testing on games that had big errors...\n")
cat("═══════════════════════════════════════════════════════\n\n")

test_games <- list(
  list(home = "Tennessee", away = "North Florida"),
  list(home = "Houston", away = "Oakland"),
  list(home = "Georgetown", away = "Binghamton"),
  list(home = "Marquette", away = "Little Rock"),
  list(home = "Duke", away = "North Carolina")  # Competitive game for contrast
)

for(game in test_games) {
  cat("\n", game$away, " @ ", game$home, "\n", sep = "")
  cat("─────────────────────────────────────────────────\n")
  
  old <- project_game_old(game$home, game$away, 0, kp)
  new <- project_game_new(game$home, game$away, 0, kp)
  
  if(!is.na(old$spread) && !is.na(new$spread)) {
    cat("OLD MODEL (HCA=3.5, no scaling):\n")
    cat("  Spread: ", old$spread, " | Total: ", old$total, "\n\n")
    
    cat("NEW MODEL (HCA=4.0, gradual scaling):\n")
    cat("  Spread: ", new$spread, " | Total: ", new$total, "\n")
    cat("  Scaling: ", new$scaling, "x | Eff Gap: ", new$eff_gap, "\n\n")
    
    spread_change <- new$spread - old$spread
    cat("CHANGE:\n")
    cat("  Spread: ", ifelse(spread_change > 0, "+", ""), spread_change, " points\n")
    cat("  Total: ", ifelse((new$total - old$total) > 0, "+", ""), 
        new$total - old$total, " points\n")
    
    if(new$scaling > 1.0) {
      cat("  ⚠️  Blowout adjustment applied (", 
          round((new$scaling - 1) * 100, 1), "% boost)\n", sep = "")
    }
  } else {
    cat("  ⚠️  Team(s) not found in KenPom data\n")
  }
  
  cat("\n")
}

# ============================================================================
# Summary
# ============================================================================

cat("\n═══════════════════════════════════════════════════════\n")
cat("SUMMARY\n")
cat("═══════════════════════════════════════════════════════\n\n")

cat("What changed:\n")
cat("  ✓ HCA: 3.5 → 4.0 points/100 poss\n")
cat("  ✓ Blowout scaling: None → 1.0x to 1.3x\n")
cat("  ✓ Tempo adjustment: Static → Dynamic\n\n")

cat("Expected impact:\n")
cat("  • Close games: +0.5 to +1.0 points (HCA only)\n")
cat("  • Moderate mismatches: +1.5 to +3.0 points\n")
cat("  • Large mismatches: +5 to +15 points\n\n")

cat("Next steps:\n")
cat("  1. Compare these projections to Vegas lines\n")
cat("  2. Run on full schedule: source('R/implement_improvements.R')\n")
cat("  3. Track performance for 3-5 days\n")
cat("  4. Make permanent if satisfied\n\n")

cat("To test a specific game:\n")
cat("  old <- project_game_old('Home', 'Away', 0, kp)\n")
cat("  new <- project_game_new('Home', 'Away', 0, kp)\n\n")