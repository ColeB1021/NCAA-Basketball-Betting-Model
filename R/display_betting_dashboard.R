# R/display_betting_dashboard.R
# Visual dashboard showing all edges and opportunities

library(dplyr)
library(readr)

display_betting_dashboard <- function(projections_file = "outputs/projections_with_vegas.csv") {
  
  if(!file.exists(projections_file)) {
    cat("❌ No projections file found. Run generate_projections_with_vegas() first.\n")
    return(NULL)
  }
  
  proj <- read_csv(projections_file, show_col_types = FALSE)
  
  cat("\n")
  cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
  cat("║                    TODAY'S BETTING DASHBOARD                          ║\n")
  cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")
  
  # ============================================================================
  # OVERVIEW
  # ============================================================================
  
  total_games <- nrow(proj)
  games_with_vegas <- sum(!is.na(proj$vegas_spread))
  
  spread_strong <- sum(proj$spread_value == "STRONG VALUE", na.rm = TRUE)
  spread_value <- sum(proj$spread_value == "VALUE", na.rm = TRUE)
  spread_lean <- sum(proj$spread_value == "LEAN", na.rm = TRUE)
  
  total_strong <- sum(proj$total_value == "STRONG VALUE", na.rm = TRUE)
  total_value <- sum(proj$total_value == "VALUE", na.rm = TRUE)
  total_lean <- sum(proj$total_value == "LEAN", na.rm = TRUE)
  
  cat("📊 OVERVIEW\n")
  cat("─────────────────────────────────────────────────────────────────────\n")
  cat("Total Games Today:       ", total_games, "\n")
  cat("Games with Vegas Lines:  ", games_with_vegas, "\n")
  cat("Coverage:                ", round(games_with_vegas/total_games*100, 0), "%\n\n")
  
  cat("SPREAD OPPORTUNITIES:\n")
  cat("  Strong Value (10+ pts): ", spread_strong, "\n")
  cat("  Value (7-10 pts):       ", spread_value, "\n")
  cat("  Lean (5-7 pts):         ", spread_lean, "\n")
  cat("  TOTAL:                  ", spread_strong + spread_value + spread_lean, "\n\n")
  
  cat("TOTAL OPPORTUNITIES:\n")
  cat("  Strong Value (10+ pts): ", total_strong, "\n")
  cat("  Value (7-10 pts):       ", total_value, "\n")
  cat("  Lean (5-7 pts):         ", total_lean, "\n")
  cat("  TOTAL:                  ", total_strong + total_value + total_lean, "\n\n")
  
  # ============================================================================
  # BIGGEST EDGES
  # ============================================================================
  
  cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
  cat("║                      BIGGEST SPREAD EDGES                             ║\n")
  cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")
  
  biggest_spread <- proj %>%
    filter(!is.na(spread_edge_abs)) %>%
    arrange(desc(spread_edge_abs)) %>%
    head(10)
  
  for(i in 1:nrow(biggest_spread)) {
    game <- biggest_spread[i,]
    
    # Determine which side model likes
    if(game$spread_edge < 0) {
      # Model has away team covering more
      rec <- paste0("BET: ", game$away, " +", abs(game$vegas_spread))
      direction <- "🔴"
    } else {
      # Model has home team covering more  
      rec <- paste0("BET: ", game$home, " ", game$vegas_spread)
      direction <- "🟢"
    }
    
    cat(sprintf("%2d. %s", i, direction), game$away, "@", game$home, "\n")
    cat("    ", rec, "\n")
    cat("    Model:", sprintf("%+5.1f", game$spread), 
        "| Vegas:", sprintf("%+5.1f", game$vegas_spread),
        "| Edge:", sprintf("%+5.1f", game$spread_edge),
        "\n")
    cat("    Rating:", game$spread_value, "\n\n")
  }
  
  cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
  cat("║                      BIGGEST TOTAL EDGES                              ║\n")
  cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")
  
  biggest_total <- proj %>%
    filter(!is.na(total_edge_abs)) %>%
    arrange(desc(total_edge_abs)) %>%
    head(10)
  
  for(i in 1:nrow(biggest_total)) {
    game <- biggest_total[i,]
    
    if(game$total_edge > 0) {
      rec <- paste0("BET: OVER ", game$vegas_total)
      direction <- "⬆️"
    } else {
      rec <- paste0("BET: UNDER ", game$vegas_total)
      direction <- "⬇️"
    }
    
    cat(sprintf("%2d. %s", i, direction), game$away, "@", game$home, "\n")
    cat("    ", rec, "\n")
    cat("    Model:", sprintf("%5.1f", game$total),
        "| Vegas:", sprintf("%5.1f", game$vegas_total),
        "| Edge:", sprintf("%+5.1f", game$total_edge),
        "\n")
    cat("    Rating:", game$total_value, "\n\n")
  }
  
  # ============================================================================
  # TEAM TOTAL EDGES
  # ============================================================================
  
  team_total_plays <- proj %>%
    filter(!is.na(home_team_total_edge) & !is.na(away_team_total_edge)) %>%
    mutate(
      max_team_total_edge = pmax(abs(home_team_total_edge), abs(away_team_total_edge))
    ) %>%
    filter(max_team_total_edge >= 4) %>%
    arrange(desc(max_team_total_edge))
  
  if(nrow(team_total_plays) > 0) {
    cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
    cat("║                     TEAM TOTAL OPPORTUNITIES                          ║\n")
    cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")
    
    for(i in 1:min(10, nrow(team_total_plays))) {
      game <- team_total_plays[i,]
      
      cat(sprintf("%2d.", i), game$away, "@", game$home, "\n")
      
      if(abs(game$home_team_total_edge) >= 4) {
        direction <- ifelse(game$home_team_total_edge > 0, "⬆️", "⬇️")
        cat("    ", direction, game$home, "team total\n")
        cat("       Model:", sprintf("%5.1f", game$home_team_total),
            "| Vegas ~", sprintf("%5.1f", game$vegas_home_team_total),
            "| Edge:", sprintf("%+5.1f", game$home_team_total_edge), "\n")
      }
      
      if(abs(game$away_team_total_edge) >= 4) {
        direction <- ifelse(game$away_team_total_edge > 0, "⬆️", "⬇️")
        cat("    ", direction, game$away, "team total\n")
        cat("       Model:", sprintf("%5.1f", game$away_team_total),
            "| Vegas ~", sprintf("%5.1f", game$vegas_away_team_total),
            "| Edge:", sprintf("%+5.1f", game$away_team_total_edge), "\n")
      }
      cat("\n")
    }
  }
  
  # ============================================================================
  # CORRELATION PLAYS (Spread + Total alignment)
  # ============================================================================
  
  cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
  cat("║                    CORRELATED PLAY OPPORTUNITIES                      ║\n")
  cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")
  
  # Look for games where spread and total both have value
  correlated <- proj %>%
    filter(!is.na(spread_edge_abs) & !is.na(total_edge_abs)) %>%
    filter(spread_value %in% c("VALUE", "STRONG VALUE") & 
             total_value %in% c("VALUE", "STRONG VALUE")) %>%
    arrange(desc(spread_edge_abs + total_edge_abs))
  
  if(nrow(correlated) > 0) {
    cat("Games where BOTH spread and total show value:\n\n")
    
    for(i in 1:nrow(correlated)) {
      game <- correlated[i,]
      cat(sprintf("%2d.", i), game$away, "@", game$home, "\n")
      cat("    Spread:", game$spread_bet, 
          "(Edge:", sprintf("%+.1f", game$spread_edge), ")\n")
      cat("    Total: ", game$total_bet,
          "(Edge:", sprintf("%+.1f", game$total_edge), ")\n")
      cat("    💡 Consider parlay or teaser opportunity\n\n")
    }
  } else {
    cat("No strong correlated plays today\n\n")
  }
  
  # ============================================================================
  # MODEL CONFIDENCE
  # ============================================================================
  
  cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
  cat("║                        MODEL CONFIDENCE                               ║\n")
  cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")
  
  # Games where model is very confident (high win prob) AND has edge
  confident_plays <- proj %>%
    filter(!is.na(spread_edge_abs)) %>%
    filter((home_win_prob > 0.7 | away_win_prob > 0.7) & spread_edge_abs >= 5) %>%
    arrange(desc(pmax(home_win_prob, away_win_prob)))
  
  if(nrow(confident_plays) > 0) {
    cat("High-confidence plays (70%+ win prob + 5+ edge):\n\n")
    
    for(i in 1:min(5, nrow(confident_plays))) {
      game <- confident_plays[i,]
      favorite <- ifelse(game$home_win_prob > game$away_win_prob, game$home, game$away)
      win_prob <- max(game$home_win_prob, game$away_win_prob) * 100
      
      cat(sprintf("%2d.", i), game$away, "@", game$home, "\n")
      cat("    Model likes:", favorite, sprintf("(%d%% win prob)", round(win_prob)), "\n")
      cat("    Spread bet:", game$spread_bet, "\n")
      cat("    Edge:", sprintf("%+.1f pts", game$spread_edge), "\n\n")
    }
  } else {
    cat("No high-confidence + edge plays today\n\n")
  }
  
  # ============================================================================
  # SUMMARY STATS
  # ============================================================================
  
  cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
  cat("║                         EDGE STATISTICS                               ║\n")
  cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")
  
  stats <- proj %>%
    filter(!is.na(spread_edge)) %>%
    summarise(
      games = n(),
      avg_spread_edge = mean(abs(spread_edge)),
      max_spread_edge = max(abs(spread_edge)),
      avg_total_edge = mean(abs(total_edge), na.rm = TRUE),
      max_total_edge = max(abs(total_edge), na.rm = TRUE),
      model_more_conservative = sum(abs(spread) < abs(vegas_spread)),
      pct_conservative = model_more_conservative / games * 100
    )
  
  cat("Average spread edge:     ", sprintf("%.2f pts", stats$avg_spread_edge), "\n")
  cat("Maximum spread edge:     ", sprintf("%.2f pts", stats$max_spread_edge), "\n")
  cat("Average total edge:      ", sprintf("%.2f pts", stats$avg_total_edge), "\n")
  cat("Maximum total edge:      ", sprintf("%.2f pts", stats$max_total_edge), "\n\n")
  
  cat("Model tendency:\n")
  cat("  More conservative:     ", stats$model_more_conservative, 
      sprintf("(%d%%)", round(stats$pct_conservative)), "\n")
  cat("  More aggressive:       ", stats$games - stats$model_more_conservative,
      sprintf("(%d%%)", round(100 - stats$pct_conservative)), "\n\n")
  
  if(stats$pct_conservative > 70) {
    cat("📊 Pattern: Model is MORE CONSERVATIVE than Vegas\n")
    cat("   → Vegas inflating lines on favorites\n")
    cat("   → Primary value: Underdogs getting extra points\n\n")
  } else if(stats$pct_conservative < 30) {
    cat("📊 Pattern: Model is MORE AGGRESSIVE than Vegas\n")
    cat("   → Model projecting bigger margins\n")
    cat("   → Primary value: Favorites laying fewer points\n\n")
  } else {
    cat("📊 Pattern: Model is BALANCED vs Vegas\n")
    cat("   → Value distributed across sides\n\n")
  }
  
  cat("╔═══════════════════════════════════════════════════════════════════════╗\n")
  cat("║                       END OF DASHBOARD                                ║\n")
  cat("╚═══════════════════════════════════════════════════════════════════════╝\n\n")
  
  return(invisible(proj))
}

# ============================================================================
# QUICK START
# ============================================================================

cat("\n═══════════════════════════════════════════════════════════════════════\n")
cat("               BETTING DASHBOARD - READY TO USE                         \n")
cat("═══════════════════════════════════════════════════════════════════════\n\n")

cat("USAGE:\n")
cat("  display_betting_dashboard()\n\n")

cat("This shows:\n")
cat("  • Overview of all opportunities\n")
cat("  • Biggest spread edges (top 10)\n")
cat("  • Biggest total edges (top 10)\n")
cat("  • Team total opportunities\n")
cat("  • Correlated plays (parlay/teaser ideas)\n")
cat("  • High-confidence plays\n")
cat("  • Edge statistics and patterns\n\n")

cat("═══════════════════════════════════════════════════════════════════════\n\n")