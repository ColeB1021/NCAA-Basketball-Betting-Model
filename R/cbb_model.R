# R/cbb_model.R
# CALIBRATED VERSION - Adjusted for -30 total bias
# Changes:
# 1. Tempo reduced by 10% (line 78)
# 2. Added efficiency regression to mean (lines 88-89, 94-95)
# 3. Increased variance for win probability (line 123)
# 4. Added adaptive calibration option

library(dplyr)
library(readr)
library(stringr)

run_model <- function(sched_path = "data/games/schedule.csv",
                      kp_dir = "data/vendor/kenpom",
                      out_path = "outputs/projections.csv",
                      w_def_pull = 0.35,
                      hca_base = 4.0,
                      apply_calibration = TRUE) {  # NEW: calibration flag
  
  sched <- read_csv(sched_path, show_col_types = FALSE)
  if (nrow(sched) == 0) {
    message("No games in schedule.")
    return(tibble())
  }
  
  kp <- load_latest_kenpom(kp_dir)
  if (is.null(kp)) stop("No KenPom data found in ", kp_dir)
  
  kp <- kp %>%
    mutate(
      adj_em = adj_o - adj_d,
      hca_pp100 = hca_base
    )
  
  # Get calibration factors if available
  calibration <- get_calibration_factors()
  
  projections <- sched %>%
    rowwise() %>%
    mutate(
      proj = list(project_game(home, away, is_neutral, kp, w_def_pull))
    ) %>%
    ungroup() %>%
    tidyr::unnest(proj)
  
  projections <- projections %>%
    mutate(
      spread = round(home_score - away_score, 1),
      total = round(home_score + away_score, 1),
      home_win_prob = calculate_win_probability(home_score, away_score, total),
      away_win_prob = 1 - home_win_prob
    )
  
  # Apply calibration if enabled and available
  if(apply_calibration && !is.null(calibration)) {
    message("Applying calibration: Total adj = ", round(calibration$total_adj, 1), 
            ", Spread adj = ", round(calibration$spread_adj, 1))
    
    projections <- projections %>%
      mutate(
        # Adjust total
        total_original = total,
        total = total + calibration$total_adj,
        
        # Adjust scores proportionally
        adjustment_factor = total / total_original,
        home_score = home_score * adjustment_factor,
        away_score = away_score * adjustment_factor,
        
        # Adjust spread
        spread = spread + calibration$spread_adj,
        
        # Recalculate win probability
        home_win_prob = calculate_win_probability(home_score, away_score, total),
        away_win_prob = 1 - home_win_prob
      ) %>%
      select(-total_original, -adjustment_factor)
  }
  
  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  write_csv(projections, out_path)
  
  message("Projected ", nrow(projections), " games. Output: ", out_path)
  return(projections)
}

project_game <- function(home_team, away_team, is_neutral, kp, w_def_pull = 0.35) {
  
  home_stats <- kp %>% filter(team == home_team)
  away_stats <- kp %>% filter(team == away_team)
  
  if (nrow(home_stats) == 0 || nrow(away_stats) == 0) {
    return(tibble(home_score = NA_real_, away_score = NA_real_, tempo = NA_real_))
  }
  
  home_off <- home_stats$adj_o[1]
  home_def <- home_stats$adj_d[1]
  home_tempo <- home_stats$adj_t[1]
  home_em <- home_stats$adj_em[1]
  
  away_off <- away_stats$adj_o[1]
  away_def <- away_stats$adj_d[1]
  away_tempo <- away_stats$adj_t[1]
  away_em <- away_stats$adj_em[1]
  
  em_diff <- home_em - away_em
  efficiency_gap <- abs(em_diff)
  
  hca <- if (is_neutral == 1) 0 else home_stats$hca_pp100[1]
  
  base_tempo <- (home_tempo + away_tempo) / 2
  
  # CALIBRATION FIX #1: Reduce tempo by 10% (addresses -30 total bias)
  proj_tempo <- base_tempo * 0.90
  
  if (efficiency_gap > 15) {
    # Use efficiency margins directly for mismatches
    avg_off <- (home_off + away_off) / 2
    
    home_eff <- avg_off + (em_diff / 2) + (hca / 2)
    away_eff <- avg_off - (em_diff / 2) - (hca / 2)
    
    # CALIBRATION FIX #2: Regression to mean for extreme efficiencies
    home_eff <- home_eff * 0.90 + 100 * 0.10
    away_eff <- away_eff * 0.90 + 100 * 0.10
    
  } else {
    # Traditional defensive adjustment for competitive games
    home_eff <- home_off - (away_def - 100) * w_def_pull + (hca / 2)
    away_eff <- away_off - (home_def - 100) * w_def_pull - (hca / 2)
    
    # CALIBRATION FIX #2: Regression to mean for competitive games too
    home_eff <- home_eff * 0.95 + 100 * 0.05
    away_eff <- away_eff * 0.95 + 100 * 0.05
  }
  
  home_proj <- (home_eff * proj_tempo) / 100
  away_proj <- (away_eff * proj_tempo) / 100
  
  tibble(
    home_score = round(home_proj, 1),
    away_score = round(away_proj, 1),
    tempo = round(proj_tempo, 1)
  )
}

load_latest_kenpom <- function(kp_dir) {
  files <- list.files(kp_dir, pattern = "_teams\\.csv$", full.names = TRUE)
  if (length(files) == 0) return(NULL)
  
  latest <- files[order(file.info(files)$mtime, decreasing = TRUE)[1]]
  message("Using KenPom data: ", basename(latest))
  
  kp <- read_csv(latest, show_col_types = FALSE) %>%
    mutate(team = str_squish(team))
  
  return(kp)
}

calculate_win_probability <- function(home_score, away_score, total) {
  spread <- home_score - away_score
  
  # CALIBRATION FIX #3: Increased variance from 11 to 13
  # This better captures real-world game variance
  sd_game <- 13
  
  prob <- pnorm(spread / sd_game)
  return(round(prob, 3))
}

# NEW: Get calibration factors from historical performance
get_calibration_factors <- function(lookback_days = 30, min_games = 50) {
  log_path <- "outputs/daily_performance_log.csv"
  
  if(!file.exists(log_path)) {
    return(NULL)
  }
  
  tryCatch({
    log <- read_csv(log_path, show_col_types = FALSE) %>%
      filter(!is.na(total_error), !is.na(spread_error))
    
    # Use recent data if enough games
    if(nrow(log) >= min_games) {
      cutoff <- Sys.Date() - lookback_days
      recent <- log %>% filter(date >= cutoff)
      
      if(nrow(recent) >= 20) {
        log <- recent
      }
      
      # Calculate adjustments (negative of bias to correct)
      total_adj <- -mean(log$total_error, na.rm = TRUE)
      spread_adj <- -mean(log$spread_error, na.rm = TRUE)
      
      # Dampen adjustments (don't overcorrect)
      list(
        total_adj = total_adj * 0.5,  # Apply 50% of correction
        spread_adj = spread_adj * 0.5
      )
    } else {
      NULL
    }
  }, error = function(e) {
    NULL
  })
}

project_single_game <- function(home_team, away_team, is_neutral = 0,
                                kp_dir = "data/vendor/kenpom") {
  
  kp <- load_latest_kenpom(kp_dir)
  if (is.null(kp)) stop("No KenPom data found")
  
  kp <- kp %>% mutate(adj_em = adj_o - adj_d, hca_pp100 = 4.0)
  
  result <- project_game(home_team, away_team, is_neutral, kp)
  
  if(!is.na(result$home_score)) {
    message("\n", away_team, " @ ", home_team)
    message("Spread: ", result$home_score - result$away_score)
    message("Total: ", result$home_score + result$away_score)
  }
  
  return(result)
}