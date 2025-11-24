# R/scrape_espn_comprehensive.R
# ESPN has ALL games - we just need to check all conference groups

library(httr)
library(jsonlite)
library(dplyr)
library(purrr)

scrape_espn_comprehensive <- function(date = Sys.Date()) {
  
  cat("\n")
  cat("═══════════════════════════════════════════════════════════════════════\n")
  cat("        ESPN COMPREHENSIVE ODDS SCRAPER (100% FREE, PERMANENT)         \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  
  date_str <- format(date, "%Y%m%d")
  
  # ESPN groups for CBB:
  # 50 = All Division I
  # 100 = Top 25
  # Additional conference groups
  groups <- c(50, 51, 52, 53, 54, 55, 56, 57, 58, 59, 60, 61, 62, 100)
  
  all_games <- list()
  
  cat("Checking", length(groups), "ESPN conference groups...\n")
  
  for(group in groups) {
    
    url <- paste0(
      "https://site.api.espn.com/apis/site/v2/sports/basketball/mens-college-basketball/scoreboard",
      "?dates=", date_str,
      "&groups=", group,
      "&limit=400"
    )
    
    response <- tryCatch(
      GET(url),
      error = function(e) NULL
    )
    
    if(is.null(response) || status_code(response) != 200) next
    
    data <- content(response, "text") %>% fromJSON()
    
    if(is.null(data$events) || length(data$events) == 0) next
    
    cat("  Group", group, ":", nrow(data$events), "games\n")
    
    # Extract odds from each game
    for(i in 1:nrow(data$events)) {
      event <- data$events[i,]
      
      competitions <- event$competitions[[1]]
      if(is.null(competitions) || nrow(competitions) == 0) next
      
      comp <- competitions[1,]
      competitors <- comp$competitors[[1]]
      
      if(nrow(competitors) < 2) next
      
      home_idx <- which(competitors$homeAway == "home")
      away_idx <- which(competitors$homeAway == "away")
      
      if(length(home_idx) == 0 || length(away_idx) == 0) next
      
      home_team <- competitors$team$displayName[home_idx]
      away_team <- competitors$team$displayName[away_idx]
      game_id <- event$id
      
      # Check for odds
      odds <- comp$odds
      
      spread_home <- NA
      total <- NA
      
      if(!is.null(odds) && length(odds) > 0) {
        odds_df <- odds[[1]]
        if(!is.null(odds_df) && nrow(odds_df) > 0) {
          odds_data <- odds_df[1,]
          
          if("spread" %in% names(odds_data) && !is.na(odds_data$spread)) {
            spread_home <- as.numeric(odds_data$spread)
          }
          
          if("overUnder" %in% names(odds_data) && !is.na(odds_data$overUnder)) {
            total <- as.numeric(odds_data$overUnder)
          }
        }
      }
      
      # Only add if we have odds
      if(!is.na(spread_home) || !is.na(total)) {
        all_games[[game_id]] <- data.frame(
          date = date,
          game_id = game_id,
          commence_time = event$date,
          home = home_team,
          away = away_team,
          vegas_spread = spread_home,
          vegas_total = total,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  
  if(length(all_games) == 0) {
    cat("\n❌ No odds found\n")
    return(NULL)
  }
  
  # Combine and remove duplicates
  odds_df <- bind_rows(all_games) %>%
    distinct(game_id, .keep_all = TRUE) %>%
    select(-game_id) %>%
    arrange(commence_time)
  
  cat("\n")
  cat("═══════════════════════════════════════════════════════════════════════\n")
  cat("✓ TOTAL GAMES WITH ODDS:", nrow(odds_df), "\n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  
  # Show all games
  cat("ALL GAMES:\n")
  for(i in 1:nrow(odds_df)) {
    cat(sprintf("%2d. %s @ %s | Spread: %+.1f | Total: %.1f\n",
                i,
                odds_df$away[i],
                odds_df$home[i],
                ifelse(is.na(odds_df$vegas_spread[i]), 0, odds_df$vegas_spread[i]),
                ifelse(is.na(odds_df$vegas_total[i]), 0, odds_df$vegas_total[i])
    ))
  }
  
  cat("\n")
  
  return(odds_df)
}

# Test it:
# odds <- scrape_espn_comprehensive()