# R/scrape_espn_odds_full.R
# Get ALL games from ESPN, not just live ones

library(httr)
library(jsonlite)
library(dplyr)
library(lubridate)

scrape_espn_odds_full <- function(date = Sys.Date()) {
  
  cat("\n")
  cat("═══════════════════════════════════════════════════════════════════════\n")
  cat("        SCRAPING ALL VEGAS LINES FROM ESPN (COMPREHENSIVE)             \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  
  # Try multiple date formats and groups
  date_str <- format(date, "%Y%m%d")
  
  # ESPN has different "groups" for different conferences
  # Group 50 = All Division I
  groups <- c(50)  # Can add more: 51, 52, etc. if needed
  
  all_odds <- list()
  
  for(group in groups) {
    cat("Checking group", group, "...\n")
    
    url <- paste0(
      "https://site.api.espn.com/apis/site/v2/sports/basketball/mens-college-basketball/scoreboard",
      "?limit=400",  # Get more games
      "&dates=", date_str,
      "&groups=", group
    )
    
    response <- GET(url)
    
    if(status_code(response) != 200) {
      cat("  Failed. Status:", status_code(response), "\n")
      next
    }
    
    data <- content(response, "text") %>% fromJSON()
    
    if(is.null(data$events) || length(data$events) == 0) {
      cat("  No games found\n")
      next
    }
    
    cat("  Found", nrow(data$events), "games\n")
    
    # Extract odds from each game
    for(i in 1:nrow(data$events)) {
      event <- data$events[i,]
      
      # Get teams
      competitions <- event$competitions[[1]]
      if(is.null(competitions) || nrow(competitions) == 0) next
      
      comp <- competitions[1,]
      competitors <- comp$competitors[[1]]
      
      if(nrow(competitors) < 2) next
      
      # Home/Away
      home_idx <- which(competitors$homeAway == "home")
      away_idx <- which(competitors$homeAway == "away")
      
      if(length(home_idx) == 0 || length(away_idx) == 0) next
      
      home_team <- competitors$team$displayName[home_idx]
      away_team <- competitors$team$displayName[away_idx]
      
      # Check for odds
      odds <- comp$odds
      
      if(is.null(odds) || length(odds) == 0) next
      
      odds_df <- odds[[1]]
      if(is.null(odds_df) || nrow(odds_df) == 0) next
      
      odds_data <- odds_df[1,]  # First book
      
      spread_home <- NA
      total <- NA
      
      # Extract spread
      if("spread" %in% names(odds_data) && !is.null(odds_data$spread) && !is.na(odds_data$spread)) {
        spread_home <- as.numeric(odds_data$spread)
      }
      
      # Extract total
      if("overUnder" %in% names(odds_data) && !is.null(odds_data$overUnder) && !is.na(odds_data$overUnder)) {
        total <- as.numeric(odds_data$overUnder)
      }
      
      if(!is.na(spread_home) || !is.na(total)) {
        all_odds[[length(all_odds) + 1]] <- data.frame(
          date = date,
          commence_time = event$date,
          home = home_team,
          away = away_team,
          vegas_spread = spread_home,
          vegas_total = total,
          game_id = event$id,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  
  if(length(all_odds) == 0) {
    cat("\n❌ No odds found\n")
    return(NULL)
  }
  
  # Combine and dedupe
  odds_df <- bind_rows(all_odds) %>%
    distinct(game_id, .keep_all = TRUE) %>%
    select(-game_id)
  
  cat("\n✓ Total odds found:", nrow(odds_df), "games\n")
  
  # Show sample
  cat("\nSample lines:\n")
  print(head(odds_df %>% select(away, home, vegas_spread, vegas_total), 10))
  
  return(odds_df)
}

# Test
# odds <- scrape_espn_odds_full()