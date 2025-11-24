# R/scrape_action_network.R
# Scrape from Action Network - comprehensive odds coverage

library(httr)
library(jsonlite)
library(dplyr)

scrape_action_network <- function(date = Sys.Date()) {
  
  cat("\n")
  cat("═══════════════════════════════════════════════════════════════════════\n")
  cat("           SCRAPING VEGAS LINES FROM ACTION NETWORK                    \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  
  # Action Network API endpoint
  date_str <- format(date, "%Y-%m-%d")
  url <- paste0("https://api.actionnetwork.com/web/v1/scoreboard/ncaab?period=game&bookIds=15,30,283,283,68,1096,1004,69,76,75,123,110&date=", date_str)
  
  cat("Fetching from Action Network...\n")
  cat("Date:", date_str, "\n\n")
  
  response <- GET(
    url,
    add_headers(
      "User-Agent" = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36"
    )
  )
  
  if(status_code(response) != 200) {
    cat("❌ Failed to fetch. Status:", status_code(response), "\n")
    return(NULL)
  }
  
  data <- content(response, "text") %>% fromJSON()
  
  if(is.null(data$games) || length(data$games) == 0) {
    cat("No games found\n")
    return(NULL)
  }
  
  games <- data$games
  cat("Found", nrow(games), "games\n\n")
  
  # Extract odds
  odds_list <- list()
  
  for(i in 1:nrow(games)) {
    game <- games[i,]
    
    # Get team names
    teams <- data$teams[data$teams$id %in% c(game$away_team_id, game$home_team_id),]
    
    if(nrow(teams) < 2) next
    
    away_team <- teams$display_name[teams$id == game$away_team_id]
    home_team <- teams$display_name[teams$id == game$home_team_id]
    
    # Get odds (consensus line)
    odds <- game$odds
    
    if(is.null(odds) || length(odds) == 0) next
    
    spread_home <- NA
    total <- NA
    
    # Try to get consensus or first available book
    if("spread" %in% names(odds) && !is.null(odds$spread)) {
      spread_home <- as.numeric(odds$spread$current$home_line)
    }
    
    if("total" %in% names(odds) && !is.null(odds$total)) {
      total <- as.numeric(odds$total$current$total)
    }
    
    if(!is.na(spread_home) || !is.na(total)) {
      odds_list[[length(odds_list) + 1]] <- data.frame(
        date = date,
        commence_time = game$start_time,
        home = home_team,
        away = away_team,
        vegas_spread = spread_home,
        vegas_total = total,
        stringsAsFactors = FALSE
      )
    }
  }
  
  if(length(odds_list) == 0) {
    cat("No odds extracted\n")
    return(NULL)
  }
  
  odds_df <- bind_rows(odds_list)
  
  cat("✓ Extracted odds for", nrow(odds_df), "games\n")
  
  return(odds_df)
}