# R/schedule_espn.R - IMPROVED VERSION
# This version uses the conference group method to get ALL D1 games

library(hoopR)
library(dplyr)
library(readr)
library(stringr)
library(lubridate)
library(purrr)
library(tidyr)
library(rvest)

`%||%` <- function(x,y) if (is.null(x)) y else x

# NEW: ESPN API-style scraper that gets ALL games (like results scraper)
fetch_espn_schedule_complete <- function(date_ymd) {
  date_str <- gsub("-", "", date_ymd)
  groups <- c(50, 51, 52, 53, 54, 55, 56, 57, 58, 59, 60, 100)  # D1 conference groups
  
  all_games <- list()
  
  message("Fetching complete schedule for ", date_ymd, " via ESPN groups...")
  
  for(group in groups) {
    url <- paste0("https://www.espn.com/mens-college-basketball/scoreboard/_/group/", 
                  group, "/date/", date_str)
    
    tryCatch({
      page <- read_html(url)
      
      # Get team names
      teams <- page %>% 
        html_nodes(".ScoreCell__TeamName, .Scoreboard__TeamName") %>% 
        html_text(trim = TRUE)
      teams <- teams[nzchar(teams)]
      
      # Get game IDs if available
      game_nodes <- page %>% html_nodes("[data-gameid]")
      game_ids <- game_nodes %>% html_attr("data-gameid")
      
      if(length(teams) >= 2) {
        n_pairs <- floor(length(teams) / 2)
        
        if(n_pairs > 0) {
          game_data <- tibble(
            game_id = if(length(game_ids) >= n_pairs) game_ids[1:n_pairs] else NA_character_,
            date = as.Date(date_ymd),
            away_espn = teams[seq(1, length(teams), 2)][1:n_pairs],
            home_espn = teams[seq(2, length(teams), 2)][1:n_pairs],
            is_neutral = 0L
          )
          
          all_games[[length(all_games) + 1]] <- game_data
          if(nrow(game_data) > 0) {
            message("  Group ", group, ": found ", nrow(game_data), " games")
          }
        }
      }
      
      Sys.sleep(0.3)  # Be polite to ESPN
      
    }, error = function(e) {
      # Silently continue if group doesn't exist
    })
  }
  
  if(length(all_games) > 0) {
    combined <- bind_rows(all_games) %>%
      distinct(away_espn, home_espn, .keep_all = TRUE)  # Remove duplicates
    
    message("Total games found: ", nrow(combined))
    return(combined)
  }
  
  return(tibble())
}

# 1) Primary: hoopR (ESPN wrapper) - keep as backup
fetch_espn_schedule_hoopr <- function(date_ymd) {
  date_int <- as.integer(gsub("-", "", date_ymd))
  message("Fetching schedule for ", date_ymd, " via hoopR/ESPN...")
  df <- tryCatch(hoopR::espn_mbb_scoreboard(date = date_int), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0) return(tibble())
  
  nm <- names(df)
  if (all(c("game_id","date","home_team","away_team") %in% nm)) {
    return(df %>%
             transmute(
               game_id   = as.character(game_id),
               date      = as.Date(date),
               home_espn = as.character(home_team),
               away_espn = as.character(away_team),
               is_neutral = as.integer(ifelse("neutral_site" %in% nm, !!rlang::sym("neutral_site"), 0L))
             ))
  }
  if (all(c("id","date","competitions") %in% nm)) {
    return(df %>%
             select(game_id = id, date, competitions) %>%
             mutate(date = as.Date(substr(as.character(date), 1, 10))) %>%
             mutate(tmp = purrr::map(competitions, ~{
               comp <- .x[[1]]
               if (is.null(comp)) return(tibble(home_espn=NA, away_espn=NA, is_neutral=0L))
               comps <- comp$competitors
               ha <- vapply(comps, function(z) z$homeAway %||% "", "")
               home <- comps[[which(ha=="home")]]
               away <- comps[[which(ha=="away")]]
               tibble(
                 home_espn = home$team$displayName %||% NA_character_,
                 away_espn = away$team$displayName %||% NA_character_,
                 is_neutral = as.integer(isTRUE(comp$neutralSite))
               )
             })) %>%
             tidyr::unnest(tmp) %>%
             select(game_id, date, home_espn, away_espn, is_neutral))
  }
  tibble()
}

# 2) Fallback A: ESPN HTML scoreboard (simple - only gets main page)
fetch_espn_schedule_html <- function(date_ymd) {
  message("Trying simple ESPN HTML scoreboard...")
  d <- gsub("-", "", date_ymd)
  url <- sprintf("https://www.espn.com/mens-college-basketball/scoreboard/_/date/%s", d)
  pg <- tryCatch(read_html(url), error = function(e) NULL)
  if (is.null(pg)) return(tibble())
  
  nodes <- html_elements(pg, ".ScoreCell__TeamName, .ScoreboardScoreCell__TeamName, .Scoreboard__TeamName, .TeamName")
  team_names <- nodes %>% html_text2() %>% str_squish()
  team_names <- team_names[nzchar(team_names)]
  
  game_nodes <- html_elements(pg, "[data-gameid]")
  game_ids <- game_nodes %>% html_attr("data-gameid") %>% unique()
  
  n_pairs <- floor(length(team_names) / 2)
  if (n_pairs == 0) return(tibble())
  
  mat <- matrix(team_names[1:(2*n_pairs)], ncol = 2, byrow = TRUE)
  tibble(
    game_id = if (length(game_ids) >= n_pairs) game_ids[seq_len(n_pairs)] else NA_character_,
    date = as.Date(date_ymd),
    away_espn = mat[,1],
    home_espn = mat[,2],
    is_neutral = 0L
  ) %>% distinct(home_espn, away_espn, .keep_all = TRUE)
}

# 3) Fallback B: NCAA.com HTML (last resort)
fetch_ncaa_schedule_html <- function(date_ymd) {
  message("Trying NCAA.com scoreboard fallback...")
  d <- gsub("-", "", date_ymd)
  url <- sprintf("https://www.ncaa.com/scoreboard/basketball-men/d1/%s", d)
  pg <- tryCatch(read_html(url), error = function(e) NULL)
  if (is.null(pg)) return(tibble())
  
  nodes <- html_elements(pg, ".gamePod-game-team-name, .gamePod-link, .gamePod-game-team")
  names_vec <- nodes %>% html_text2() %>% str_squish()
  names_vec <- names_vec[nzchar(names_vec)]
  
  n_pairs <- floor(length(names_vec) / 2)
  if (n_pairs == 0) return(tibble())
  
  mat <- matrix(names_vec[1:(n_pairs*2)], ncol=2, byrow=TRUE)
  tibble(
    game_id = NA_character_,
    date = as.Date(date_ymd),
    away_espn = mat[,1],
    home_espn = mat[,2],
    is_neutral = 0L
  ) %>% distinct(home_espn, away_espn, .keep_all = TRUE)
}

# UPDATED: Unified getter - try complete scraper FIRST
fetch_espn_schedule <- function(date_ymd) {
  # Try the complete conference-group method first (best coverage)
  d1 <- fetch_espn_schedule_complete(date_ymd)
  if (nrow(d1) > 0) return(d1)
  
  # Fall back to hoopR
  d2 <- fetch_espn_schedule_hoopr(date_ymd)
  if (nrow(d2) > 0) return(d2)
  
  # Fall back to simple HTML
  d3 <- fetch_espn_schedule_html(date_ymd)
  if (nrow(d3) > 0) return(d3)
  
  # Last resort: NCAA.com
  d4 <- fetch_ncaa_schedule_html(date_ymd)
  d4
}

# Crosswalk + write schedule
build_schedule_for_date <- function(date_ymd,
                                    xwalk_path = "data/xwalk/espn_to_kp.csv",
                                    out_path   = "data/games/schedule.csv") {
  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  raw <- fetch_espn_schedule(date_ymd)
  
  if (nrow(raw) == 0) {
    write_csv(raw, out_path)
    message("No Division I games found for ", date_ymd, ". Wrote empty schedule.")
    return(raw)
  }
  
  if (!file.exists(xwalk_path)) {
    dir.create(dirname(xwalk_path), recursive = TRUE, showWarnings = FALSE)
    seed <- tibble(espn = sort(unique(c(raw$home_espn, raw$away_espn))), kp = NA_character_)
    write_csv(seed, xwalk_path)
    stop("Created crosswalk at ", xwalk_path, ". Fill 'kp' (KenPom names) or run the auto-fill helper, then rerun.")
  }
  
  xw <- read_csv(xwalk_path, show_col_types = FALSE) %>%
    mutate(across(everything(), ~ str_squish(as.character(.x)))) %>%
    distinct()
  
  map_to_kp <- function(nm) {
    row <- xw %>% filter(espn == nm) %>% slice_head(n=1)
    if (nrow(row) == 0 || is.na(row$kp)) return(NA_character_)
    row$kp[[1]]
  }
  
  sched <- raw %>%
    mutate(
      home = vapply(home_espn, map_to_kp, character(1)),
      away = vapply(away_espn, map_to_kp, character(1))
    ) %>%
    transmute(
      game_id = game_id,
      date    = as.character(date),
      home    = home,
      away    = away,
      is_neutral = is_neutral
    )
  
  missing <- unique(c(sched$home[is.na(sched$home)], sched$away[is.na(sched$away)]))
  if (length(missing) > 0) {
    # Auto-add missing teams to crosswalk
    message("Found ", length(missing), " unmapped teams. Auto-adding them...")
    
    # Get ESPN names for these missing teams
    missing_espn <- raw %>%
      filter(map_to_kp(home_espn) %in% missing | map_to_kp(away_espn) %in% missing) %>%
      select(home_espn, away_espn) %>%
      pivot_longer(everything()) %>%
      pull(value) %>%
      unique()
    
    missing_espn <- missing_espn[!missing_espn %in% xw$espn]
    
    if(length(missing_espn) > 0) {
      new_teams <- tibble(espn = missing_espn, kp = missing_espn)
      updated_xw <- bind_rows(xw, new_teams) %>% distinct(espn, .keep_all = TRUE)
      write_csv(updated_xw, xwalk_path)
      message("Added ", nrow(new_teams), " teams to crosswalk. Retrying...")
      
      # Retry the mapping
      return(build_schedule_for_date(date_ymd, xwalk_path, out_path))
    }
  }
  
  write_csv(sched, out_path)
  message("Saved schedule for ", date_ymd, " with ", nrow(sched), " games.")
  sched
}