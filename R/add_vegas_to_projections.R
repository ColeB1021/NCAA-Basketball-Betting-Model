# R/add_vegas_to_projections.R
# Simple script: Add Vegas lines to existing projections.csv

library(dplyr)
library(readr)

cat("\n")
cat("═══════════════════════════════════════════════════════════════════════\n")
cat("            ADDING VEGAS LINES TO EXISTING PROJECTIONS                 \n")
cat("═══════════════════════════════════════════════════════════════════════\n\n")

# ============================================================================
# STEP 1: Load existing projections
# ============================================================================

if(!file.exists("outputs/projections.csv")) {
  stop("❌ No projections.csv found. Run your daily_routine.R first!")
}

model_proj <- read_csv("outputs/projections.csv", show_col_types = FALSE)
cat("✓ Loaded projections:", nrow(model_proj), "games\n\n")

# ============================================================================
# STEP 2: Fetch Vegas lines
# ============================================================================

cat("Fetching Vegas lines from The Odds API...\n")

source("R/scrape_espn_comprehensive.R")

vegas_raw <- scrape_espn_comprehensive()

if(is.null(vegas_raw) || nrow(vegas_raw) == 0) {
  stop("❌ Failed to fetch Vegas lines")
}

cat("Raw API returned:", nrow(vegas_raw), "games\n")

# COMPREHENSIVE team name cleaning function
clean_team_name <- function(name) {
  # Step 1: Remove all common mascots
  name <- gsub(" (Aggies|Anteaters|Aztecs|Badgers|Bears|Bearcats|Beavers|Billikens|Black Knights|Blue Devils|Blue Jays|Bobcats|Boilermakers|Broncos|Bruins|Buckeyes|Buffaloes|Bulldogs|Bulls|Cavaliers|Chanticleers|Chippewas|Colonials|Cougars|Cowboys|Crimson|Crimson Tide|Crusaders|Cyclones|Demon Deacons|Devils|Dolphins|Dons|Dragons|Ducks|Dukes|Eagles|Explorers|Falcons|Fighting Irish|Flames|Flyers|Gaels|Gators|Golden Bears|Golden Eagles|Golden Gophers|Golden Grizzlies|Golden Hurricane|Governors|Great Danes|Green Wave|Greyhounds|Grizzlies|Hawkeyes|Hilltoppers|Hokies|Hornets|Hoosiers|Huskies|Hurricanes|Illini|Jaguars|Jayhawks|Jets|Knights|Lakers|Lancers|Leopards|Lions|Lobos|Lumberjacks|Mastodons|Matadors|Mavericks|Mean Green|Midshipmen|Minutemen|Monarchs|Mountaineers|Musketeers|Mustangs|Nittany Lions|Norse|Orange|Orangemen|Owls|Paladins|Panthers|Patriots|Penguins|Phoenix|Pilots|Pirates|Pioneers|Pride|Purple Eagles|Quakers|Racers|Raiders|Ragin' Cajuns|Rams|Ramblers|Rattlers|Rebels|Red Flash|Red Raiders|Red Storm|Redhawks|Redbirds|Retrievers|Riverhawks|Roadrunners|Rockets|Royals|Running Rebels|Salukis|Scarlet Knights|Seawolves|Seminoles|Shockers|Skyhawks|Sooners|Spartans|Spiders|Stags|Sun Devils|Tar Heels|Terrapins|Terriers|Thunderbirds|Thundering Herd|Tigers|Titans|Tommies|Toreros|Tribe|Tritons|Trojans|Utes|Vandals|Vikings|Volunteers|Warhawks|Warriors|Waves|Wildcats|Wolf Pack|Wolfpack|Wolverines|Yellow Jackets|Zips)$", "", name, ignore.case = TRUE)
  
  # Step 2: Trim whitespace
  name <- trimws(name)
  
  # Step 3: Add period to "St" if missing (to match KenPom format)
  name <- gsub(" St$", " St.", name)
  
  # Step 4: Handle special cases
  name <- case_when(
    name == "NC State" ~ "N.C. State",
    name == "Saint Mary's" ~ "Saint Mary's",
    name == "St. Mary's" ~ "Saint Mary's",
    name == "USC" ~ "Southern California",
    name == "UConn" ~ "Connecticut",
    name == "LSU" ~ "Louisiana St.",
    name == "UCF" ~ "Central Florida",
    name == "SMU" ~ "Southern Methodist",
    name == "TCU" ~ "Texas Christian",
    name == "UNLV" ~ "Nevada Las Vegas",
    name == "UMass" ~ "Massachusetts",
    name == "Miami" ~ "Miami",
    name == "VCU" ~ "VCU",
    name == "UTEP" ~ "Texas El Paso",
    name == "UTSA" ~ "Texas San Antonio",
    name == "UAB" ~ "UAB",
    TRUE ~ name
  )
  
  return(name)
}

# Apply cleaning to Vegas data
vegas <- vegas_raw %>%
  select(home, away, vegas_spread, vegas_total) %>%
  mutate(
    home = clean_team_name(home),
    away = clean_team_name(away)
  )

# Debug output
cat("\nCleaned team names (first 10):\n")
cat("API → Your format:\n")
for(i in 1:min(10, nrow(vegas))) {
  cat(sprintf("  %s → %s\n", vegas_raw$home[i], vegas$home[i]))
}

cat("\n✓ Formatted Vegas lines:", nrow(vegas), "games\n\n")

# ============================================================================
# STEP 3: Merge and calculate edges
# ============================================================================

cat("Calculating edges...\n")

enhanced <- model_proj %>%
  left_join(vegas, by = c("home", "away")) %>%
  mutate(
    # === SPREAD ANALYSIS ===
    model_spread_vegas = -spread,  # Convert to Vegas convention
    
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
    
    # === TOTAL ANALYSIS ===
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
    
    # === TEAM TOTALS ===
    home_team_total = home_score,
    away_team_total = away_score,
    
    # Implied Vegas team totals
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

# ============================================================================
# STEP 4: Summary
# ============================================================================

games_with_vegas <- sum(!is.na(enhanced$vegas_spread))
spread_plays <- sum(enhanced$spread_value %in% c("STRONG", "VALUE", "LEAN"))
total_plays <- sum(enhanced$total_value %in% c("STRONG", "VALUE", "LEAN"))

cat("\n✓ Analysis complete!\n")
cat("  Games matched:", games_with_vegas, "of", nrow(enhanced), "\n")
cat("  Spread opportunities:", spread_plays, "\n")
cat("  Total opportunities:", total_plays, "\n\n")

# ============================================================================
# STEP 5: Save files
# ============================================================================

write_csv(enhanced, "outputs/projections_with_vegas.csv")
cat("✓ Saved: outputs/projections_with_vegas.csv\n")

# Value plays only
value_plays <- enhanced %>%
  filter(spread_value %in% c("STRONG", "VALUE", "LEAN") |
           total_value %in% c("STRONG", "VALUE", "LEAN"))

if(nrow(value_plays) > 0) {
  write_csv(value_plays, paste0("outputs/value_plays_", Sys.Date(), ".csv"))
  cat("✓ Saved: outputs/value_plays_", Sys.Date(), ".csv\n\n", sep = "")
} else {
  cat("  No value plays today\n\n")
}

# ============================================================================
# STEP 6: Display value plays
# ============================================================================

if(nrow(value_plays) > 0) {
  cat("═══════════════════════════════════════════════════════════════════════\n")
  cat("                    TODAY'S VALUE PLAYS                                \n")
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
  
  for(i in 1:nrow(value_plays)) {
    game <- value_plays[i,]
    cat(sprintf("%2d.", i), game$away, "@", game$home, "\n")
    
    # Spread value
    if(game$spread_value != "PASS" && game$spread_value != "NO LINE") {
      cat("    📊 SPREAD:", game$spread_bet, "\n")
      cat("       Model:", sprintf("%+.1f", game$spread),
          "| Vegas:", sprintf("%+.1f", game$vegas_spread),
          "| Edge:", sprintf("%+.1f", game$spread_edge),
          "| Rating:", game$spread_value, "\n")
    }
    
    # Total value
    if(game$total_value != "PASS" && game$total_value != "NO LINE") {
      cat("    📈 TOTAL:", game$total_bet, "\n")
      cat("       Model:", sprintf("%.1f", game$total),
          "| Vegas:", sprintf("%.1f", game$vegas_total),
          "| Edge:", sprintf("%+.1f", game$total_edge),
          "| Rating:", game$total_value, "\n")
    }
    
    # Team totals if significant
    if(!is.na(game$home_team_total_edge) && abs(game$home_team_total_edge) >= 3) {
      cat("       💡", game$home, "team total edge:", 
          sprintf("%+.1f", game$home_team_total_edge), "\n")
    }
    if(!is.na(game$away_team_total_edge) && abs(game$away_team_total_edge) >= 3) {
      cat("       💡", game$away, "team total edge:",
          sprintf("%+.1f", game$away_team_total_edge), "\n")
    }
    
    cat("\n")
  }
  
  cat("═══════════════════════════════════════════════════════════════════════\n\n")
}

cat("✅ DONE! Check outputs/projections_with_vegas.csv for full data\n\n")

invisible(enhanced)