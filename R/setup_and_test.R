# R/setup_and_test.R
# Setup guide and testing scripts for your CBB model

# ============================================================================
# INITIAL SETUP
# ============================================================================

# 1. Install required packages
install_if_needed <- function() {
  packages <- c("dplyr", "readr", "stringr", "lubridate", "rvest", 
                "httr", "hoopR", "purrr", "tidyr")
  
  new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
  
  if(length(new_packages) > 0) {
    message("Installing packages: ", paste(new_packages, collapse = ", "))
    install.packages(new_packages)
  } else {
    message("All packages already installed!")
  }
}

# 2. Create directory structure
setup_directories <- function() {
  dirs <- c(
    "data/games",
    "data/vendor/kenpom",
    "data/xwalk",
    "outputs",
    "R"
  )
  
  for(dir in dirs) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  }
  
  message("Directory structure created:")
  message(paste("  ", dirs, collapse = "\n"))
}

# 3. Initialize crosswalk file
initialize_crosswalk <- function(xwalk_path = "data/xwalk/espn_to_kp.csv") {
  
  if(file.exists(xwalk_path)) {
    message("Crosswalk already exists at: ", xwalk_path)
    return(invisible(NULL))
  }
  
  # Create starter crosswalk with common teams
  starter <- tibble::tribble(
    ~espn, ~kp,
    "Duke", "Duke",
    "North Carolina", "North Carolina",
    "Kansas", "Kansas",
    "Kentucky", "Kentucky",
    "Gonzaga", "Gonzaga",
    "UConn", "Connecticut",
    "Houston", "Houston",
    "Purdue", "Purdue",
    "Arizona", "Arizona",
    "UCLA", "UCLA",
    "Michigan St.", "Michigan St.",
    "Creighton", "Creighton",
    "Tennessee", "Tennessee",
    "Alabama", "Alabama",
    "Marquette", "Marquette"
  )
  
  write_csv(starter, xwalk_path)
  message("Created starter crosswalk at: ", xwalk_path)
  message("You'll need to add more teams as you encounter them.")
}

# ============================================================================
# TESTING FUNCTIONS
# ============================================================================

# Test 1: Check if you have KenPom data
test_kenpom_data <- function(kp_dir = "data/vendor/kenpom") {
  message("\n=== Testing KenPom Data ===")
  
  files <- list.files(kp_dir, pattern = "_teams\\.csv$", full.names = TRUE)
  
  if(length(files) == 0) {
    message("❌ NO KENPOM DATA FOUND")
    message("Action needed:")
    message("  1. Go to kenpom.com")
    message("  2. Copy the full ratings table (Ctrl+A, then Ctrl+C)")
    message("  3. Run: source('R/kp_ingest_clipboard.R')")
    message("  4. Run: kp_ingest_clipboard_fixed()")
    return(FALSE)
  }
  
  latest <- files[order(file.info(files)$mtime, decreasing = TRUE)[1]]
  kp <- read_csv(latest, show_col_types = FALSE)
  
  message("✓ KenPom data found!")
  message("  File: ", basename(latest))
  message("  Teams: ", nrow(kp))
  message("  Date: ", file.info(latest)$mtime)
  
  # Show sample
  message("\nSample teams:")
  print(head(kp %>% select(team, adj_o, adj_d, adj_t), 3))
  
  return(TRUE)
}

# Test 2: Test schedule scraper
test_schedule_scraper <- function(date = as.character(Sys.Date())) {
  message("\n=== Testing Schedule Scraper ===")
  
  source("R/schedule_espn.R")
  
  tryCatch({
    # Try to fetch without crosswalk requirement
    raw <- fetch_espn_schedule(date)
    
    message("✓ Successfully fetched schedule")
    message("  Date: ", date)
    message("  Games found: ", nrow(raw))
    
    if(nrow(raw) > 0) {
      message("\nSample games:")
      print(head(raw %>% select(date, away_espn, home_espn), 3))
    }
    
    return(TRUE)
  }, error = function(e) {
    message("❌ Schedule scraper failed: ", e$message)
    return(FALSE)
  })
}

# Test 3: Test results scraper
test_results_scraper <- function(date = Sys.Date() - 1) {
  message("\n=== Testing Results Scraper ===")
  
  source("R/workflow_integrated.R")
  
  result <- scrape_espn_api_style(date)
  
  if(is.null(result) || nrow(result) == 0) {
    message("❌ No results found for ", date)
    return(FALSE)
  }
  
  message("✓ Successfully scraped results")
  message("  Date: ", date)
  message("  Games: ", nrow(result))
  
  message("\nSample results:")
  print(head(result, 3))
  
  return(TRUE)
}

# Test 4: Test single game projection
test_projection <- function() {
  message("\n=== Testing Single Game Projection ===")
  
  source("R/cbb_model.R")
  
  # Test with common teams
  tryCatch({
    result <- project_single_game(
      home_team = "Duke",
      away_team = "North Carolina",
      is_neutral = 0
    )
    
    message("\n✓ Projection successful!")
    return(TRUE)
    
  }, error = function(e) {
    message("❌ Projection failed: ", e$message)
    message("Make sure you have KenPom data loaded.")
    return(FALSE)
  })
}

# ============================================================================
# COMPLETE SETUP WIZARD
# ============================================================================

run_setup_wizard <- function() {
  message("\n")
  message(rep("=", 70))
  message("CBB MODEL SETUP WIZARD")
  message(rep("=", 70))
  
  # Step 1: Packages
  message("\n[1/5] Checking packages...")
  install_if_needed()
  
  # Step 2: Directories
  message("\n[2/5] Creating directories...")
  setup_directories()
  
  # Step 3: Crosswalk
  message("\n[3/5] Setting up crosswalk...")
  initialize_crosswalk()
  
  # Step 4: KenPom
  message("\n[4/5] Checking KenPom data...")
  has_kp <- test_kenpom_data()
  
  # Step 5: Test everything
  message("\n[5/5] Running tests...")
  
  tests <- list(
    schedule = test_schedule_scraper(),
    results = test_results_scraper(),
    projection = if(has_kp) test_projection() else FALSE
  )
  
  # Summary
  message("\n")
  message(rep("=", 70))
  message("SETUP SUMMARY")
  message(rep("=", 70))
  
  message("\nTest Results:")
  message("  Schedule scraper: ", if(tests$schedule) "✓" else "❌")
  message("  Results scraper: ", if(tests$results) "✓" else "❌")
  message("  Projection model: ", if(tests$projection) "✓" else "❌")
  
  if(all(unlist(tests))) {
    message("\n✓ ALL TESTS PASSED! You're ready to go.")
    message("\nNext steps:")
    message("  1. Run: source('R/workflow_integrated.R')")
    message("  2. Run: run_today()")
  } else {
    message("\n⚠ Some tests failed. Review the output above.")
    
    if(!has_kp) {
      message("\nMissing KenPom data - this is required!")
      message("  1. Go to kenpom.com")
      message("  2. Copy the ratings table")
      message("  3. Run: source('R/kp_ingest_clipboard.R')")
      message("  4. Run: kp_ingest_clipboard_fixed()")
    }
  }
  
  message("\n", rep("=", 70), "\n")
}

# ============================================================================
# QUICK COMMANDS
# ============================================================================

# Run complete setup
# run_setup_wizard()

# Or test individual components:
# test_kenpom_data()
# test_schedule_scraper()
# test_results_scraper()
# test_projection()