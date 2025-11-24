# R/kp_ingest_clipboard.R - CORRECT KENPOM STRUCTURE (2024-25)
library(dplyr)
library(readr)
library(stringr)

kp_ingest_clipboard_fixed <- function(save_dir = "data/vendor/kenpom") {
  dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
  
  # Read from clipboard
  sys <- Sys.info()[["sysname"]]
  txt <- if (sys == "Darwin") readLines(pipe("pbpaste")) else readLines("clipboard")
  txt <- txt[nzchar(txt)]
  
  # Find rows with tab characters (data rows)
  tab_rows <- txt[grepl("\t", txt)]
  
  # Remove header rows
  header_patterns <- c("^Rk\t", "^Rank\t", "Strength of Schedule", "^Team\t", "NCSOS")
  for(pattern in header_patterns) {
    tab_rows <- tab_rows[!grepl(pattern, tab_rows, ignore.case = TRUE)]
  }
  
  if(length(tab_rows) == 0) {
    stop("No data rows found. Make sure you copied the full KenPom ratings table from kenpom.com")
  }
  
  message("Found ", length(tab_rows), " data rows")
  
  # Write to temp file
  tmp <- tempfile(fileext = ".tsv")
  writeLines(tab_rows, tmp)
  
  # Read the TSV - KenPom has MANY columns due to ranks
  df <- read.delim(tmp, header = FALSE, sep = "\t", stringsAsFactors = FALSE, 
                   fill = TRUE, quote = "")
  
  message("Imported ", nrow(df), " rows with ", ncol(df), " columns")
  
  if(ncol(df) < 10) {
    message("\nERROR: Not enough columns detected.")
    message("Expected 10+ columns from KenPom, got ", ncol(df))
    message("\nFirst 3 rows of what was imported:")
    print(head(df[,1:min(ncol(df), 10)], 3))
    stop("Column mismatch. Make sure you're copying from kenpom.com, not another site.")
  }
  
  # KenPom 2024-25 actual structure from your paste:
  # Col 1 = Rk, Col 2 = Team, Col 3 = Conf, Col 4 = W-L, Col 5 = NetRtg,
  # Col 6 = ORtg (AdjO), Col 7 = ORtg Rank,
  # Col 8 = DRtg (AdjD), Col 9 = DRtg Rank,  
  # Col 10 = AdjT (Tempo), Col 11 = AdjT Rank
  
  out <- data.frame(
    rank = df[[1]],
    team = df[[2]],
    conf = df[[3]],
    record = df[[4]],
    net_rtg = df[[5]],
    adj_o = df[[6]],
    adj_o_rank = df[[7]],
    adj_d = df[[8]],
    adj_d_rank = df[[9]],
    adj_t = df[[10]],
    adj_t_rank = df[[11]],
    stringsAsFactors = FALSE
  )
  
  # Clean and convert
  out <- out %>%
    mutate(
      # Clean team names
      team = str_squish(team),
      # Remove any trailing numbers or special chars
      team = str_remove(team, "\\s+\\d+$"),
      # Convert stats to numeric, removing any commas
      adj_o = as.numeric(str_replace_all(adj_o, ",", "")),
      adj_d = as.numeric(str_replace_all(adj_d, ",", "")),
      adj_t = as.numeric(str_replace_all(adj_t, ",", "")),
      # Home court advantage (updated for 2024-25 season)
      hca_pp100 = 3.5
    ) %>%
    # Keep only rows with valid data
    filter(
      !is.na(team),
      nzchar(team),
      !is.na(adj_o),
      !is.na(adj_d),
      !is.na(adj_t),
      # Filter out any non-numeric team names (like "Rk" if it snuck through)
      !grepl("^\\d+$", team)
    ) %>%
    # Select final columns
    select(team, adj_o, adj_d, adj_t, hca_pp100)
  
  # Validation checks
  message("\n=== VALIDATION ===")
  
  if(nrow(out) < 300) {
    warning("Only found ", nrow(out), " valid teams. Expected ~365 for all D1.")
  } else {
    message("✓ Found ", nrow(out), " teams (expected ~365)")
  }
  
  # Check for reasonable stat ranges
  issues <- c()
  if(any(out$adj_o < 75 | out$adj_o > 135, na.rm = TRUE)) {
    issues <- c(issues, "AdjO values look suspicious (expected 80-130)")
  }
  if(any(out$adj_d < 75 | out$adj_d > 135, na.rm = TRUE)) {
    issues <- c(issues, "AdjD values look suspicious (expected 80-130)")  
  }
  if(any(out$adj_t < 55 | out$adj_t > 85, na.rm = TRUE)) {
    issues <- c(issues, "AdjT values look suspicious (expected 60-80)")
  }
  
  if(length(issues) > 0) {
    warning("Data validation issues:\n  ", paste(issues, collapse = "\n  "))
  } else {
    message("✓ All stats in reasonable ranges")
  }
  
  # Save
  f <- file.path(save_dir, paste0(Sys.Date(), "_teams.csv"))
  write_csv(out, f)
  
  message("\n=== SUCCESS ===")
  message("✓ Saved KenPom snapshot: ", basename(f))
  message("  Location: ", normalizePath(f, mustWork = FALSE))
  message("  Teams: ", nrow(out))
  message("  Date: ", Sys.Date())
  
  message("\n=== TOP 10 TEAMS ===")
  top10 <- out %>%
    mutate(adj_em = adj_o - adj_d) %>%
    arrange(desc(adj_em)) %>%
    head(10)
  print(top10)
  
  message("\n=== STAT RANGES ===")
  message("  AdjO: ", round(min(out$adj_o), 1), " to ", round(max(out$adj_o), 1))
  message("  AdjD: ", round(min(out$adj_d), 1), " to ", round(max(out$adj_d), 1))
  message("  AdjT: ", round(min(out$adj_t), 1), " to ", round(max(out$adj_t), 1))
  
  invisible(f)
}

# Helper: Debug clipboard contents
debug_clipboard <- function() {
  sys <- Sys.info()[["sysname"]]
  txt <- if (sys == "Darwin") readLines(pipe("pbpaste")) else readLines("clipboard")
  txt <- txt[nzchar(txt)]
  tab_rows <- txt[grepl("\t", txt)]
  
  if(length(tab_rows) == 0) {
    message("❌ No tab-delimited data found in clipboard!")
    message("Make sure you selected and copied the full KenPom table.")
    return(invisible(NULL))
  }
  
  tmp <- tempfile(fileext = ".tsv")
  writeLines(tab_rows, tmp)
  df <- read.delim(tmp, header = FALSE, sep = "\t", stringsAsFactors = FALSE, fill = TRUE)
  
  message("=== CLIPBOARD CONTENTS ===")
  message("  Rows: ", nrow(df))
  message("  Columns: ", ncol(df))
  
  message("\n=== FIRST 3 ROWS (first 12 columns) ===")
  print(df[1:min(3, nrow(df)), 1:min(12, ncol(df))])
  
  if(ncol(df) >= 10) {
    message("\n=== KEY COLUMNS CHECK ===")
    message("  Col 1 (Rank): ", paste(head(df[[1]], 5), collapse = ", "))
    message("  Col 2 (Team): ", paste(head(df[[2]], 5), collapse = ", "))
    message("  Col 6 (ORtg/AdjO): ", paste(head(df[[6]], 5), collapse = ", "))
    message("  Col 8 (DRtg/AdjD): ", paste(head(df[[8]], 5), collapse = ", "))
    message("  Col 10 (AdjT): ", paste(head(df[[10]], 5), collapse = ", "))
    
    # Check if these look like the right values
    if(all(is.na(as.numeric(df[[2]][1:5])))) {
      message("\n✓ Col 2 contains team names (good!)")
    } else {
      message("\n⚠ Col 2 might not be team names")
    }
    
    adj_o_vals <- as.numeric(df[[6]][1:5])
    if(any(!is.na(adj_o_vals) & adj_o_vals > 80 & adj_o_vals < 130)) {
      message("✓ Col 6 looks like AdjO (good!)")
    } else {
      message("⚠ Col 6 might not be AdjO")
    }
  }
  
  invisible(df)
}