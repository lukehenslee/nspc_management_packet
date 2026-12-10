# 1. Point to the escapement Excel files AND the goals CSV file
esc_dir    <- paste0('Q:/Salmon/ESCAPEMENT- Salmon/', yr, ' Salmon Escapements')
goals_file <- "Q:/Salmon/ESCAPEMENT- Salmon/esc_goals.csv"

remote_files <- list.files(
  path = esc_dir,
  pattern = '\\.xlsx$',
  full.names = TRUE
) %>% str_subset(pattern = "~\\$", negate = TRUE)

# 2. Check the newest modification time across BOTH escapement files and goals.csv
dir.create("cache", showWarnings = FALSE)
cache_file <- file.path("cache", paste0("esc_clean_cache_", yr, ".rds"))
latest_edit <- max(file.mtime(c(remote_files, goals_file)), na.rm = TRUE)

# 3. Attempt to load from the .rds cache if it exists and is up-to-date
use_cache <- FALSE

if (file.exists(cache_file) && file.mtime(cache_file) > latest_edit) {
  cached_esc <- readRDS(cache_file)
  
  # Verify cache contains both non-NULL items before using
  if (is.list(cached_esc) && !is.null(cached_esc$esc_list) && !is.null(cached_esc$goals)) {
    message("Loading prepped escapement data and goals from fast .rds cache...")
    esc_list   <- cached_esc$esc_list
    goals     <- cached_esc$goals
    use_cache <- TRUE
  }
}

# 4. Rebuild cache from Q: drive if needed
if (!use_cache) {
  
  message("New or updated files detected. Importing escapement data and goals...")
  
  # Read goals CSV
  goals <- read_csv(goals_file, show_col_types = FALSE)
  
  # Copy escapement Excel files to local temp directory to bypass Q: drive latency
  local_dir <- file.path(tempdir(), "esc_import")
  if (dir.exists(local_dir)) unlink(local_dir, recursive = TRUE)
  dir.create(local_dir, showWarnings = FALSE)
  file.copy(remote_files, local_dir, overwrite = TRUE)
  
  # Keep only valid, non-empty .xlsx files
  local_files <- list.files(local_dir, pattern = '\\.xlsx$', full.names = TRUE)
  local_files <- local_files[file.size(local_files) > 0]
  
  # Set up parallel workers (all CPU cores minus 1)
  plan(multisession, workers = max(1, parallel::detectCores() - 1))
  
  to_remove     <- c('\\.xlsx', 'Weir', 'Tower', 'River', yr)
  pattern_regex <- str_c(to_remove, collapse = '|')
  target_sheets <- c('KING', 'CHUM', 'SOCKEYE', 'RED', 'PINK', 'COHO')
  
  # Import and format all sheets in parallel
  esc_list <- future_map(
    local_files,
    function(file) {
      available_sheets <- tryCatch(
        excel_sheets(file),
        error = function(e) {
          warning("Skipping unreadable Excel file: ", basename(file), " (", e$message, ")")
          return(character(0))
        }
      )
      
      matched_sheets <- intersect(target_sheets, available_sheets)
      if (length(matched_sheets) == 0) return(NULL)
      
      clean_file_name <- str_trim(str_remove_all(basename(file), pattern_regex))
      
      matched_sheets %>%
        set_names(~ paste0(clean_file_name, '_', .x)) %>%
        imap(function(sheet, var_name) {
          raw_df <- read_excel(file, sheet = sheet)
          esc_format(raw_df, var_name)
        })
    },
    .options = furrr_options(
      globals  = c("yr", "esc_format", "target_sheets", "pattern_regex"),
      packages = c("readxl", "tidyverse")
    )
  ) %>% list_flatten()
  
  # Shut down parallel workers
  plan(sequential)
  
  # Save both esc_list and goals into the .rds cache
  saveRDS(list(esc_list = esc_list, goals = goals), cache_file)
  message("Cache updated: ", cache_file)
}
