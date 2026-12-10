## Import commercial data ####

# 1. Point to the commercial harvest Excel files on Q: drive
comm_dir <- paste0('Q:/Salmon/COMMERCIAL- salmon/', yr, ' Commercial')

remote_comm_files <- list.files(
  path = comm_dir,
  pattern = '\\.xlsx$',
  full.names = TRUE
) %>% str_subset(pattern = "~\\$", negate = TRUE)

# 2. Check the newest modification time across all commercial Excel files
dir.create("cache", showWarnings = FALSE)
comm_cache_file <- file.path("cache", paste0("comm_clean_cache_", yr, ".rds"))
latest_comm_edit <- max(file.mtime(remote_comm_files), na.rm = TRUE)

# 3. Attempt to load from the .rds cache if it exists and is up-to-date
use_comm_cache <- FALSE

if (file.exists(comm_cache_file) && file.mtime(comm_cache_file) > latest_comm_edit) {
  cached_comm <- readRDS(comm_cache_file)
  
  if (is.list(cached_comm) && length(cached_comm) > 0) {
    message("Loading prepped commercial harvest data from fast .rds cache...")
    comm_list      <- cached_comm
    use_comm_cache <- TRUE
  }
}

# 4. Rebuild cache from Q: drive if needed
if (!use_comm_cache) {
  
  message("New or updated commercial files detected. Copying locally and importing in parallel...")
  
  # Copy Excel files to local temp directory to bypass Q: drive latency
  local_comm_dir <- file.path(tempdir(), "comm_import")
  if (dir.exists(local_comm_dir)) unlink(local_comm_dir, recursive = TRUE)
  dir.create(local_comm_dir, showWarnings = FALSE)
  file.copy(remote_comm_files, local_comm_dir, overwrite = TRUE)
  
  # Keep only valid, non-empty .xlsx files
  local_comm_files <- list.files(local_comm_dir, pattern = '\\.xlsx$', full.names = TRUE)
  local_comm_files <- local_comm_files[file.size(local_comm_files) > 0]
  
  # Set up parallel workers (all CPU cores minus 1)
  plan(multisession, workers = max(1, parallel::detectCores() - 1))
  
  # Order numbers 60:0 descending so multi-digit numbers match before single digits
  to_remove_comm     <- c('333', as.character(60:0), 'SALMONcatch', '_', as.character(yr), '\\.xlsx')
  pattern_regex_comm <- str_c(to_remove_comm, collapse = '|')
  target_sheets_comm <- c('KINGS', 'CHUMS', 'SOCKEYES', 'REDS', 'PINKS', 'COHOS')
  
  # Import and format all sheets in parallel
  comm_list <- future_map(
    local_comm_files,
    function(file) {
      available_sheets <- tryCatch(
        excel_sheets(file),
        error = function(e) {
          warning("Skipping unreadable Excel file: ", basename(file), " (", e$message, ")")
          return(character(0))
        }
      )
      
      matched_sheets <- intersect(target_sheets_comm, available_sheets)
      if (length(matched_sheets) == 0) return(NULL)
      
      clean_file_name <- str_trim(str_remove_all(basename(file), pattern_regex_comm))
      
      matched_sheets %>%
        set_names(~ paste0(clean_file_name, '_', .x)) %>%
        imap(function(sheet, var_name) {
          raw_df <- read_excel(file, sheet = sheet)
          comm_format(raw_df, var_name)
        })
    },
    .options = furrr_options(
      globals  = c("yr", "comm_format", "target_sheets_comm", "pattern_regex_comm"),
      packages = c("readxl", "tidyverse")
    )
  ) %>% list_flatten()
  
  # Shut down parallel workers
  plan(sequential)
  
  # Save comm_list into the .rds cache
  saveRDS(comm_list, comm_cache_file)
  message("Commercial cache updated: ", comm_cache_file)
}
