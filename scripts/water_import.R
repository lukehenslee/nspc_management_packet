library(readxl)
library(tidyverse)
library(furrr)

# # --- HELPER FUNCTIONS ---
# 
# extract_two_cols <- function(df, keyword, prefix) {
#   top_df <- df[1:min(10, nrow(df)), , drop = FALSE]
#   hits <- which(apply(top_df, 2, function(col) str_detect(col, regex(keyword, ignore_case = TRUE))), arr.ind = TRUE)
#   if (nrow(hits) == 0) return(NULL)
#   
#   hits_df <- as_tibble(hits) %>%
#     group_by(col) %>%
#     summarise(row = max(row), .groups = "drop") %>%
#     arrange(col) %>%
#     slice_head(n = 2)
#   
#   labels <- c("8am", "8pm")
#   
#   map(seq_len(nrow(hits_df)), function(i) {
#     r <- hits_df$row[i]
#     c <- hits_df$col[i]
#     if (r >= nrow(df)) return(NULL)
#     
#     col_name <- paste0(prefix, "_", labels[i])
#     
#     tibble(
#       row_id = (r + 1):nrow(df),
#       !!col_name := as.character(df[[c]][(r + 1):nrow(df)])
#     )
#   }) %>% compact()
# }
# 
# read_escapement_sheets <- function(file_path, orig_path) {
#   available_sheets <- tryCatch(
#     excel_sheets(file_path),
#     error = function(e) {
#       warning("Skipping unreadable Excel file: ", basename(file_path), " (", e$message, ")")
#       return(character(0))
#     }
#   )
#   if (length(available_sheets) == 0) return(NULL)
#   
#   target_sheets <- available_sheets[str_detect(available_sheets, regex("datasheet", ignore_case = TRUE))]
#   if (length(target_sheets) == 0) {
#     target_sheets <- available_sheets[str_detect(available_sheets, regex("raw data", ignore_case = TRUE))]
#   }
#   if (length(target_sheets) == 0) return(NULL)
#   
#   # Use original Q: drive path to preserve subfolder year names after local temp copy
#   folder_year <- coalesce(
#     str_extract(basename(orig_path), "(?<!\\d)20(0[1-9]|1[0-9]|2[0-6])(?!\\d)"),
#     str_extract(dirname(orig_path), "(?<!\\d|-)20(0[1-9]|1[0-9]|2[0-6])(?!\\d|-)")
#   )
#   
#   map_dfr(target_sheets, function(sheet_name) {
#     raw_df <- read_excel(file_path, sheet = sheet_name, col_names = FALSE, col_types = "text")
#     if (nrow(raw_df) == 0) return(NULL)
#     
#     date_col   <- extract_two_cols(raw_df, "day-month|\\bdate\\b", "raw_date")
#     temp_cols  <- extract_two_cols(raw_df, "C°|°C|temp", "temp")
#     depth_cols <- extract_two_cols(raw_df, "depth|gauge|stage", "depth")
#     
#     all_cols <- c(date_col, temp_cols, depth_cols)
#     if (length(all_cols) == 0) return(NULL)
#     
#     reduce(all_cols, full_join, by = "row_id") %>%
#       select(-row_id) %>%
#       mutate(
#         source_file  = basename(orig_path),
#         source_sheet = sheet_name,
#         year         = folder_year,
#         .before      = 1
#       )
#   })
# }
# 
# clean_water_data <- function(raw_water_data) {
#   if (is.null(raw_water_data) || nrow(raw_water_data) == 0) return(tibble())
#   
#   target_rivers <- c("Eldorado", "Kwiniuk", "Niukluk", "Nome", "North", "Pilgrim", "Shaktoolik", "Snake", "Ungalik")
#   
#   raw_water_data %>%
#     mutate(
#       river = str_extract(
#         str_remove_all(source_file, "\\s+"), 
#         regex(paste(target_rivers, collapse = "|"), ignore_case = TRUE)
#       ) %>% str_to_title(),
#       
#       is_serial  = str_detect(raw_date_8am, "^\\d{5}$"),
#       serial_num = suppressWarnings(as.numeric(raw_date_8am)),
#       date_str   = ifelse(!is_serial & !is.na(raw_date_8am) & !str_detect(raw_date_8am, "\\d{4}"),
#                           paste(raw_date_8am, year), raw_date_8am),
#       date = case_when(
#         is_serial ~ as.Date(serial_num, origin = "1899-12-30"),
#         TRUE      ~ as.Date(parse_date_time(date_str, orders = c("dmy", "mdy", "ymd"), quiet = TRUE))
#       ),
#       date = if_else(!is.na(year) & !is.na(date), `year<-`(date, as.integer(year)), date)
#     ) %>%
#     filter(!is.na(river), !is.na(date)) %>%
#     mutate(
#       across(starts_with("temp_"), ~ {
#         val <- suppressWarnings(as.numeric(.))
#         if_else(val < 0 | val > 30, NA_real_, val)
#       }),
#       across(starts_with("depth_"), ~ {
#         val <- suppressWarnings(as.numeric(.))
#         if_else(val <= 0 | val > 500, NA_real_, val)
#       })
#     ) %>%
#     select(source_file, river, year, date, temp_8am, temp_8pm, depth_8am, depth_8pm)
# }
# 
# # Reusable builder matching your local temp copy + furrr parallel pattern
# build_water_cache <- function(remote_files, cache_file, label) {
#   dir.create("cache", showWarnings = FALSE)
#   latest_edit <- max(file.mtime(remote_files), na.rm = TRUE)
#   use_cache   <- FALSE
#   
#   if (file.exists(cache_file) && file.mtime(cache_file) > latest_edit) {
#     cached_water <- readRDS(cache_file)
#     
#     if (is.data.frame(cached_water) && nrow(cached_water) > 0) {
#       message("Loading prepped ", label, " water data from fast .rds cache...")
#       return(cached_water)
#     }
#   }
#   
#   message("New or updated files detected. Importing ", label, " water data...")
#   
#   # Copy Excel files to local temp directory with unique prefixes to avoid subfolder name collisions
#   local_dir <- file.path(tempdir(), paste0("water_import_", gsub("[^a-zA-Z0-9]", "_", label)))
#   if (dir.exists(local_dir)) unlink(local_dir, recursive = TRUE)
#   dir.create(local_dir, showWarnings = FALSE)
#   
#   local_paths <- file.path(local_dir, paste0(seq_along(remote_files), "_", basename(remote_files)))
#   file.copy(remote_files, local_paths, overwrite = TRUE)
#   
#   # Keep only valid, non-empty Excel files
#   valid_idx   <- file.exists(local_paths) & file.size(local_paths) > 0
#   local_files <- local_paths[valid_idx]
#   orig_files  <- remote_files[valid_idx]
#   
#   # Set up parallel workers (all CPU cores minus 1)
#   plan(multisession, workers = max(1, parallel::detectCores() - 1))
#   
#   raw_water <- future_map2_dfr(
#     local_files,
#     orig_files,
#     read_escapement_sheets,
#     .options = furrr_options(
#       globals  = c("read_escapement_sheets", "extract_two_cols"),
#       packages = c("readxl", "tidyverse")
#     )
#   )
#   
#   # Shut down parallel workers
#   plan(sequential)
#   
#   water_clean <- clean_water_data(raw_water)
#   
#   # Save cleaned water data into the .rds cache
#   saveRDS(water_clean, cache_file)
#   message("Cache updated: ", cache_file)
#   
#   return(water_clean)
# }

# --- MAIN EXECUTION ---

# 1. Point to historical folders (2001-2025) AND target year 'yr' folder
base_dir     <- "Q:/Salmon/ESCAPEMENT- Salmon"
all_folders  <- list.dirs(base_dir, recursive = FALSE, full.names = TRUE)
year_folders <- all_folders[str_detect(
  basename(all_folders), 
  "^(2001-2015|200[1-9]|201[0-9]|202[0-6]) Salmon Escapements"
)]

yr_folder_pattern <- paste0("^", yr, " Salmon Escapements")
yr_folders        <- year_folders[str_detect(basename(year_folders), yr_folder_pattern)]
hist_folders      <- year_folders[!str_detect(basename(year_folders), yr_folder_pattern)]

# 2. Gather remote Excel files for historical archive vs. target year 'yr'
hist_remote_files <- list.files(hist_folders, pattern = "\\.xlsx?$", recursive = TRUE, full.names = TRUE) %>%
  str_subset(pattern = "~\\$", negate = TRUE)

yr_remote_files <- list.files(yr_folders, pattern = "\\.xlsx?$", recursive = TRUE, full.names = TRUE) %>%
  str_subset(pattern = "~\\$", negate = TRUE)

# 3. Load from cache or rebuild from Q: drive independently
hist_cache_file <- file.path("cache", "water_clean_cache_hist.rds")
yr_cache_file   <- file.path("cache", paste0("water_clean_cache_", yr, ".rds"))

hist_water_data <- build_water_cache(hist_remote_files, hist_cache_file, "historical")
yr_water_data   <- build_water_cache(yr_remote_files, yr_cache_file, as.character(yr))

# 4. Combine historical and target year water data
water_data <- bind_rows(hist_water_data, yr_water_data) %>%
  arrange(river, date)

# 5. Format for plotting
processed_water_data <- process_water_data(water_data)
