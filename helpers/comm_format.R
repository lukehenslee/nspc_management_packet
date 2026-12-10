comm_format <- function(df, df_name) {
  # The first part of this function deletes all unwanted columns and rows
  first_date_col <- df %>%
    select(where(~ any(grepl("date", .x, ignore.case = TRUE)) && 
                   any(grepl("^\\d{5}$", as.character(.x))))) %>%
    select(2) %>%
    colnames()
  # Find year columns by looking for the first valid numerical value
  year_cols_info <- sapply(df, function(col) {
    # Convert everything to numeric; text strings will safely become NA
    suppressWarnings(num_vals <- as.numeric(as.character(col)))
    # Remove all NAs (both original NAs and text that failed to convert)
    clean_nums <- na.omit(num_vals)
    # Skip the column if it contains no numbers at all
    if (length(clean_nums) == 0) return(NA)
    # Grab the first actual number that appeared in the column
    first_num <- clean_nums[1]
    if (first_num >= 1963 && first_num <= yr) {
      return(first_num) # Return the exact year found
    }
    return(NA)
  })
  # Filter out non-matching columns
  valid_year_cols <- year_cols_info[!is.na(year_cols_info)]
  # Keep only the FIRST column name for each unique year found
  unique_year_col_names <- names(valid_year_cols)[!duplicated(valid_year_cols)]
  # Combine the date column with your unique year columns
  final_df <- df %>%
    select(all_of(c(first_date_col, unique_year_col_names)))
  # Convert all selected columns to a numeric matrix to easily search for years
  # (Text and NAs will safely become NA)
  numeric_matrix <- suppressWarnings(
    matrix(as.numeric(as.matrix(final_df)), nrow = nrow(final_df))
  )
  # Find the row indices where any value is between 1963 and current year
  matching_rows <- which(rowSums(numeric_matrix >= 1963 & numeric_matrix <= yr, na.rm = TRUE) > 0)
  # Slice the dataframe starting from the first matching row to the end
  if (length(matching_rows) > 0) {
    first_matching_row <- matching_rows[1]
    final_df_sliced <- final_df %>%
      slice(first_matching_row:n())
  } else {
    # Fallback if no matching row is found (keeps original dataframe)
    final_df_sliced <- final_df 
  }
  final_df_sliced_named <- final_df_sliced %>% 
    set_names(as.character(.[1,])) %>% 
    rename(Date = 1) %>% 
    filter(grepl("^\\d{5}$", as.character(Date))) %>% 
    mutate(across(-1, as.double)) %>% # Make sure everything is numeric
    mutate(Date = as.Date(as.numeric(Date), origin = '1899-12-30')) %>% 
    # Remove all columns with no data- especially in SD1, many years of no fishing
    # can mess up historical averages
    select(paste(yr) | where(~ !all(is.na(.x))))
  
  harv <- final_df_sliced_named %>%
    group_by(Date) %>%
    filter(row_number() == 1) %>%
    ungroup() %>% 
    pivot_longer(cols = !'Date',
                 names_to = 'year',
                 values_to = 'harv') %>%
    mutate(date = make_date(year, month(Date), day(Date))) %>%
    select(-c(Date, year))
  
  permits <- final_df_sliced_named %>%
    group_by(Date) %>%
    filter(row_number() == 3) %>%
    ungroup() %>% 
    pivot_longer(cols = !'Date',
                 names_to = 'year',
                 values_to = 'permits') %>%
    mutate(date = make_date(year, month(Date), day(Date))) %>%
    select(-c(Date, year))
  
  hours <- final_df_sliced_named %>%
    group_by(Date) %>%
    filter(row_number() == 4) %>%
    ungroup() %>% 
    pivot_longer(cols = !'Date',
                 names_to = 'year',
                 values_to = 'hours') %>%
    mutate(date = make_date(year, month(Date), day(Date))) %>%
    select(-c(Date, year))
  
  # Combine data 
  comm_all <- list(harv, hours, permits) %>% 
    reduce(full_join, by = 'date')
  
  
  # 1. Clean and compute base metrics once for all years
  comm_base <- comm_all %>% 
    mutate(
      date = as.Date(date),
      year = year(date),
      day_of_year = format(date, "%m-%d"),
      across(c(hours, permits, harv), as.numeric),
      # Note: harv / hours / permits = harv / (hours * permits)
      cpue = if_else(hours > 0 & permits > 0, harv / (hours * permits), NA_real_)
    ) %>% 
    arrange(year, date) %>% 
    group_by(year) %>% 
    mutate(
      cum_cpue = cumsum(replace_na(cpue, 0)),
      cum_harv = cumsum(replace_na(harv, 0)),
      cum_hours = cumsum(replace_na(hours, 0))
    ) %>% 
    ungroup()
  
  # 2. Current year
  comm_current <- comm_base %>% 
    filter(year == yr) %>% 
    select(day_of_year, date, harv, hours, permits, cpue, cum_harv, cum_hours, cum_cpue)
  
  # 3. Historical quantiles
  comm_hist_filtered <- comm_base %>% 
    filter(!grepl('PINK', df_name) | (year %% 2 == yr %% 2)) %>% 
    filter(year < yr) %>% 
    mutate(n = n_distinct(year)) %>% 
    group_by(day_of_year, n) %>% 
    summarise(
      across(
        c(cpue, cum_cpue, cum_harv, cum_hours),
        list(
          q25 = ~quantile(.x, probs = 0.25, na.rm = TRUE),
          q50 = ~quantile(.x, probs = 0.50, na.rm = TRUE),
          q75 = ~quantile(.x, probs = 0.75, na.rm = TRUE)
        ),
        .names = "{.col}_{.fn}"
      ),
      .groups = "drop"
    )
  
  # 4. Recent years wide format
  comm_hist_wide <- comm_base %>% 
    filter(year %in% (yr - 6):yr) %>% 
    pivot_wider(
      id_cols = day_of_year,
      names_from = year,
      values_from = c(harv, cum_harv, hours, cum_hours, cpue, cum_cpue),
      names_glue = "{.value}_{year}",
      names_vary = "slowest"
    )
  
  # 5. Combine all three cleanly
  comm <- list(comm_current, comm_hist_filtered, comm_hist_wide) %>% 
    reduce(full_join, by = "day_of_year") %>% 
    arrange(day_of_year)
  
  return(comm)
}
