esc_format <- function(df, df_name) {
  
  # 1. Clean raw dataframe once for both pipelines
  esc_clean <- df %>% 
    setNames(paste0("V", seq_along(.))) %>% 
    select(where(~ any(str_detect(as.character(.), "Date"), na.rm = TRUE) ||
                   any(.x %in% 1981:yr, na.rm = TRUE))) %>% 
    slice((which(.data[[names(.)[1]]] == "Date")[1]):nrow(.)) %>% 
    select(!which(duplicated(unlist(slice(., 1))))) %>% 
    select(where(~ .x[1] %in% c("Date", as.character(1981:yr)))) %>%
    { setNames(.[-1, ], as.character(unlist(.[1, ]))) } %>% 
    filter(grepl("^\\d{5}$", .[[1]])) %>% 
    mutate(across(-1, as.double)) %>% 
    mutate(Date = as.Date(as.numeric(Date), origin = '1899-12-30')) %>% 
    pivot_longer(cols = !'Date',
                 names_to = 'year',
                 values_to = 'esc') %>% 
    mutate(date = make_date(year, month(Date), day(Date))) %>% 
    select(-Date) %>% 
    arrange(date)
  
  # 2. Current & parent years
  esc_current <- esc_clean %>% 
    group_by(year) %>% 
    mutate(cum_esc = ifelse(is.na(esc), NA, cumsum(replace_na(esc, 0)))) %>% 
    ungroup() %>% 
    mutate(day_of_year = format(date, "%m-%d")) %>%
    select(-date) %>% 
    filter(year %in% c((yr-6):yr)) %>% 
    pivot_wider(
      id_cols = day_of_year,
      names_from = year,
      values_from = c(esc, cum_esc),
      names_glue = "{.value}_{year}"
    ) 
  
  # 3. Historical stats
  esc_hist_filtered <- esc_clean %>% 
    group_by(year) %>% 
    mutate(cum_esc = cumsum(replace_na(esc, 0))) %>% 
    ungroup() %>% 
    filter(!grepl("PINK", df_name) | (year(date) %% 2 == yr %% 2)) %>% 
    filter(year(date) < yr) %>% 
    group_by(day_of_year = format(date, "%m-%d")) %>%
    mutate(avg_esc = mean(esc, na.rm = TRUE),
           q25 = quantile(esc, probs = 0.25, na.rm = TRUE),
           q50 = quantile(esc, probs = 0.50, na.rm = TRUE),
           q75 = quantile(esc, probs = 0.75, na.rm = TRUE),
           cum_q25 = quantile(cum_esc, probs = 0.25, na.rm = TRUE), 
           cum_q50 = quantile(cum_esc, probs = 0.50, na.rm = TRUE), 
           cum_q75 = quantile(cum_esc, probs = 0.75, na.rm = TRUE),
           min_esc = min(cum_esc, na.rm = T),
           max_esc = max(cum_esc, na.rm = T), 
           n = length(unique(year))
    ) %>%
    ungroup() %>%
    distinct(day_of_year, .keep_all = T) %>% 
    select(-c(year, esc, cum_esc)) 
  
  esc <- left_join(esc_current, esc_hist_filtered, by = 'day_of_year') %>% 
    rename_with(~ 'esc', .cols = paste0("esc_", yr)) %>% 
    rename_with(~ 'cum_esc', .cols = paste0("cum_esc_", yr)) %>% 
    select(-day_of_year)
  
  return(esc)
}
