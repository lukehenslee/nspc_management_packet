library(htmltools)

make_esc_tables <- function(esc_list, year = yr, scroll_date = Sys.Date()) {
  
  years <- year:(yr - 6)
  past_yrs <- (year - 1):(year - 6)
  
  year_colors <- setNames(
    c("#1f77b4", "#ff7f0e", "#2ca02c", "#9467bd", "#d62728", "#17becf", "#8c564b"),
    as.character(years)
  )
  
  col_order <- c(
    "date",
    "esc", "cum_esc",
    as.vector(rbind(paste0("esc_", past_yrs), paste0("cum_esc_", past_yrs)))
  )
  
  imap(esc_list, function(df, name) {
    
    tbl_id <- paste0("esc_tbl_", gsub("[^A-Za-z0-9]", "_", name))
    
    parts <- strsplit(name, "_", fixed = TRUE)[[1]]
    project_name <- parts[1]
    species_name <- if (length(parts) > 1) paste(parts[-1], collapse = " ") else ""
    table_title <- if (nzchar(species_name)) {
      paste0(project_name, " — ", species_name)
    } else {
      project_name
    }
    
    df_clean <- df %>%
      select(any_of(col_order)) %>%
      mutate(date = format(as.Date(date), "%b %d")) %>%
      rename(
        !!paste0("esc_", yr) := any_of("esc"),
        !!paste0("cum_esc_", yr) := any_of("cum_esc")
      )
    
    present_years <- years[paste0("esc_", years) %in% names(df_clean)]
    cum_cols <- paste0("cum_esc_", present_years)
    
    # Carry the last cumulative value down across missing daily rows
    df_clean <- df_clean %>%
      tidyr::fill(any_of(cum_cols), .direction = "down")
    
    label_list <- list(date = "Date")
    for (y in present_years) {
      label_list[[paste0("esc_", y)]] <- html(paste0(y, "<br>Daily"))
      label_list[[paste0("cum_esc_", y)]] <- html(paste0(y, "<br>Cum"))
    }
    
    tbl <- df_clean %>%
      gt(id = tbl_id) %>%
      tab_header(title = md(paste0("**", table_title, "**"))) %>%
      cols_label(.list = label_list) %>%
      fmt_number(columns = -date, decimals = 0) %>%
      sub_missing(missing_text = "") %>%
      tab_options(
        container.height = px(400),
        container.overflow.y = TRUE,
        container.overflow.x = TRUE,
        table.font.size = px(12),
        heading.title.font.size = px(15),
        heading.padding = px(6),
        data_row.padding = px(4)
      ) %>%
      opt_css(
        css = sprintf("
          .table-responsive:has(#%s) {
            overflow: visible !important;
          }
          /* Freeze Title + Year/Daily/Cum headers at top */
          #%s thead {
            position: sticky !important;
            top: 0 !important;
            z-index: 50 !important;
          }
          #%s thead tr,
          #%s thead th {
            position: static !important;
          }
          #%s tr.gt_heading th {
            background-color: #ffffff !important;
          }
          /* Freeze Date column on the left during horizontal scroll */
          #%s tbody td:first-child {
            position: sticky !important;
            left: 0 !important;
            z-index: 30 !important;
            background-color: #ffffff !important;
            border-right: 1px solid #d3d3d3 !important;
            white-space: nowrap !important;
          }
          /* Keep top-left 'Date' header cell locked on both axes above everything */
          #%s tr.gt_col_headings th:first-child {
            position: sticky !important;
            left: 0 !important;
            z-index: 60 !important;
            background-color: #ffffff !important;
            border-right: 1px solid #d3d3d3 !important;
          }
        ", tbl_id, tbl_id, tbl_id, tbl_id, tbl_id, tbl_id, tbl_id)
      )
    
    target_date <- gsub("\\s+", " ", format(as.Date(scroll_date), "%b %e"))
    
    htmltools::div(
      class = "esc-scroll-table",
      `data-scroll-date` = target_date,
      tbl
    )
    for (y in present_years) {
      y_chr <- as.character(y)
      base_col <- year_colors[[y_chr]]
      mid_col <- colorRampPalette(c("#ffffff", base_col))(100)[35]
      
      daily_col <- paste0("esc_", y)
      cum_col <- paste0("cum_esc_", y)
      
      max_val <- max(df_clean[[daily_col]], na.rm = TRUE)
      if (!is.finite(max_val) || max_val <= 0) max_val <- 1
      
      tbl <- tbl %>%
        tab_style(
          style = list(
            cell_fill(color = base_col),
            cell_text(color = "white", weight = "bold")
          ),
          locations = cells_column_labels(columns = any_of(c(daily_col, cum_col)))
        ) %>%
        data_color(
          columns = all_of(daily_col),
          fn = function(x) {
            scales::col_numeric(
              palette = c("#ffffff", base_col),
              domain = c(0, max_val),
              na.color = "#ffffff"
            )(pmax(x, 0))
          },
          apply_to = "fill",
          autocolor_text = TRUE
        ) %>%
        tab_style(
          style = list(
            cell_fill(color = mid_col),
            cell_borders(sides = "right", color = "#d3d3d3", weight = px(1.5))
          ),
          locations = cells_body(columns = any_of(cum_col))
        )
    }
    
    tbl
  })
}
