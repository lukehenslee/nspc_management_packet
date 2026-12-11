make_esc_tables <- function(esc_list, year = yr, scroll_date = Sys.Date()) {
  
  years <- year:(year - 6)
  past_yrs <- (year - 1):(year - 6)
  
  col_order <- c(
    "date", "esc", "cum_esc",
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
    
    # Match species to base colors
    sp_upper <- toupper(trimws(species_name))
    species_base_col <- case_when(
      grepl("KING|CHINOOK", sp_upper) ~ "#e67e00", # orange
      grepl("CHUM", sp_upper)         ~ "#2b7bba", # blue
      grepl("PINK", sp_upper)         ~ "#d64d8a", # pink
      grepl("COHO", sp_upper)         ~ "#2e8b57", # green
      TRUE                            ~ "#d96b43"  # salmon
    )
    
    species_tint_col <- colorRampPalette(c("#ffffff", species_base_col))(100)[20]
    
    df_clean <- df %>%
      select(any_of(col_order)) %>%
      mutate(date = format(as.Date(date), "%b %d")) %>%
      rename(
        !!paste0("esc_", year) := any_of("esc"),
        !!paste0("cum_esc_", year) := any_of("cum_esc")
      )
    
    present_years <- years[paste0("esc_", years) %in% names(df_clean)]
    cum_cols <- paste0("cum_esc_", present_years)
    
    # Carry the last cumulative value down across missing daily rows
    df_clean <- df_clean %>%
      tidyr::fill(any_of(cum_cols), .direction = "down")
    
    # Sub-column labels ("Daily" and "Cum") under each merged year spanner
    label_list <- list(date = "Date")
    for (y in present_years) {
      label_list[[paste0("esc_", y)]] <- "Daily"
      label_list[[paste0("cum_esc_", y)]] <- "Cum"
    }
    
    custom_css <- gsub("__ID__", tbl_id, "
      .table-responsive:has(#__ID__) { overflow: visible !important; }

      #__ID__ table.gt_table {
        border-collapse: separate !important;
        border-spacing: 0 !important;
      }

      /* Freeze Title + Year Spanners + Daily/Cum headers cleanly with no top gap */
      #__ID__ thead {
        position: sticky !important;
        top: 0 !important;
        z-index: 50 !important;
        background-color: #ffffff !important;
      }
      #__ID__ thead tr,
      #__ID__ thead th {
        position: static !important;
      }

      /* Freeze Date column on the left during horizontal scroll */
      #__ID__ tbody td:first-child {
        position: sticky !important;
        left: 0 !important;
        z-index: 30 !important;
        background-color: #ffffff !important;
        border-right: 1px solid #d3d3d3 !important;
        white-space: nowrap !important;
      }

      /* Target ONLY the rowspan='2' Date header cell so 2026 Daily is untouched */
      #__ID__ th[rowspan='2'] {
        position: sticky !important;
        left: 0 !important;
        z-index: 60 !important;
        background-color: #ffffff !important;
        border-right: 1px solid #d3d3d3 !important;
      }
    ")
    
    tbl <- df_clean %>%
      gt(id = tbl_id) %>%
      tab_header(title = md(paste0("**", table_title, "**"))) %>%
      tab_style(
        style = list(
          cell_fill(color = species_tint_col),
          cell_text(color = "#111111")
        ),
        locations = cells_title(groups = "title")
      ) %>%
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
        data_row.padding = px(4),
        column_labels.padding = px(4)
      ) %>%
      opt_css(css = custom_css)
    
    # Slightly vary the shade across years so adjacent year spanners stay distinct
    n_yrs <- length(present_years)
    year_shades <- colorRampPalette(c(
      species_base_col,
      colorRampPalette(c(species_base_col, "#222222"))(10)[3]
    ))(max(n_yrs, 1))
    
    for (i in seq_along(present_years)) {
      y <- present_years[i]
      hdr_col <- year_shades[i]
      sub_hdr_col <- colorRampPalette(c("#ffffff", hdr_col))(100)[75]
      mid_col <- colorRampPalette(c("#ffffff", species_base_col))(100)[25]
      
      daily_col <- paste0("esc_", y)
      cum_col <- paste0("cum_esc_", y)
      spanner_id <- paste0("spanner_", y)
      
      max_val <- max(df_clean[[daily_col]], na.rm = TRUE)
      if (!is.finite(max_val) || max_val <= 0) max_val <- 1
      
      tbl <- tbl %>%
        # 1. Create the merged Year header across Daily and Cum
        tab_spanner(
          label = as.character(y),
          columns = any_of(c(daily_col, cum_col)),
          id = spanner_id
        ) %>%
        # 2. Style the merged Year spanner cell
        tab_style(
          style = list(
            cell_fill(color = hdr_col),
            cell_text(color = "white", weight = "bold"),
            cell_borders(sides = "right", color = "#ffffff", weight = px(1.5))
          ),
          locations = cells_column_spanners(spanners = spanner_id)
        ) %>%
        # 3. Style the "Daily" and "Cum" sub-header cells slightly lighter
        tab_style(
          style = list(
            cell_fill(color = sub_hdr_col),
            cell_text(color = "white", weight = "bold"),
            cell_borders(sides = "right", color = "#ffffff", weight = px(1))
          ),
          locations = cells_column_labels(columns = any_of(c(daily_col, cum_col)))
        ) %>%
        # 4. Daily column heatmap
        data_color(
          columns = all_of(daily_col),
          fn = function(x) {
            scales::col_numeric(
              palette = c("#ffffff", species_base_col),
              domain = c(0, max_val),
              na.color = "#ffffff"
            )(pmax(x, 0))
          },
          apply_to = "fill",
          autocolor_text = TRUE
        ) %>%
        # 5. Cumulative column tint & right divider border
        tab_style(
          style = list(
            cell_fill(color = mid_col),
            cell_borders(sides = "right", color = "#d3d3d3", weight = px(1.5))
          ),
          locations = cells_body(columns = any_of(cum_col))
        )
    }
    
    target_date <- format(as.Date(scroll_date), "%b %d")
    
    tbl
  })
}

