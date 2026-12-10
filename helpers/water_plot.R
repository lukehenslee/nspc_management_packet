plot_water_data <- function(processed_data, yr) {
  yr <- as.integer(yr)
  temp_inseason <- processed_data$temp_inseason
  depth_metrics <- processed_data$depth_metrics
  cv_summary    <- processed_data$cv_summary
  
  # Helper for LOESS smoothing across summary columns
  smooth_loess <- function(df, cols, span = 0.25) {
    df %>%
      arrange(dummy_date) %>%
      mutate(
        day_num = as.numeric(dummy_date),
        across(all_of(cols), ~ {
          if (sum(!is.na(.)) >= 6) predict(loess(. ~ day_num, span = span)) else .
        })
      )
  }
  
  # 1. Temp Plots ####
  temp_projects <- sort(unique(temp_inseason$river))
  temp_plots <- temp_projects %>%
    set_names() %>%
    map(function(proj_name) {
      df_sub <- temp_inseason %>% filter(river == proj_name)
      hist_data <- df_sub %>% filter(as.integer(year) < yr)
      n_hist_yrs <- n_distinct(hist_data$year)
      
      hist_summary <- hist_data %>%
        group_by(dummy_date) %>%
        summarise(
          med_temp = median(daily_temp, na.rm = TRUE),
          q25 = quantile(daily_temp, 0.25, na.rm = TRUE),
          q75 = quantile(daily_temp, 0.75, na.rm = TRUE),
          min_temp = min(daily_temp, na.rm = TRUE),
          max_temp = max(daily_temp, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        smooth_loess(c("med_temp", "q25", "q75", "min_temp", "max_temp"))
      
      curr_year <- df_sub %>% filter(as.integer(year) == yr)
      
      p <- ggplot() +
        geom_ribbon(
          data = hist_summary,
          aes(x = dummy_date, ymin = min_temp, ymax = max_temp, fill = "historical range"),
          alpha = 0.25
        ) +
        geom_ribbon(
          data = hist_summary,
          aes(x = dummy_date, ymin = q25, ymax = q75, fill = "historical quartiles"),
          alpha = 0.45
        ) +
        geom_line(
          data = hist_summary,
          aes(x = dummy_date, y = med_temp, color = "historical median"),
          linewidth = 0.9, linetype = "dashed"
        ) +
        scale_x_date(date_breaks = "5 days", date_labels = "%b %d") +
        scale_fill_manual(
          name = NULL,
          values = c("historical range" = "gray75", "historical quartiles" = "gray55")
        ) +
        scale_color_manual(
          name = NULL,
          values = setNames(c("gray20", "#E31A1C"), c("historical median", as.character(yr)))
        ) +
        labs(
          title = paste0(proj_name, " River - ", yr, " inseason water temp vs. historical"),
          subtitle = paste0("Daily mean water temperature (°C) with loess-smoothed historical envelope (n = ", n_hist_yrs, " years)"),
          x = NULL,
          y = "water temperature (°C)"
        ) +
        theme_minimal() +
        theme(
          legend.position = "bottom",
          axis.text.x = element_text(angle = 45, hjust = 1)
        )
      
      if (nrow(curr_year) > 0) {
        curr_year <- curr_year %>%
          complete(dummy_date = seq(min(dummy_date), max(dummy_date), by = "day"))
        
        p <- p +
          geom_line(
            data = curr_year,
            aes(x = dummy_date, y = daily_temp, color = as.character(yr)),
            linewidth = 1.2, na.rm = TRUE
          ) +
          geom_point(
            data = curr_year,
            aes(x = dummy_date, y = daily_temp, color = as.character(yr)),
            size = 2, na.rm = TRUE
          )
      }
      p
    })
  
  # 2. Depth Plot Builders ####
  build_fluctuation_plot <- function(df_sub, proj_name, metric_col, title_suffix, subtitle_txt, y_label) {
    hist_data <- df_sub %>% filter(as.integer(year) < yr)
    n_hist_yrs <- n_distinct(hist_data$year)
    
    hist_summary <- hist_data %>%
      group_by(dummy_date) %>%
      summarise(
        med_dev = median(.data[[metric_col]], na.rm = TRUE),
        q25 = quantile(.data[[metric_col]], 0.25, na.rm = TRUE),
        q75 = quantile(.data[[metric_col]], 0.75, na.rm = TRUE),
        min_dev = min(.data[[metric_col]], na.rm = TRUE),
        max_dev = max(.data[[metric_col]], na.rm = TRUE),
        .groups = "drop"
      ) %>%
      smooth_loess(c("med_dev", "q25", "q75", "min_dev", "max_dev"))
    
    curr_year <- df_sub %>% filter(as.integer(year) == yr)
    if (nrow(curr_year) > 0) {
      curr_year <- curr_year %>%
        complete(dummy_date = seq(min(dummy_date), max(dummy_date), by = "day"))
    }
    
    ggplot() +
      geom_ribbon(
        data = hist_summary,
        aes(x = dummy_date, ymin = min_dev, ymax = max_dev, fill = "historical range"),
        alpha = 0.25
      ) +
      geom_ribbon(
        data = hist_summary,
        aes(x = dummy_date, ymin = q25, ymax = q75, fill = "historical quartiles"),
        alpha = 0.45
      ) +
      geom_hline(yintercept = 0, linetype = "dotted", color = "gray30") +
      geom_line(
        data = hist_summary,
        aes(x = dummy_date, y = med_dev, color = "historical median"),
        linewidth = 0.9, linetype = "dashed"
      ) +
      geom_line(
        data = curr_year,
        aes(x = dummy_date, y = .data[[metric_col]], color = as.character(yr)),
        linewidth = 1.2, na.rm = TRUE
      ) +
      geom_point(
        data = curr_year,
        aes(x = dummy_date, y = .data[[metric_col]], color = as.character(yr)),
        size = 2, na.rm = TRUE
      ) +
      scale_x_date(date_breaks = "5 days", date_labels = "%b %d") +
      scale_fill_manual(
        name = NULL,
        values = c("historical range" = "gray75", "historical quartiles" = "gray55")
      ) +
      scale_color_manual(
        name = NULL,
        values = setNames(c("gray20", "#D95F02"), c("historical median", as.character(yr)))
      ) +
      labs(
        title = paste0(proj_name, " River - ", yr, " ", title_suffix),
        subtitle = paste0(subtitle_txt, ", n = ", n_hist_yrs, " years)"),
        x = NULL,
        y = y_label
      ) +
      theme_minimal() +
      theme(
        legend.position = "bottom",
        axis.text.x = element_text(angle = 45, hjust = 1)
      )
  }
  
  build_cv_plot <- function(df_sub, proj_name, cv_col, title_suffix, subtitle_txt, y_label) {
    hist_mean_cv <- df_sub %>%
      filter(as.integer(year) < yr) %>%
      summarise(mean_val = mean(.data[[cv_col]], na.rm = TRUE)) %>%
      pull(mean_val)
    
    p <- ggplot(df_sub, aes(x = factor(year), y = .data[[cv_col]])) +
      geom_col(fill = "steelblue", width = 0.65) +
      labs(
        title = paste0(proj_name, " River - ", title_suffix),
        subtitle = subtitle_txt,
        x = NULL,
        y = y_label
      ) +
      theme_minimal() +
      theme(
        legend.position = "bottom",
        axis.text.x = element_text(angle = 45, hjust = 1)
      )
    
    if (length(hist_mean_cv) > 0 && is.finite(hist_mean_cv)) {
      p <- p +
        geom_hline(
          aes(
            yintercept = hist_mean_cv,
            linetype = paste0("historical mean (", round(hist_mean_cv, 1), "%)")
          ),
          color = "gray20", linewidth = 0.9
        ) +
        scale_linetype_manual(name = NULL, values = "dashed")
    }
    p
  }
  
  depth_projects <- sort(unique(depth_metrics$river))
  
  fluctuation_5day_plots <- depth_projects %>%
    set_names() %>%
    map(~ build_fluctuation_plot(
      df_sub = filter(depth_metrics, river == .x),
      proj_name = .x,
      metric_col = "pct_dev_5day",
      title_suffix = "Water depth fluctuations (5-Day Opening Anchor)",
      subtitle_txt = "Daily % change relative to each season's first 5 days (historical envelope loess-smoothed",
      y_label = "Change from Opening 5-Day Mean (%)"
    ))
  
  fluctuation_mean_plots <- depth_projects %>%
    set_names() %>%
    map(~ build_fluctuation_plot(
      df_sub = filter(depth_metrics, river == .x),
      proj_name = .x,
      metric_col = "pct_dev_mean",
      title_suffix = "Water depth fluctuations",
      subtitle_txt = "Daily % deviation from each year's seasonal mean \n(historical envelope loess-smoothed",
      y_label = "variation from annual mean (%)"
    ))
  
  cv_5day_plots <- depth_projects %>%
    set_names() %>%
    map(~ build_cv_plot(
      df_sub = filter(cv_summary, river == .x),
      proj_name = .x,
      cv_col = "cv_5day",
      title_suffix = "Water Depth Variability (5-Day Opening Anchor)",
      subtitle_txt = "Season SD relative to opening 5-day baseline depth (%)",
      y_label = "Anchored CV (SD / Opening Baseline %)"
    ))
  
  cv_mean_plots <- depth_projects %>%
    set_names() %>%
    map(~ build_cv_plot(
      df_sub = filter(cv_summary, river == .x),
      proj_name = .x,
      cv_col = "cv_mean",
      title_suffix = "Water depth variability",
      subtitle_txt = "Standard coefficient of variation (Season SD / Season Mean %)",
      y_label = "coefficient of variation (CV %)"
    ))
  
  # 3. Depth + Temp Overlay Plots ####
  all_projects <- sort(unique(c(depth_metrics$river, temp_inseason$river)))
  
  overlaid_plots <- all_projects %>%
    set_names() %>%
    map(function(proj_name) {
      hist_depth_raw <- depth_metrics %>% filter(river == proj_name, as.integer(year) < yr)
      n_depth_yrs <- n_distinct(hist_depth_raw$year)
      
      hist_depth <- hist_depth_raw %>%
        group_by(dummy_date) %>%
        summarise(
          med_d = median(pct_dev_mean, na.rm = TRUE),
          q25_d = quantile(pct_dev_mean, 0.25, na.rm = TRUE),
          q75_d = quantile(pct_dev_mean, 0.75, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        smooth_loess(c("med_d", "q25_d", "q75_d"))
      
      hist_temp_raw <- temp_inseason %>% filter(river == proj_name, as.integer(year) < yr)
      n_temp_yrs <- n_distinct(hist_temp_raw$year)
      
      hist_temp <- hist_temp_raw %>%
        group_by(dummy_date) %>%
        summarise(
          med_t = median(daily_temp, na.rm = TRUE),
          q25_t = quantile(daily_temp, 0.25, na.rm = TRUE),
          q75_t = quantile(daily_temp, 0.75, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        smooth_loess(c("med_t", "q25_t", "q75_t"))
      curr_sub <- depth_metrics %>%
        filter(river == proj_name, as.integer(year) == yr) %>%
        select(dummy_date, pct_dev_mean) %>%
        full_join(
          temp_inseason %>%
            filter(river == proj_name, as.integer(year) == yr) %>%
            select(dummy_date, daily_temp),
          by = "dummy_date"
        )
      if (nrow(curr_sub) > 0) {
        curr_sub <- curr_sub %>%
          complete(dummy_date = seq(min(dummy_date), max(dummy_date), by = "day"))
      }
      depth_rng <- range(c(hist_depth$q25_d, hist_depth$q75_d, curr_sub$pct_dev_mean), na.rm = TRUE)
      temp_rng <- range(c(hist_temp$q25_t, hist_temp$q75_t, curr_sub$daily_temp), na.rm = TRUE)
      if (!all(is.finite(depth_rng))) depth_rng <- c(-50, 50)
      if (!all(is.finite(temp_rng))) temp_rng <- c(0, 20)
      if (diff(temp_rng) == 0) temp_rng <- temp_rng + c(-1, 1)
      scale_factor <- diff(depth_rng) / diff(temp_rng)
      shift_offset <- depth_rng[1] - temp_rng[1] * scale_factor
      hist_temp <- hist_temp %>%
        mutate(
          med_t_scaled = med_t * scale_factor + shift_offset,
          q25_t_scaled = q25_t * scale_factor + shift_offset,
          q75_t_scaled = q75_t * scale_factor + shift_offset
        )
      p <- ggplot() +
        geom_hline(yintercept = 0, linetype = "dotted", color = "gray40") +
        geom_ribbon(
          data = hist_depth,
          aes(x = dummy_date, ymin = q25_d, ymax = q75_d, fill = "historical depth (25th–75th %)"),
          alpha = 0.22
        ) +
        geom_line(
          data = hist_depth,
          aes(x = dummy_date, y = med_d, color = "historical depth median"),
          linetype = "dotted", linewidth = 0.8
        ) +
        geom_ribbon(
          data = hist_temp,
          aes(x = dummy_date, ymin = q25_t_scaled, ymax = q75_t_scaled, fill = "historical temp (25th–75th %)"),
          alpha = 0.20
        ) +
        geom_line(
          data = hist_temp,
          aes(x = dummy_date, y = med_t_scaled, color = "historical temp median"),
          linetype = "dotted", linewidth = 0.8
        ) +
        scale_y_continuous(
          name = "variation from annual mean depth (%)",
          sec.axis = sec_axis(
            transform = ~ (. - shift_offset) / scale_factor,
            name = "water temperature (°C)"
          )
        ) +
        scale_x_date(date_breaks = "5 days", date_labels = "%b %d") +
        scale_fill_manual(
          name = NULL,
          values = c(
            "historical depth (25th–75th %)" = "#1F78B4",
            "historical temp (25th–75th %)" = "#E31A1C"
          )
        ) +
        scale_color_manual(
          name = NULL,
          values = setNames(
            c("#6BAED6", "#FB6A4A", "#08519C", "#A50F15"),
            c(
              "historical depth median",
              "historical temp median",
              paste0(yr, " Depth (%)"),
              paste0(yr, " Temp (°C)")
            )
          )
        ) +
        labs(
          title = paste0(proj_name, " River — ", yr, " Water depth fluctuations vs temperature"),
          subtitle = paste0(
            "Loess-smoothed historical ribbons (n = ", n_depth_yrs, " depth yrs, ", n_temp_yrs, " temp yrs) with ", yr, " daily values"
          ),
          x = NULL
        ) +
        theme_minimal() +
        theme(
          legend.position = "bottom",
          legend.box = "vertical",
          axis.text.x = element_text(angle = 45, hjust = 1),
          axis.title.y.left = element_text(color = "#08519C", face = "bold"),
          axis.title.y.right = element_text(color = "#A50F15", face = "bold")
        )
      if (nrow(curr_sub) > 0) {
        p <- p +
          geom_line(
            data = curr_sub,
            aes(x = dummy_date, y = pct_dev_mean, color = paste0(yr, " Depth (%)")),
            linewidth = 1.1, na.rm = TRUE
          ) +
          geom_point(
            data = curr_sub,
            aes(x = dummy_date, y = pct_dev_mean, color = paste0(yr, " Depth (%)")),
            size = 1.8, na.rm = TRUE
          ) +
          geom_line(
            data = curr_sub,
            aes(
              x = dummy_date,
              y = daily_temp * scale_factor + shift_offset,
              color = paste0(yr, " Temp (°C)")
            ),
            linewidth = 1.1, na.rm = TRUE
          ) +
          geom_point(
            data = curr_sub,
            aes(
              x = dummy_date,
              y = daily_temp * scale_factor + shift_offset,
              color = paste0(yr, " Temp (°C)")
            ),
            size = 1.8, shape = 17, na.rm = TRUE
          )
      }
      p
    })
  list(
    temp = temp_plots,
    fluctuation_5day = fluctuation_5day_plots,
    fluctuation_mean = fluctuation_mean_plots,
    cv_5day = cv_5day_plots,
    cv_mean = cv_mean_plots,
    overlaid = overlaid_plots
  )
}
