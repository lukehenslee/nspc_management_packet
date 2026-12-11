# Cumulative commercial fishing hours plot ####

cum_hours_plot <- function(df, name) {
  
  # Helpers
  start <-  df[[1, 'date']]
  
  end <- df[[nrow(df), 'date']] 
  
  color <- 'firebrick'
  
  sd_code <- paste0(substring(sub('_.*', '', deparse(name)), 2))
  
  sd <- case_when(sd_code == 'NOME' ~ 'Nome',
                  sd_code == 'ELIM' ~ 'Elim',
                  sd_code == 'GOLOVIN' ~ 'Golovin',
                  sd_code == 'NORTBAY' ~ 'Norton Bay',
                  sd_code == 'SHAK' ~ 'Shaktoolik',
                  sd_code == 'UNK' ~ 'Unalakleet')
  
  plot <- ggplot() +
    
    # Labels and axes
    labs(title = paste0(sd, ' Subdistrict- Commercial fishing hours'), 
         subtitle = paste0('Cumulative fishing hours in ', yr, ': ', round(df[nrow(df), 'cum_hours'], 2)),
         caption = paste0('NOTE: Historical metrics from ', as.integer(df[1, 'n']), ' years of data.'),
         x = NULL,
         y = 'hours') +
    
    scale_x_date(date_breaks = '5 days', date_labels = '%b %d', 
                 limits = as.Date(c(paste0(start), paste0(end)))) +
    
    # Recent year data
    geom_line(data = df, aes(x = date, y = .data[[paste0("cum_hours_", yr - 1)]], linetype = as.character(yr - 1)),
              linewidth = 0.9, color = paste0(color), alpha = 0.5) +
    geom_line(data = df, aes(x = date, y = .data[[paste0("cum_hours_", yr - 2)]], linetype = as.character(yr - 2)),
              linewidth = 0.9, color = paste0(color), alpha = 0.5) +
    geom_line(data = df, aes(x = date, y = .data[[paste0("cum_hours_", yr - 3)]], linetype = as.character(yr - 3)),
              linewidth = 0.9, color = paste0(color), alpha = 0.5) +
    geom_line(data = df, aes(x = date, y = .data[[paste0("cum_hours_", yr - 4)]], linetype = as.character(yr - 4)),
              linewidth = 0.9, color = paste0(color), alpha = 0.5) +
    geom_line(data = df, aes(x = date, y = .data[[paste0("cum_hours_", yr - 5)]], linetype = as.character(yr - 5)),
              linewidth = 0.9, color = paste0(color), alpha = 0.5) +
    
    
    # Historical median
    geom_line(data = df, aes(x = date, y = cum_hours_q50, color = 'historical median'), 
              linewidth = 0.9, linetype = 'dashed') +
    
    # Historical quartiles
    geom_ribbon(data = df, aes(x = date, ymin = cum_hours_q25, ymax = cum_hours_q75, 
                               fill = 'historical quartiles'), alpha = 0.15) +
    
    # Current year 
    geom_line(data = df, aes(x = date, y = cum_hours, linetype = as.character(yr)), color = paste0(color),
              linewidth = 1.25) +
    
    # Themes and legend
    theme_minimal() +
    
    theme(axis.text.x = element_text(angle = 45, vjust = 0.5, hjust = 1),
          legend.key.width = unit(1.25, "cm"),
          legend.position = 'bottom',
          legend.text = element_text(size = 8.8, margin = margin(l = 2, unit = "pt")),        
          legend.spacing.y = unit(0.1, "cm"),
          legend.spacing.x  = unit(2, "pt"),   # Controls gap between the 3 legend groups (try 0pt to 5pt)
          legend.margin     = margin(0, 0, 0, 0),
          legend.box.margin = margin(0, 0, 0, 0)
    ) +   
    
    guides(linetype = guide_legend(nrow = 1)) +
    
    scale_linetype_manual(name = NULL, 
                          values = setNames(
                            c(1, 2, 3, 4, 5, 6),
                            c(as.character(yr), as.character(yr-1), as.character(yr-2), 
                              as.character(yr-3), as.character(yr-4), 
                              as.character(yr-5)))) +
    
    scale_fill_manual(
      name = NULL,
      values = c('historical quartiles' = 'gray55')
    ) +
    
    scale_color_manual(
      name = NULL,
      values = setNames(c('gray20', color), c('historical median', as.character(yr)))
    ) +
    
    guides(
      linetype = guide_legend(order = 1),
      fill     = guide_legend(order = 3),
      color    = guide_legend(order = 2)
    ) 
  
  return(plot)
}

# Commercial CPUE by day plot ####

daily_cpue_plot <- function(df, name) {
  
  # Helpers
  species <- paste0(substring(sub('.*_', '', deparse(name)), 1, 
                              nchar(sub('.*_', '', deparse(name))) -2))
  
  start <-  case_when(species != 'COHO' ~ df[[round(nrow(df)/12, 0), 'date']],
                      species == 'COHO' ~ df[[round(nrow(df)/3, 0), 'date']])
  
  end <- case_when(species == 'SOCKEYE' ~ df[[round(nrow(df)*0.8, 0), 'date']],
                   species %in% c('KING', 'CHUM', 'PINK') ~ df[[round(nrow(df)*0.6, 0), 'date']],
                   species == 'COHO' ~ df[[round(nrow(df)*0.9, 0), 'date']]) 
  
  fill <- case_when(species == 'KING' ~ 'orange',
                    species == 'CHUM' ~ 'lightblue',
                    species == 'PINK' ~ 'pink',
                    species == 'COHO' ~ 'lightgreen',
                    TRUE              ~ 'lightsalmon')
  
  color <- case_when(species == 'KING' ~ 'darkorange',
                     species == 'CHUM' ~ 'darkblue',
                     species == 'PINK' ~ 'maroon',
                     species == 'COHO' ~ 'darkgreen',
                     TRUE              ~ 'lightsalmon4') 
  
  sd_code <- paste0(substring(sub('_.*', '', deparse(name)), 2))
  
  sd <- case_when(sd_code == 'NOME' ~ 'Nome',
                  sd_code == 'ELIM' ~ 'Elim',
                  sd_code == 'GOLOVIN' ~ 'Golovin',
                  sd_code == 'NORTBAY' ~ 'Norton Bay',
                  sd_code == 'SHAK' ~ 'Shaktoolik',
                  sd_code == 'UNK' ~ 'Unalakleet')
  
  # Data for historical ribbon
  plot_temp <- ggplot(df, aes(x = date, group = year(date))) +
    geom_smooth(aes(y = cpue_q25), se = FALSE, span = 0.25) +
    geom_smooth(aes(y = cpue_q75), se = FALSE, span = 0.25)
  
  built <- ggplot_build(plot_temp)
  
  ribbon_df <- data.frame(
    x     = built$data[[1]]$x,
    group = built$data[[1]]$group,
    ymin  = built$data[[1]]$y,
    ymax  = built$data[[2]]$y
  )
  
  # Convert numeric x back to Date (or POSIXct if your date column has timestamps)
  if (inherits(df$date, "Date")) {
    ribbon_df$date <- as.Date(ribbon_df$x, origin = "1970-01-01")
  } else {
    ribbon_df$date <- as.POSIXct(ribbon_df$x, origin = "1970-01-01", tz = attr(df$date, "tzone"))
  }
  
  # Build plot
  plot <- ggplot() +
    
    # Labels and axes 
    labs(title = paste0(sd, ' Subdistrict ', 
                        paste0(str_to_sentence(substring(sub('.*_', '', 
                                                             deparse(name)), 1, nchar(sub('.*_', '', deparse(name))) -2))), ' Salmon- CPUE by date'), 
         subtitle = paste0('CPUE by date in ', yr),
         caption = paste0('NOTE: Historical metrics from ', as.integer(df[1, 'n']), ' years of data.'),
         x = NULL,
         y = 'cpue') +
    
    scale_x_date(date_breaks = '5 days', date_labels = '%b %d', 
                 limits = as.Date(c(paste0(start), paste0(end)))) +
    
    # Historical median
    geom_smooth(data = df, aes(x = date, y = cpue_q50, group = year(date), color = 'historical median'),
                se = F, span = .25, linetype = 'dashed', linewidth = 0.9) +
    
    geom_ribbon(
      data = ribbon_df,
      aes(x = date, ymin = ymin, ymax = ymax, group = group, fill = "historical quartiles"),
      alpha = 0.15
    ) +
    
    # Current year
    geom_point(data = df, aes(x = date, y = cpue, shape = as.character(yr)), size = 2.5, color = paste0(color)) +
    
    geom_label(data = df, aes(x = date, y = cpue, label = round(cpue, 2)), 
               vjust = -1, size = 3.5) +
    coord_cartesian(clip = "off") +
    
    # Themes and legend
    theme_minimal() +
    
    theme(axis.text.x = element_text(angle = 45, vjust = 0.5, hjust = 1),
          legend.key.width = unit(1.25, "cm"),
          legend.position = 'bottom',
          legend.text = element_text(size = 8.8, margin = margin(l = 2, unit = "pt")),        
          legend.spacing.y = unit(0.1, "cm"),
          legend.spacing.x  = unit(2, "pt"),   # Controls gap between the 3 legend groups (try 0pt to 5pt)
          legend.margin     = margin(0, 0, 0, 0),
          legend.box.margin = margin(0, 0, 0, 0)
    ) +   
    
    guides(linetype = guide_legend(nrow = 1)) +
    
    scale_fill_manual(
      name = NULL,
      values = c('historical quartiles' = 'gray55')
    ) +
    
    scale_color_manual(
      name = NULL,
      values = setNames(c('gray20', color), c('historical median', as.character(yr)))
    ) +
    
    scale_shape_manual(
      name = NULL,
      values = setNames(19, as.character(yr))
    ) +
    
    guides(
      shape = guide_legend(order = 1),
      fill     = guide_legend(order = 3),
      color    = guide_legend(order = 2)
    )
  
  return(plot)
}

# Cumulative commercial harvest plot ####

cum_harv_plot <- function(df, name) {
  
  # Helpers
  species <- paste0(substring(sub('.*_', '', deparse(name)), 1, 
                              nchar(sub('.*_', '', deparse(name))) -2))
  
  start <-  case_when(species != 'COHO' ~ df[[round(nrow(df)/12, 0),2]],
                      species == 'COHO' ~ df[[round(nrow(df)/3, 0), 2]])
  
  end <- case_when(species == 'SOCKEYE' ~ df[[round(nrow(df)*0.8, 0), 2]],
                   species != 'COHO' ~ df[[round(nrow(df)*0.6, 0), 2]],
                   species == 'COHO' ~ df[[round(nrow(df)*0.9, 0), 2]]) 
  
  fill <- case_when(species == 'KING' ~ 'orange',
                    species == 'CHUM' ~ 'lightblue',
                    species == 'PINK' ~ 'pink',
                    species == 'COHO' ~ 'lightgreen',
                    TRUE              ~ 'lightsalmon')
  
  color <- case_when(species == 'KING' ~ 'darkorange',
                     species == 'CHUM' ~ 'darkblue',
                     species == 'PINK' ~ 'maroon',
                     species == 'COHO' ~ 'darkgreen',
                     TRUE              ~ 'lightsalmon4') 
  
  sd_code <- paste0(substring(sub('_.*', '', deparse(name)), 2))
  
  sd <- case_when(sd_code == 'NOME' ~ 'Nome',
                  sd_code == 'ELIM' ~ 'Elim',
                  sd_code == 'GOLOVIN' ~ 'Golovin',
                  sd_code == 'NORTBAY' ~ 'Norton Bay',
                  sd_code == 'SHAK' ~ 'Shaktoolik',
                  sd_code == 'UNK' ~ 'Unalakleet')
  
  # Build plot
  plot <- ggplot() +
    
    # Labels and axes
    labs(title = paste0(sd, ' Subdistrict ', 
                        paste0(str_to_sentence(substring(sub('.*_', '', 
                                                             deparse(name)), 1, nchar(sub('.*_', '', deparse(name))) -2))), ' Salmon- Cumulative harvest'),
         subtitle = paste0('Cumulative harvest in ', yr, ': ', comma(as.integer(df[nrow(df), 'cum_harv']))),
         caption = paste0('NOTE: Historical metrics from ', as.integer(df[1, 'n']), ' years of data.'),
         x = NULL,
         y = 'harvest') +
    
    scale_x_date(date_breaks = '5 days', date_labels = '%b %d', 
                 limits = as.Date(c(paste0(start), paste0(end)))) +
    
    scale_y_continuous(labels = scales::label_comma()) +
  
  # Parent year data
  ## 2 year old fish
  (if (species %in% c('PINK') && paste0("cum_harv_", yr - 2) %in% names(df))
    geom_line(data = df, aes(x = date, y = .data[[paste0("cum_harv_", yr - 2)]], linetype = as.character(yr - 2)),
              linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 3 year old fish
    (if (species %in% c('COHO') && paste0("cum_harv_", yr - 3) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_harv_", yr - 3)]], linetype = as.character(yr - 3)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 4 year old fish
    (if (species %in% c('KING', 'CHUM', 'SOCKEYE', 'RED', 'COHO') && paste0("cum_harv_", yr - 4) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_harv_", yr - 4)]], linetype = as.character(yr - 4)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 5 year old fish
    (if (species %in% c('KING', 'CHUM', 'SOCKEYE', 'RED', 'COHO') && paste0("cum_harv_", yr - 5) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_harv_", yr - 5)]], linetype = as.character(yr - 5)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 6 year old fish
    (if (species %in% c('KING', 'SOCKEYE', 'RED') && paste0("cum_harv_", yr - 6) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_harv_", yr - 6)]], linetype = as.character(yr - 6)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    
    
    # Historical median
    geom_line(data = df, aes(x = date, y = cum_harv_q50, color = 'historical median'), linewidth = 0.9, linetype = 'dashed') +
    
    # Historical quartiles
    geom_ribbon(
      data = df,
      aes(x = date, ymin = cum_harv_q25, ymax = cum_harv_q75, fill = 'historical quartiles'),
      alpha = 0.15
    ) +
    
    # Current year harv
    geom_line(data = df, aes(x = date, y = cum_harv, linetype = as.character(yr)), color = paste0(color),
              linewidth = 1.25) +
    
    # Themes and legend
    theme_minimal() +
    
    theme(axis.text.x = element_text(angle = 45, vjust = 0.5, hjust = 1),
          legend.key.width = unit(1.25, "cm"),
          legend.position = 'bottom',
          legend.text = element_text(size = 8.8, margin = margin(l = 2, unit = "pt")),        
          legend.spacing.y = unit(0.1, "cm"),
          legend.spacing.x  = unit(2, "pt"),   # Controls gap between the 3 legend groups (try 0pt to 5pt)
          legend.margin     = margin(0, 0, 0, 0),
          legend.box.margin = margin(0, 0, 0, 0)
    ) +   
    
    guides(linetype = guide_legend(nrow = 1)) +
    
    scale_linetype_manual(name = NULL, 
                          values = setNames(
                            c(1, 2, 3, 4, 5, 6),
                            c(as.character(yr), as.character(yr-2), 
                              as.character(yr-3), as.character(yr-4), 
                              as.character(yr-5), as.character(yr-6)))) +
    
    scale_fill_manual(
      name = NULL,
      values = c('historical quartiles' = 'gray55')
    ) +
    
    scale_color_manual(
      name = NULL,
      values = setNames(c('gray20', color), c('historical median', as.character(yr)))
    ) +
    
    guides(
      linetype = guide_legend(order = 1),
      fill     = guide_legend(order = 3),
      color    = guide_legend(order = 2)
    ) 
  
  return(plot)
}

# Cumulative commercial CPUE plot ####

cum_cpue_plot <- function(df, name) {
  
  # Helpers
  species <- paste0(substring(sub('.*_', '', deparse(name)), 1, 
                              nchar(sub('.*_', '', deparse(name))) -2))
  
  start <-  case_when(species != 'COHO' ~ df[[round(nrow(df)/12, 0),2]],
                      species == 'COHO' ~ df[[round(nrow(df)/3, 0), 2]])
  
  end <- case_when(species == 'SOCKEYE' ~ df[[round(nrow(df)*0.8, 0), 2]],
                   species != 'COHO' ~ df[[round(nrow(df)*0.6, 0), 2]],
                   species == 'COHO' ~ df[[round(nrow(df)*0.9, 0), 2]]) 
  
  fill <- case_when(species == 'KING' ~ 'orange',
                    species == 'CHUM' ~ 'lightblue',
                    species == 'PINK' ~ 'pink',
                    species == 'COHO' ~ 'lightgreen',
                    TRUE              ~ 'lightsalmon')
  
  color <- case_when(species == 'KING' ~ 'darkorange',
                     species == 'CHUM' ~ 'darkblue',
                     species == 'PINK' ~ 'maroon',
                     species == 'COHO' ~ 'darkgreen',
                     TRUE              ~ 'lightsalmon4') 
  
  sd_code <- paste0(substring(sub('_.*', '', deparse(name)), 2))
  
  sd <- case_when(sd_code == 'NOME' ~ 'Nome',
                  sd_code == 'ELIM' ~ 'Elim',
                  sd_code == 'GOLOVIN' ~ 'Golovin',
                  sd_code == 'NORTBAY' ~ 'Norton Bay',
                  sd_code == 'SHAK' ~ 'Shaktoolik',
                  sd_code == 'UNK' ~ 'Unalakleet')
  
  # Build plot
  plot <- ggplot() +
    
    # Labels and axes
    labs(title = paste0(sd, ' Subdistrict ', 
                        paste0(str_to_sentence(substring(sub('.*_', '', 
                                                             deparse(name)), 1, nchar(sub('.*_', '', deparse(name))) -2))), ' Salmon- Cumulative CPUE'), 
         subtitle = paste0('Cumulative CPUE in ', yr, ': ', round(df[nrow(df), 'cum_cpue'], 2)),
         caption = paste0('NOTE: Historical metrics from ', as.integer(df[1, 'n']), ' years of data.'),
         x = NULL,
         y = 'cpue') +
    
    scale_x_date(date_breaks = '5 days', date_labels = '%b %d', 
                 limits = as.Date(c(paste0(start), paste0(end)))) +
    
    # Parent year data
    ## 2 year old fish
    (if (species %in% c('PINK') && paste0("cum_cpue_", yr - 2) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_cpue_", yr - 2)]], linetype = as.character(yr - 2)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 3 year old fish
    (if (species %in% c('COHO') && paste0("cum_cpue_", yr - 3) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_cpue_", yr - 3)]], linetype = as.character(yr - 3)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 4 year old fish
    (if (species %in% c('KING', 'CHUM', 'SOCKEYE', 'RED', 'COHO') && paste0("cum_cpue_", yr - 4) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_cpue_", yr - 4)]], linetype = as.character(yr - 4)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 5 year old fish
    (if (species %in% c('KING', 'CHUM', 'SOCKEYE', 'RED', 'COHO') && paste0("cum_cpue_", yr - 5) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_cpue_", yr - 5)]], linetype = as.character(yr - 5)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 6 year old fish
    (if (species %in% c('KING', 'SOCKEYE', 'RED') && paste0("cum_cpue_", yr - 6) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_cpue_", yr - 6)]], linetype = as.character(yr - 6)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    
    
    # Historical median
    geom_line(data = df, aes(x = date, y = cum_cpue_q50, color = 'historical median'), linewidth = 0.9, linetype = 'dashed') +
    
    # Historical quartiles
    geom_ribbon(
      data = df,
      aes(x = date, ymin = cum_cpue_q25, ymax = cum_cpue_q75, fill = 'historical quartiles'),
      alpha = 0.15
    ) +
    
    # Current year cpue
    geom_line(data = df, aes(x = date, y = cum_cpue, linetype = as.character(yr)), color = paste0(color),
              linewidth = 1.25) +
    
    # Themes and legend
    theme_minimal() +
    
    theme(axis.text.x = element_text(angle = 45, vjust = 0.5, hjust = 1),
          legend.key.width = unit(1.25, "cm"),
          legend.position = 'bottom',
          legend.text = element_text(size = 8.8, margin = margin(l = 2, unit = "pt")),        
          legend.spacing.y = unit(0.1, "cm"),
          legend.spacing.x  = unit(2, "pt"),   # Controls gap between the 3 legend groups (try 0pt to 5pt)
          legend.margin     = margin(0, 0, 0, 0),
          legend.box.margin = margin(0, 0, 0, 0)
    ) +   
    
    guides(linetype = guide_legend(nrow = 1)) +
    
    scale_linetype_manual(name = NULL, 
                          values = setNames(
                            c(1, 2, 3, 4, 5, 6),
                            c(as.character(yr), as.character(yr-2), 
                              as.character(yr-3), as.character(yr-4), 
                              as.character(yr-5), as.character(yr-6)))) +
    
    scale_fill_manual(
      name = NULL,
      values = c('historical quartiles' = 'gray55')
    ) +
    
    scale_color_manual(
      name = NULL,
      values = setNames(c('gray20', color), c('historical median', as.character(yr)))
    ) +
    
    guides(
      linetype = guide_legend(order = 1),
      fill     = guide_legend(order = 3),
      color    = guide_legend(order = 2)
    ) 
  
  return(plot)
}

