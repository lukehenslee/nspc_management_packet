esc_plot <- function(df, name) {
  
  # Helpers
  species <- sub('.*_', '', name)
  
  river   <- sub('_.*', '', name)
  
  start <- if(any(df$esc > 0, na.rm = T) == F) {
    df[min(which(df$cum_q75 > 0)), 'date', drop = TRUE]
  } else if (min(which(df$esc > 0)) < min(which(df$cum_q75 > 0))) {
    df[min(which(df$esc > log(max(df$cum_esc, na.rm = T)) * 0.8)), 'date', drop = TRUE]
  } else {
    df[min(which(df$cum_q75 > 0)), 'date', drop = TRUE]
  }
  
  end <- if(any(df$esc > 0, na.rm = T) == F) {
    df[which.min(abs(log(df$cum_q50) - (max(log(df$cum_q50)) - max(log(df$cum_q50)) * 0.001))), 'date', drop = TRUE]
  } else if (max(df$cum_esc, na.rm = T) > max(df$cum_q50) - (max(df$cum_q50) * 0.001)) {
    df[which.max(df$cum_esc) + 3, 'date', drop = TRUE]
  } else {
    df[which.min(abs(log(df$cum_q50) - (max(log(df$cum_q50)) - max(log(df$cum_q50)) * 0.001))), 'date', drop = TRUE]
  }
  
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
  
  # Escapment goals
  g <- goals[goals$goals == name, , drop = FALSE]
  has_goal <- nrow(g) > 0
  
  # Build plot
  plot <- ggplot() +
    
    # Escapement goals
    ## Range goal
    (if (has_goal && !is.na(g$lower))
      geom_rect(fill = fill, alpha = .4, 
                aes(xmin = as.Date(start), xmax = as.Date(end),
                    ymin = g$lower, ymax = g$upper)) else NULL) +
    (if (has_goal && !is.na(g$lower))
      annotate(geom = 'text', hjust = 0, vjust = -0.5, x = as.Date(start), y = g$lower,
               size = 8.8 / .pt,
               label = paste0('Lower goal: ', comma(as.integer(g$lower)))) else NULL) +
    (if (has_goal && !is.na(g$upper))
      annotate(geom = 'text', hjust = 0, vjust = -0.5, x = as.Date(start), y = g$upper,
               size = 8.8 / .pt, 
               label = paste0('Upper goal: ', comma(as.integer(g$upper)))) else NULL) +
    
    ## Point goal
    (if (has_goal && !is.na(g$point))
      geom_segment(color = color, linewidth = 0.75, alpha = 0.75,
                   aes(x = as.Date(start), xend = as.Date(end),
                       y = g$point, yend = g$point)) else NULL) +
    (if (has_goal && !is.na(g$point))
      annotate(geom = 'text', hjust = 0, vjust = -0.5, x = as.Date(start), y = g$point,
               size = 8.8 / .pt,
               label = paste0('Goal: ', comma(as.integer(g$point)))) else NULL) +
    
    ## Pink even year goal
    (if (has_goal && !is.na(g$even) && yr %% 2 == 0)
      geom_segment(color = color, linewidth = 0.75, alpha = 0.75, 
                   aes(x = as.Date(start), xend = as.Date(end),
                       y = g$even, yend = g$even)) else NULL) +
    (if (has_goal && !is.na(g$even) && yr %% 2 == 0)
      annotate(geom = 'text', hjust = 0, vjust = -0.5, x = as.Date(start), y = g$even,
               size = 8.8 / .pt,
               label = paste0('Goal: ', comma(as.integer(g$even)))) else NULL) +
    
    ## Pink odd year goal
    (if (has_goal && !is.na(g$odd) && yr %% 2 == 1)
      geom_segment(color = color, linewidth = 0.75, alpha = 0.75,
                   aes(x = as.Date(start), xend = as.Date(end),
                       y = g$odd, yend = g$odd)) else NULL) +
    (if (has_goal && !is.na(g$odd) && yr %% 2 == 1)
      annotate(geom = 'text', hjust = 0, vjust = -0.5, x = as.Date(start), y = g$odd,
               size = 8.8 / .pt,
               label = paste0('Goal: ', comma(as.integer(g$odd)))) else NULL) +
    
    # Parent year data
    ## 2 year old fish
    (if (species %in% c('PINK') && paste0("cum_esc_", yr - 2) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_esc_", yr - 2)]], linetype = as.character(yr - 2)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 3 year old fish
    (if (species %in% c('COHO') && paste0("cum_esc_", yr - 3) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_esc_", yr - 3)]], linetype = as.character(yr - 3)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 4 year old fish
    (if (species %in% c('KING', 'CHUM', 'SOCKEYE', 'RED', 'COHO') && paste0("cum_esc_", yr - 4) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_esc_", yr - 4)]], linetype = as.character(yr - 4)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 5 year old fish
    (if (species %in% c('KING', 'CHUM', 'SOCKEYE', 'RED', 'COHO') && paste0("cum_esc_", yr - 5) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_esc_", yr - 5)]], linetype = as.character(yr - 5)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    ## 6 year old fish
    (if (species %in% c('KING', 'SOCKEYE', 'RED') && paste0("cum_esc_", yr - 6) %in% names(df))
      geom_line(data = df, aes(x = date, y = .data[[paste0("cum_esc_", yr - 6)]], linetype = as.character(yr - 6)),
                linewidth = 0.9, color = paste0(color), alpha = 0.5)) +
    
    # Historical median
    geom_line(data = df, aes(x = date, y = cum_q50, color = 'historical median'), linewidth = 0.9, linetype = 'dashed') +
    
    # Historical quartiles
    geom_ribbon(
      data = df,
      aes(x = date, ymin = cum_q25, ymax = cum_q75, fill = 'historical quartiles'),
      alpha = 0.15
    ) +
    
    # Current year 
    geom_line(data = df, aes(x = date, y = cum_esc, linetype = as.character(yr)), color = color, linewidth = 1.25) +
    
    # Labels and axes
    labs(title = paste0(substring(sub('_.*', '', deparse(name)), 2), ' River ', 
                        str_to_sentence(substring(sub('.*_', '', deparse(name)), 1, 
                                                  nchar(sub('.*_', '', deparse(name))) -1)), ' Salmon- Cumulative escapement'), 
         subtitle = paste0('Cumulative escapement in ', yr, ': ', comma(as.integer(df[which.max(df$cum_esc), 'cum_esc'])), 
                           ' fish'),
         caption = paste0('NOTE: Historical metrics from ', as.integer(df[1, 'n']), ' years of data.'),
         x = NULL,
         y = 'escapement') + 
    
    scale_x_date(date_breaks = '5 days', date_labels = '%b %d', 
                 limits = as.Date(c(paste0(start), paste0(end)))) +
    
    scale_y_continuous(labels = scales::label_comma()) +
    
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
