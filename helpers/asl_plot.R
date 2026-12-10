plot_asl_data <- function(formatted_asl) {
  pie_data         <- formatted_asl$pie_data
  bar_data         <- formatted_asl$bar_data
  length_year_data <- formatted_asl$length_year_data
  sex_tukey_data   <- formatted_asl$sex_tukey_data
  age_tukey_data   <- formatted_asl$age_tukey_data
  max_yr           <- formatted_asl$max_yr
  
  # 1. Age Composition Pie Builder ####
  make_species_pie <- function(sp_name) {
    sp_asl <- pie_data %>% filter(species == sp_name)
    small_asl <- sp_asl %>% filter(prop < 0.15)
    
    ggplot(sp_asl, aes(x = 1, y = prop, fill = totalAge)) +
      geom_col(width = 1, color = "white", linewidth = 0.6) +
      coord_polar(theta = "y", start = pi, clip = "off") +
      geom_text(
        aes(x = 1.05, y = ypos, label = inside_label),
        size = 3.8,
        color = "black",
        lineheight = 0.9
      ) +
      geom_segment(
        data = small_asl,
        aes(x = 1.48, xend = 1.62, y = ypos, yend = ypos),
        color = "grey40",
        linewidth = 0.4,
        inherit.aes = FALSE
      ) +
      geom_text(
        data = small_asl,
        aes(x = 1.78, y = ypos, label = outside_label),
        size = 3.8,
        color = "black",
        lineheight = 0.9,
        inherit.aes = FALSE
      ) +
      scale_x_continuous(limits = c(0.5, 1.5), oob = scales::oob_keep, expand = c(0, 0)) +
      facet_wrap(~ facet_label, nrow = 1) +
      scale_fill_brewer(palette = "Set2") +
      labs(title = paste0(sp_name, " Salmon age composition by project type")) +
      theme_void(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5, size = 14, margin = margin(b = 8)),
        strip.text = element_text(face = "bold", size = 11, margin = margin(b = 6)),
        panel.spacing.x = unit(1.2, "lines"),
        legend.position = "none",
        plot.margin = margin(10, 20, 45, 20)
      )
  }
  
  # 2. Annual Stacked Bar Builder ####
  make_species_bar <- function(sp_name) {
    sp_asl <- bar_data %>%
      filter(species == sp_name) %>%
      mutate(totalAge = droplevels(totalAge))
    
    min_yr <- unique(sp_asl$start_year)
    present_ages <- levels(sp_asl$totalAge)
    n_ages <- length(present_ages)
    
    species_pal <- setNames(
      brewer.pal(max(3, n_ages), "Set2")[seq_len(n_ages)],
      present_ages
    )
    
    sp_asl_padded <- sp_asl %>%
      complete(
        sampleYear = seq(min_yr, max_yr, by = 1),
        totalAge = factor(present_ages, levels = present_ages),
        fill = list(count = 0, prop = 0)
      )
    
    ggplot(sp_asl_padded, aes(x = sampleYear, y = prop, fill = totalAge)) +
      geom_col(width = 0.85, color = "white", linewidth = 0.25) +
      scale_x_continuous(
        limits = c(min_yr - 0.6, max_yr + 0.6),
        breaks = seq(min_yr, max_yr, by = 5),
        expand = c(0.01, 0.01)
      ) +
      scale_y_continuous(
        labels = percent_format(accuracy = 1),
        expand = c(0, 0)
      ) +
      scale_fill_manual(
        values = species_pal,
        breaks = present_ages,
        drop = TRUE,
        name = "Age"
      ) +
      labs(
        title = paste0(sp_name, " Salmon age class composition (", min_yr, "–", max_yr, ")"),
        x = NULL,
        y = "proportion"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5, size = 14, margin = margin(b = 8)),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "bottom",
        legend.title = element_text(face = "bold"),
        plot.margin = margin(10, 15, 10, 15)
      )
  }
  
  # 3. Length by Year & Project Scatter Builder ####
  make_species_length_year <- function(sp_name) {
    sp_asl <- length_year_data %>% filter(species == sp_name)
    min_yr <- unique(sp_asl$start_year)
    
    ggplot(sp_asl, aes(x = sampleYear, y = length, color = project)) +
      geom_jitter(alpha = 0.1, size = 0.8, width = 0.25, height = 0) +
      geom_smooth(
        aes(group = project),
        method = "lm",
        se = FALSE,
        color = "white",
        linewidth = 2.4
      ) +
      geom_smooth(
        aes(fill = project),
        method = "lm",
        se = TRUE,
        alpha = 0.25,
        linewidth = 1.5
      ) +
      scale_x_continuous(
        limits = c(min_yr - 0.5, max_yr + 0.5),
        breaks = seq(min_yr, max_yr, by = 5)
      ) +
      scale_color_brewer(palette = "Set2", name = "project") +
      scale_fill_brewer(palette = "Set2", name = "project") +
      labs(
        title = paste0(sp_name, " Salmon length (", min_yr, "–", max_yr, ")"),
        x = NULL,
        y = "length (mm)"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5, size = 14, margin = margin(b = 8)),
        panel.grid.minor = element_blank(),
        legend.position = "bottom",
        legend.title = element_text(face = "bold"),
        plot.margin = margin(10, 15, 10, 15)
      ) +
      guides(color = guide_legend(override.aes = list(alpha = 1, size = 2.5, linewidth = 1.5)))
  }
  
  # 4. Sex & Project Tukey Boxplot Builder ####
  sex_colors <- c("male" = "#1f78b4", "female" = "#e7298a")
  
  make_species_sex_tukey <- function(sp_name) {
    sp_df <- sex_tukey_data %>%
      filter(species == sp_name) %>%
      mutate(project = droplevels(project))
    
    y_span <- diff(range(sp_df$length, na.rm = TRUE))
    n_labels <- sp_df %>%
      group_by(project, sex) %>%
      summarise(
        n = n(),
        y_pos = max(length, na.rm = TRUE) + 0.04 * y_span,
        .groups = "drop"
      ) %>%
      mutate(label = paste0("n = ", format(n, big.mark = ",")))
    
    ggplot(sp_df, aes(x = sex, y = length, fill = sex)) +
      geom_boxplot(
        width = 0.55,
        color = "grey20",
        linewidth = 0.5,
        alpha = 0.8,
        outlier.alpha = 0.25,
        outlier.size = 1.2
      ) +
      geom_text(
        data = n_labels,
        aes(x = sex, y = y_pos, label = label),
        inherit.aes = FALSE,
        size = 3.3,
        fontface = "bold",
        color = "grey20"
      ) +
      facet_wrap(~ project, nrow = 1) +
      scale_fill_manual(values = sex_colors) +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
      labs(
        title = paste0(sp_name, " Salmon length by sex and project type"),
        x = NULL,
        y = "length (mm)"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5, size = 14, margin = margin(b = 8)),
        plot.caption = element_text(hjust = 0, size = 9, color = "grey35", margin = margin(t = 10)),
        plot.caption.position = "plot",
        strip.text = element_text(face = "bold", size = 11.5),
        panel.spacing.x = unit(1.2, "lines"),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "none",
        plot.margin = margin(10, 15, 10, 15)
      )
  }
  
  # 5. Age Class Tukey Boxplot Builder ####
  make_species_age_tukey <- function(sp_name) {
    sp_df <- age_tukey_data %>%
      filter(species == sp_name) %>%
      mutate(totalAge = droplevels(totalAge))
    
    present_ages <- levels(sp_df$totalAge)
    n_ages <- length(present_ages)
    
    age_pal <- setNames(
      brewer.pal(max(3, n_ages), "Set2")[seq_len(n_ages)],
      present_ages
    )
    
    y_span <- diff(range(sp_df$length, na.rm = TRUE))
    n_labels <- sp_df %>%
      group_by(totalAge) %>%
      summarise(
        n = n(),
        y_pos = max(length, na.rm = TRUE) + 0.04 * y_span,
        .groups = "drop"
      ) %>%
      mutate(label = paste0("n = ", format(n, big.mark = ",")))
    
    ggplot(sp_df, aes(x = totalAge, y = length, fill = totalAge)) +
      geom_boxplot(
        width = 0.58,
        color = "grey20",
        linewidth = 0.5,
        outlier.alpha = 0.25,
        outlier.size = 1.2
      ) +
      geom_text(
        data = n_labels,
        aes(x = totalAge, y = y_pos, label = label),
        inherit.aes = FALSE,
        size = 3.5,
        fontface = "bold",
        color = "grey20"
      ) +
      scale_fill_manual(values = age_pal) +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.11))) +
      labs(
        title = paste0(sp_name, " Salmon length by age class"),
        x = NULL,
        y = "length (mm)"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5, size = 14, margin = margin(b = 8)),
        plot.caption = element_text(hjust = 0, size = 9, color = "grey35", margin = margin(t = 10)),
        plot.caption.position = "plot",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "none",
        plot.margin = margin(10, 15, 10, 15)
      )
  }
  
  pie_species         <- sort(unique(pie_data$species))
  bar_species         <- sort(unique(bar_data$species))
  length_year_species <- sort(unique(length_year_data$species))
  sex_species         <- sort(unique(sex_tukey_data$species))
  age_species         <- sort(unique(age_tukey_data$species))
  
  list(
    species_pies        = set_names(map(pie_species, make_species_pie), pie_species),
    species_bars        = set_names(map(bar_species, make_species_bar), bar_species),
    species_length_year = set_names(map(length_year_species, make_species_length_year), length_year_species),
    species_sex_length  = set_names(map(sex_species, make_species_sex_tukey), sex_species),
    species_age_length  = set_names(map(age_species, make_species_age_tukey), age_species)
  )
}
