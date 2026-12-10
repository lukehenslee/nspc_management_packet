library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(RColorBrewer)
library(scales)

format_asl_data <- function(asl, max_yr) {
  max_yr <- as.integer(yr-1)
  
  # 1. Age Composition Pie Data (by project + combined) ####
  asl_pie_clean <- asl %>%
    filter(!is.na(totalAge), !is.na(project), !is.na(species)) %>%
    mutate(
      totalAge = as.factor(totalAge),
      project = trimws(as.character(project))
    )
  
  existing_pie_projects <- sort(unique(asl_pie_clean$project))
  
  pie_data <- asl_pie_clean %>%
    bind_rows(asl_pie_clean %>% mutate(project = "combined")) %>%
    mutate(project = factor(project, levels = c(existing_pie_projects, "combined"))) %>%
    group_by(species, project) %>%
    mutate(
      n_samples = n(),
      n_years = n_distinct(sampleYear, na.rm = TRUE)
    ) %>%
    group_by(species, project, n_samples, n_years, totalAge) %>%
    summarise(count = n(), .groups = "drop") %>%
    group_by(species, project) %>%
    mutate(raw_prop = count / sum(count)) %>%
    filter(raw_prop >= 0.05) %>%
    arrange(species, project, desc(totalAge)) %>%
    mutate(
      prop = count / sum(count),
      ypos = cumsum(prop) - 0.5 * prop,
      slice_label = paste0("Age ", totalAge, "\n", round(prop * 100, 1), "%"),
      inside_label = ifelse(prop >= 0.15, slice_label, ""),
      outside_label = ifelse(prop < 0.15, slice_label, ""),
      facet_label = paste0(
        project, "\n",
        "(n = ", format(n_samples, big.mark = ","), "; ", n_years, " yrs)"
      )
    ) %>%
    ungroup() %>%
    arrange(species, project) %>%
    mutate(facet_label = factor(facet_label, levels = unique(facet_label)))
  
  # 2. Annual Age Composition Stacked Bar Data ####
  bar_data <- asl %>%
    filter(
      !is.na(totalAge),
      !is.na(species),
      !is.na(sampleYear),
      sampleYear <= max_yr
    ) %>%
    mutate(
      totalAge = as.factor(totalAge),
      sampleYear = as.integer(sampleYear),
      start_year = ifelse(species == "Sockeye", 2000L, 1985L)
    ) %>%
    filter(sampleYear >= start_year) %>%
    group_by(species, start_year, totalAge) %>%
    mutate(age_total = n()) %>%
    group_by(species, start_year) %>%
    mutate(
      species_total = n(),
      overall_prop = age_total / species_total
    ) %>%
    filter(overall_prop > 0.05) %>%
    group_by(species, start_year, sampleYear, totalAge) %>%
    summarise(count = n(), .groups = "drop") %>%
    group_by(species, start_year, sampleYear) %>%
    mutate(prop = count / sum(count)) %>%
    ungroup()
  
  # 3. Length by Year & Project Data (1.5 * IQR outlier filter) ####
  length_year_data <- asl %>%
    filter(
      !is.na(length),
      !is.na(project),
      !is.na(species),
      !is.na(sampleYear),
      sampleYear <= max_yr,
      length > 0
    ) %>%
    mutate(
      project = trimws(as.character(project)),
      sampleYear = as.integer(sampleYear),
      length = as.numeric(length),
      start_year = ifelse(species == "Sockeye", 2000L, 1985L)
    ) %>%
    filter(sampleYear >= start_year) %>%
    group_by(species) %>%
    filter(
      length >= quantile(length, 0.25, na.rm = TRUE) - 1.5 * IQR(length, na.rm = TRUE),
      length <= quantile(length, 0.75, na.rm = TRUE) + 1.5 * IQR(length, na.rm = TRUE)
    ) %>%
    ungroup()
  
  # 4. Sex & Project Tukey Boxplot Data (by project + combined, 3 * IQR filter) ####
  sex_tukey_clean <- asl %>%
    filter(
      sexID %in% c(1, 2),
      !is.na(length),
      !is.na(project),
      !is.na(species),
      !is.na(sampleYear),
      length > 0
    ) %>%
    mutate(
      sex = factor(sexID, levels = c(1, 2), labels = c("male", "female")),
      project = trimws(as.character(project)),
      sampleYear = as.integer(sampleYear),
      length = as.numeric(length)
    ) %>%
    group_by(species, sex) %>%
    filter(
      length >= quantile(length, 0.25, na.rm = TRUE) - 3 * IQR(length, na.rm = TRUE),
      length <= quantile(length, 0.75, na.rm = TRUE) + 3 * IQR(length, na.rm = TRUE)
    ) %>%
    ungroup()
  
  existing_sex_projects <- sort(unique(sex_tukey_clean$project))
  
  sex_tukey_data <- sex_tukey_clean %>%
    bind_rows(sex_tukey_clean %>% mutate(project = "combined")) %>%
    mutate(project = factor(project, levels = c(existing_sex_projects, "combined")))
  
  # 5. Age Class Tukey Boxplot Data (> 5% of species samples, 3 * IQR filter) ####
  age_tukey_data <- asl %>%
    filter(
      !is.na(length),
      !is.na(totalAge),
      !is.na(species),
      !is.na(sampleYear),
      length > 0
    ) %>%
    mutate(
      totalAge = as.factor(totalAge),
      sampleYear = as.integer(sampleYear),
      length = as.numeric(length)
    ) %>%
    group_by(species, totalAge) %>%
    filter(
      length >= quantile(length, 0.25, na.rm = TRUE) - 3 * IQR(length, na.rm = TRUE),
      length <= quantile(length, 0.75, na.rm = TRUE) + 3 * IQR(length, na.rm = TRUE)
    ) %>%
    group_by(species, totalAge) %>%
    mutate(age_n = n()) %>%
    group_by(species) %>%
    filter((age_n / n()) > 0.05) %>%
    ungroup()
  
  list(
    pie_data         = pie_data,
    bar_data         = bar_data,
    length_year_data = length_year_data,
    sex_tukey_data   = sex_tukey_data,
    age_tukey_data   = age_tukey_data,
    max_yr           = max_yr
  )
}
