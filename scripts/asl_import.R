asl <- read.csv('C:/Users/lhhenslee/Documents/nspc_management_packet/data/nspc_asl.csv')

comm_asl <- asl %>% 
  subset(ASLProjectType == 'Commercial Catch') %>% 
  mutate(project = 'commercial')

esc_asl <- asl %>% 
  filter(
    ASLProjectType %in% c('Escapement', 'General Escapement'),
    !gear %in% c('Set Gillnet', 'Drift Gillnet')
  ) %>% 
  mutate(project = 'escapement')

asl <- rbind(comm_asl, esc_asl)

asl_n <- format(nrow(asl), big.mark = ",", scientific = FALSE, trim = TRUE)

comm_asl_n <- format(nrow(comm_asl), big.mark = ",", scientific = FALSE, trim = TRUE)

esc_asl_n <- format(nrow(esc_asl), big.mark = ',', scientific = FALSE, trim = TRUE)

# Format for plotting
formatted_asl <- format_asl_data(asl, yr)
