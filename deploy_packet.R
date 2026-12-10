# deploy_packet.R
setwd("C:/Users/lhhenslee/Documents/nspc_management_packet")

Sys.setenv(
  RSTUDIO_PANDOC = "C:/Users/lhhenslee/AppData/Local/Programs/RStudio/resources/app/bin/quarto/bin/tools", 
  QUARTO_PATH    = "C:\\Users\\LHHENS~1\\AppData\\Local\\Programs\\RStudio\\RESOUR~1\\app\\bin\\quarto\\bin\\quarto.exe" 
)

log_file <- file("task_log.txt", open = "wt")
sink(log_file, type = "output", split = TRUE)
sink(log_file, type = "message")

tryCatch({
  cat("Starting local render at:", as.character(Sys.time()), "\n")
  
  # 1. Clean old temporary figures and render standalone HTML locally
  unlink("temp_figs", recursive = TRUE)
  quarto::quarto_render(
    input       = "nspc_management_packet.qmd",
    output_file = "nspc_management_packet.html"
  )
  unlink("temp_figs", recursive = TRUE)
  
  cat("Render complete. Staging and publishing to Posit Connect Cloud...\n")
  
  # 2. Stage HTML as index.html in a clean temp folder to avoid rsconnect conflicts
  stage_dir <- file.path(tempdir(), "packet_deploy")
  unlink(stage_dir, recursive = TRUE)
  dir.create(stage_dir)
  file.copy("nspc_management_packet.html", file.path(stage_dir, "index.html"))
  
  # 3. Deploy to Posit Connect Cloud
  rsconnect::deployApp(
    appDir      = stage_dir,
    appFiles    = "index.html",
    appId       = "01a261ab-40db-879a-60c0-7a9cbddf0718",
    account     = "nome-adfg-dcf",
    server      = "connect.posit.cloud",
    forceUpdate = TRUE
  )
  
  unlink(stage_dir, recursive = TRUE)
  cat("Published successfully at:", as.character(Sys.time()), "\n")
  
}, error = function(e) {
  cat("ERROR:", conditionMessage(e), "\n")
  quit(status = 1)
}, finally = {
  sink(type = "message")
  sink(type = "output")
  close(log_file)
})