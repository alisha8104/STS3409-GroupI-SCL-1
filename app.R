source("2_singapore_global.R")
source("3_singapore_ui.R")
source("4_singapore_server.R")

shinyApp(ui = ui, server = server)

