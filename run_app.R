################################################################################
# Canadian Species at Risk Explorer
# Launch Application by running this code
################################################################################

needed <- c("shiny", "dplyr", "DT", "bslib")
install.packages(setdiff(needed, rownames(installed.packages())))

shiny::runApp("app")

