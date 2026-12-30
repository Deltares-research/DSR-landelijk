# quarto render

# lees watersystemen

watersystemen <- read_csv2("config/watersysteem_yaml_koppeling.csv")

# Preview report for one water system

source("R/preview_report.R")

preview_report("Markermeer")

preview_report("Bergsche Maas")
