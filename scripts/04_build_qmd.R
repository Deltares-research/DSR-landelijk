

# Idea

#     Watersysteem
#       ↓
#     Chapter
#       ↓
#     Parameter
#     
#     Bijvoorbeeld voor Markermeer
#     Markermeer
#         ├── Waterkwaliteit
#                   ├── Arseen
#                   ├── Cadmium
#                   └── ...
#         ├── Fytoplankton
#         └── Vogels

# Build_report() creates
#     reports/
#       └── markermeer/
#               ├── _quarto.yml
#               ├── index.qmd
#               ├── waterkwaliteit.qmd
#               ├── fytoplankton.qmd
#               └── vogels.qmd
#               
# Build_index_qmd() creates a file called index.qmd  with some minimal content
# 
# build_quarto_yml() creates _quarto.yml for sidue bar navigation
# 
# build_chapter_qmd()  creates one chapter page e.g.
#   waterkwaliteit.qmd
#   vogels.qmd
#   
# build_wq_chapter() produces content for all water quality parameters
# 
# render_wq_parameter() makes the content per parameter
# 
# RENAMEd, AS IT IS EXPECTED THAT wq CHAPTERS HAVE OTHER CONTENT THAN OTHERS
# 
# build_report()
#     ├── build_index_qmd()
#     ├── build_quarto_yml()
#     └── build_waterkwaliteit_qmd()
#     └── render_wq_parameter()
# 

library(tidyverse)
library(glue)
library(yaml)

source("R/minIO_helpers.R")
source("R/slugify.R")
source("R/build_index_qmd.R")
source("R/build_report.R")
source("R/build_waterkwaliteit_chapter.R")
source("R/build_sovon_vogels_chapters.R")
source("R/get_plot.R")
source("R/render_parameter.R")

# Current set of parameters to report
testparams <- c('T', 'Cl', 'Ntot', 'GELDHD', 'Ptot', 'As', 'Cu', 'imdcpd', 'PCB101', 'Flu')

combitabel3 <- readRDS(
  "config/content_table.rds"
) %>%
  filter(parameter.code %in% testparams | grootheid.code %in% testparams)
  

watersystemen <- read_csv2(
  "config/watersysteem_yaml_koppeling.csv"
)

cfg <- read_yaml(
  "config/config_per_rw_active/markermeer.yml"
)

koppeling_meetpunten_rijkswateren <- read_delim("config/koppeling_meetpunten_rijkswateren.csv", 
                                                delim = ";", escape_double = FALSE, trim_ws = TRUE)

sovon_koppeling_rijkswateren = read_rds("data/koppelingen/sovon_rw_koppeling.rds")

watersysteem_parameters <- readRDS("config/watersysteem_parameters.rds")

# voor een hoofdstuk in een watersysteem
build_waterkwaliteit_qmd(
  watersysteem = "Markermeer",
  metadata = combitabel3,
  koppeling_meetpunten_rijkswateren =
    koppeling_meetpunten_rijkswateren,
  output_file =
    "reports/markermeer/waterkwaliteit.qmd"
)


## voor de hele rapportage:
cfg <- read_yaml(
  "config/config_per_rw_active/markermeer.yml"
)

build_report(
  watersysteem = "Markermeer",
  cfg = cfg,
  metadata = combitabel3,
  koppeling_meetpunten_rijkswateren = koppeling_meetpunten_rijkswateren,
  sovon_koppeling_rijkswateren = sovon_koppeling_rijkswateren
)

build_report(
  watersysteem = "Bergsche Maas",
  cfg = cfg,
  metadata = combitabel3,
  koppeling_meetpunten_rijkswateren = koppeling_meetpunten_rijkswateren,
  sovon_koppeling_rijkswateren = sovon_koppeling_rijkswateren
)

