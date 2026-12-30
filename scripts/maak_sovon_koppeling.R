
require(tidyverse)
require(stringr)

koppeling_meetpunten_rijkswateren <- read_delim("config/koppeling_meetpunten_rijkswateren.csv", 
                                                delim = ";", escape_double = FALSE, trim_ws = TRUE)

url_sovon = "data\\raw\\SOVON\\koppeling_gebieden.csv"

sovon_koppeling <- read_csv2(url_sovon, col_types = "cccc") %>%
  mutate(website = str_replace(website, "gebieden", "gebied")) %>%
  mutate(url = paste(website, gebiedscode, sep = "/"))


# mapping Rijkswater - SOVON gebied

mapping = c(
  `Afgedamde Maas` = "",
    `Afgesloten IJ` = "",
    Amer = "",
    `Amsterdam-Rijnkanaal` = "",
    `Bathse Spuikanaal` = "",
    `Beneden Merwede` = "",
    `Bergsche Maas` = "",
    `Boven-Rijn` = "Rijntakken",
    `Brabantse Biesbosch` = "",
    `Haringvliet` = "Haringvliet",
    `Havens, kreken en killen bij Gors d’n Anwas, ter hoogte van Woudrichem` = "",
    `Buiten-IJ` = "",
    `Buitenhaven van IJmuiden` = "Noordzeekustzone",
    `Calandkanaal` = "",
    `Bijlandsch Kanaal` = "",
    Lek = "Rijntakken",
    `Dordtsche Kil` = "",
    `Eems, Dollard` = "Waddenzee",
    Eemskanaal = "",
    Lekkanaal = "",
    Maas = "Gestuwde Maas",
    Maas = "Maasland Den Bosch-Oss",
    Maas = "Midden-Limburgse Maasplassen",
    `Maas-Waalkanaal` = "",
    Nederrijn = "Rijntakken",
    Grevelingenmeer = "Grevelingen",
    `Hollandsch Diep` = "Hollands Diep",
    `Hollandsche IJssel` = "",
    IJssel = "Westelijk IJsseldal, Wapernveld - Terwolde",
    IJsselmeer = "IJsselmeer",
    Julianakanaal = "",
    `Nieuwe Maas` = "",
    `Nieuwe Waterweg` = "",
    `Kanaal van Gent naar Terneuzen` = "",
    `Kanaal van St. Andries` = "",
    `Kanaal Wessem-Nederweert` = "",
    `Lateraal kanaal` = "",
    Noord = "",
    Noordervaart = "",
    Noordzee = "Noordzeekustzone",
    Noordzeekanaal = "",
    Oosterschelde = "Oosterschelde",
    `Oude Maas` = "",
    `Pannerdensch Kanaal` = "",
    `Prinses Margrietkanaal` = "",
    Randmeren = "Veluwerandmeren",
    Reevediep = "",
    `Schelde-Rijnverbinding` = "Zoommeer",
    Markermeer = "Markermeer & IJmeer",
    Markkanaal = "",
    Maximakanaal = "",
    Meppelerdiep = "",
    Westerschelde = "Westerschelde & Saeftinghe",
    `Wilhelminakanaal - Amertak` = "",
    `Zuid-Willemsvaart (Brabantse tak)` = "",
    `Zuid-Willemsvaart (Limburgse tak)` = "",
    Spui = "",
    Twentekanalen = "",
    `Van Starkenborghkanaal` = "",
    `Veerse Meer` = "Veerse Meer",
    `Voedingskanalen van de Zuid-Willemsvaart` = "",
    `Volkerak-Zoommeer` = "Zoommeer",
    `Volkerak-Zoommeer` = "Krammer-Volkerak",
    `Vuile Gat` = "",
    Waal = "Rijntakken",
    Waddenzee = "Waddenzee",
    `Zwarte Water` = "Zwarte Meer",
    `Zwolle-IJsselkanaal` = ""
)

sovon_mapping <- data.frame(
  Rijkswater = names(mapping),
  sovongebied = unname(mapping)
)

sovon_koppeling_rijkswateren <- sovon_koppeling %>% 
  right_join(sovon_mapping, by = c(gebied = "sovongebied"))

write_rds(sovon_koppeling_rijkswateren, "data/raw/sovon/sovon_rw_koppeling.csv")
