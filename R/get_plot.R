

get_plot_key <- function(
    subtype,
    watersysteem,
    parameter,
    eenheid,
    hoedanigheid,
    grootheid,
    compartiment
){
  paste0(
    "plots",
    "/",
    # slugify(subtype),
    subtype,
    "/",
    watersysteem,
    # slugify(watersysteem),
    "/",
    watersysteem,
    "_",
    parameter,
    "_",
    slugify_units(eenheid),
    "_",
    hoedanigheid,
    "_",
    grootheid,
    "_",
    compartiment,
    "_",
    tolower(subtype),
    ".png"
  )
  
}
