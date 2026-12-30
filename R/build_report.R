build_report <- function(
    watersysteem,
    cfg,
    metadata,
    koppeling_meetpunten_rijkswateren,
    sovon_koppeling_rijkswateren,
    output_dir = "reports"
) {
  
  ws_dir <- file.path(
    output_dir,
    slugify(watersysteem)
  )
  
  dir.create(
    ws_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  message("Building report for ", watersysteem)
  
  # Watersysteem homepage
  build_index_qmd(
    cfg = cfg,
    output_file = file.path(
      ws_dir,
      "index.qmd"
    )
  )
  
  # Hoofdstukken
  for (chapter in cfg$chapters) {
    
    if (chapter == "waterkwaliteit") {
      
      build_waterkwaliteit_qmd(
        watersysteem = watersysteem,
        metadata = metadata,
        koppeling_meetpunten_rijkswateren =
          koppeling_meetpunten_rijkswateren,
        output_file = file.path(
          ws_dir,
          "waterkwaliteit.qmd"
        )
      )
      
    }
    
    if (chapter == "vogels") {
      
      build_vogels_qmd(
        watersysteem = watersysteem,
        sovon_koppeling_rijkswateren =
          sovon_koppeling_rijkswateren,
        output_file = file.path(
          ws_dir,
          "vogels.qmd"
        )
      )
      
    }
    
  }
  
  invisible(ws_dir)
  
}

