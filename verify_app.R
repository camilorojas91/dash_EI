# Verification Script

print("Starting verification...")
print("Run this script from a local R or RStudio session if R is not available on PATH in your shell.")

required_packages <- c("shiny", "bs4Dash", "dplyr", "tidyr", "readxl", "ggplot2", "leaflet", "stringr")

print("1. Loading libraries...")
tryCatch({
  invisible(lapply(required_packages, library, character.only = TRUE))
  print("   [PASS] All libraries loaded.")
}, error = function(e) {
  print(paste("   [FAIL] Library loading failed:", e$message))
  quit(status = 1)
})

print("2. Validating mapping workbook...")
tryCatch({
  mapping_path <- "mapeo_lineas_estrategicas_indicadores_EI.xlsx"
  content_translation_path <- "data/indicator_content_translations.csv"
  required_mapping_cols <- c(
    "codigo_indicador",
    "indicador_doc",
    "tipo_indicador",
    "linea_estrategica_num",
    "linea_estrategica",
    "actividad",
    "objetivo"
  )
  required_content_translation_cols <- c(
    "Codigo_indicador",
    "Linea_estrategica_num",
    "Tipo_indicador",
    "Indicador_en",
    "Indicador_es",
    "Indicador_pt",
    "Linea_estrategica_en",
    "Linea_estrategica_es",
    "Linea_estrategica_pt",
    "Actividad_en",
    "Actividad_es",
    "Actividad_pt",
    "Objetivo_en",
    "Objetivo_es",
    "Objetivo_pt"
  )

  if (!file.exists(mapping_path)) {
    stop(paste("Mapping workbook not found at", mapping_path))
  }

  sheets <- excel_sheets(mapping_path)
  if (!"Mapa_indicadores" %in% sheets) {
    stop("Sheet 'Mapa_indicadores' is missing.")
  }

  mapping_raw <- read_excel(mapping_path, sheet = "Mapa_indicadores")
  missing_mapping_cols <- setdiff(required_mapping_cols, names(mapping_raw))
  if (length(missing_mapping_cols) > 0) {
    stop(paste("Missing mapping columns:", paste(missing_mapping_cols, collapse = ", ")))
  }

  if (!file.exists(content_translation_path)) {
    stop(paste("Content translation file not found at", content_translation_path))
  }

  content_translation_df <- read.csv(
    content_translation_path,
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8",
    check.names = FALSE
  )
  missing_content_translation_cols <- setdiff(required_content_translation_cols, names(content_translation_df))
  if (length(missing_content_translation_cols) > 0) {
    stop(paste("Missing content translation columns:", paste(missing_content_translation_cols, collapse = ", ")))
  }

  print("   [PASS] Mapping workbook, translation file, and required columns are available.")
}, error = function(e) {
  print(paste("   [FAIL] Mapping workbook validation failed:", e$message))
  quit(status = 1)
})

print("3. Testing data loading and mapping coverage...")
tryCatch({
  source("R/helpers.R")

  data_path <- "results-survey437284.csv"
  if (!file.exists(data_path)) {
    stop(paste("Survey data file not found at", data_path))
  }

  survey_header <- read.csv(data_path, stringsAsFactors = FALSE, check.names = FALSE, nrows = 0)
  indicator_cols <- grep("\\[\\d+\\.\\d+", names(survey_header), value = TRUE)
  survey_codes <- unique(sub("^.*\\[([0-9]+\\.[0-9]+).*", "\\1", indicator_cols))

  mapping_df <- load_indicator_mapping()
  content_translation_df <- load_content_translations()
  missing_codes <- setdiff(survey_codes, unique(mapping_df$Codigo_indicador))
  if (length(missing_codes) > 0) {
    stop(paste("Survey codes missing from workbook:", paste(missing_codes, collapse = ", ")))
  }

  data <- load_data(data_path)
  if (!is.list(data) || !all(c("pais", "regional") %in% names(data))) {
    stop("load_data() did not return the expected list structure.")
  }

  required_output_cols <- c(
    "Indicador_doc",
    "Tipo_indicador",
    "Tipo_indicador_label",
    "Linea_estrategica",
    "Actividad",
    "Objetivo"
  )
  missing_output_cols <- setdiff(required_output_cols, names(data$pais))
  if (length(missing_output_cols) > 0) {
    stop(paste("Missing mapped output columns:", paste(missing_output_cols, collapse = ", ")))
  }

  class_checks <- c(
    Indicador_doc = is.character(data$pais$Indicador_doc),
    Tipo_indicador = is.character(data$pais$Tipo_indicador),
    Tipo_indicador_label = is.character(data$pais$Tipo_indicador_label),
    Linea_estrategica = is.character(data$pais$Linea_estrategica),
    Actividad = is.character(data$pais$Actividad),
    Objetivo = is.character(data$pais$Objetivo)
  )

  if (!all(class_checks)) {
    failed <- names(class_checks)[!class_checks]
    stop(paste("Unexpected output classes for:", paste(failed, collapse = ", ")))
  }

  expected_regional_codes <- mapping_df$Codigo_indicador[mapping_df$Tipo_indicador_map == "Regional"]
  if (length(expected_regional_codes) > 0 && nrow(data$regional) == 0) {
    stop("Expected regional rows from mapping workbook, but `regional` is empty.")
  }

  if (length(expected_regional_codes) > 0) {
    missing_regional_codes <- setdiff(expected_regional_codes, unique(data$regional$Codigo_indicador))
    if (length(missing_regional_codes) > 0) {
      stop(paste("Regional indicator codes missing from constructed structure:", paste(missing_regional_codes, collapse = ", ")))
    }
  }

  localized_es <- localize_data_bundle(data, "es", content_translation_df)
  localized_pt <- localize_data_bundle(data, "pt", content_translation_df)

  localization_checks <- c(
    Indicador_es = is.character(localized_es$pais$Indicador),
    Tipo_es = is.character(localized_es$pais$Tipo_indicador_label),
    Linea_es = is.character(localized_es$pais$Linea_estrategica),
    Actividad_pt = is.character(localized_pt$pais$Actividad),
    Tipo_pt = is.character(localized_pt$pais$Tipo_indicador_label),
    Objetivo_pt = is.character(localized_pt$pais$Objetivo)
  )

  if (!all(localization_checks)) {
    failed <- names(localization_checks)[!localization_checks]
    stop(paste("Localization output classes failed for:", paste(failed, collapse = ", ")))
  }

  print("   [PASS] Workbook coverage, mapped output schema, and localization layer are valid.")
}, error = function(e) {
  print(paste("   [FAIL] Data loading validation failed:", e$message))
  quit(status = 1)
})

print("4. Testing modules, global setup, UI, and server...")
tryCatch({
  source("R/modules.R")
  source("app.R", local = TRUE)

  if (!exists("strategicLineUI") || !exists("strategicLineServer")) {
    stop("Strategic line module functions are missing.")
  }

  if (!exists("ui") || !exists("server")) {
    stop("UI or server object is missing.")
  }

  print("   [PASS] Modules, UI, and server sourced successfully.")
}, error = function(e) {
  print(paste("   [FAIL] App sourcing failed:", e$message))
  quit(status = 1)
})

print("Verification complete: app structure and mapping integration look valid.")
