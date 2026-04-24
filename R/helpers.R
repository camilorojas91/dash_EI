library(readxl)
library(dplyr)
library(tidyr)
library(stringr)

excluded_country_codes <- c("AGO")
excluded_country_names <- c("Angola")

get_country_base_list <- function(tokens_path = "tokens_437284.csv") {
  if (!file.exists(tokens_path)) {
    return(character())
  }

  tokens <- read.csv(tokens_path, stringsAsFactors = FALSE) %>%
    filter(completed != "N")

  countries <- sort(unique(tokens$lastname))
  countries <- countries[!is.na(countries) & countries != ""]
  countries[!countries %in% excluded_country_names]
}

shorten_text <- function(x, width = 55) {
  x <- ifelse(is.na(x), "", as.character(x))
  ifelse(nchar(x) > width, paste0(substr(x, 1, width - 3), "..."), x)
}

clean_text <- function(x) {
  x <- iconv(as.character(x), from = "", to = "UTF-8", sub = "")
  x <- str_squish(as.character(x))
  x <- str_replace_all(x, "[\u2018\u2019]", "'")
  x <- na_if(x, "")
  na_if(x, "NA")
}

localize_indicator_type_value <- function(x, lang = "en") {
  x <- clean_text(x)

  dplyr::case_when(
    x == "Country" & lang == "es" ~ "Pais",
    x == "Country" & lang == "pt" ~ "Pais",
    x == "Country" ~ "Country",
    x == "Regional" & lang == "es" ~ "Regional",
    x == "Regional" & lang == "pt" ~ "Regional",
    x == "Regional" ~ "Regional",
    x == "Not mapped" & lang == "es" ~ "No mapeado",
    x == "Not mapped" & lang == "pt" ~ "Nao mapeado",
    TRUE ~ x
  )
}

ensure_columns <- function(df, defaults) {
  for (col_name in names(defaults)) {
    if (!col_name %in% names(df)) {
      df[[col_name]] <- defaults[[col_name]]
    }
  }
  df
}

load_indicator_mapping <- function(mapping_path = "mapeo_lineas_estrategicas_indicadores_EI.xlsx") {
  empty_mapping <- data.frame(
    Codigo_indicador = character(),
    Indicador_doc_map = character(),
    Tipo_indicador_map = character(),
    Linea_estrategica_num_map = numeric(),
    Linea_estrategica_map = character(),
    Actividad_map = character(),
    Objetivo_map = character(),
    stringsAsFactors = FALSE
  )

  if (!file.exists(mapping_path)) {
    warning(paste("Mapping workbook not found:", mapping_path))
    return(empty_mapping)
  }

  read_excel(mapping_path, sheet = "Mapa_indicadores") %>%
    select(
      codigo_indicador,
      indicador_doc,
      tipo_indicador,
      linea_estrategica_num,
      linea_estrategica,
      actividad,
      objetivo
    ) %>%
    transmute(
      Codigo_indicador = clean_text(str_trim(as.character(codigo_indicador))),
      Indicador_doc_map = clean_text(indicador_doc),
      Tipo_indicador_map = clean_text(tipo_indicador),
      Linea_estrategica_num_map = suppressWarnings(as.numeric(linea_estrategica_num)),
      Linea_estrategica_map = clean_text(linea_estrategica),
      Actividad_map = clean_text(actividad),
      Objetivo_map = clean_text(objetivo)
    ) %>%
    distinct(Codigo_indicador, .keep_all = TRUE)
}

load_content_translations <- function(path = "data/indicator_content_translations.csv") {
  empty_translations <- data.frame(
    Codigo_indicador = character(),
    Linea_estrategica_num = numeric(),
    Tipo_indicador = character(),
    Indicador_en = character(),
    Indicador_es = character(),
    Indicador_pt = character(),
    Linea_estrategica_en = character(),
    Linea_estrategica_es = character(),
    Linea_estrategica_pt = character(),
    Actividad_en = character(),
    Actividad_es = character(),
    Actividad_pt = character(),
    Objetivo_en = character(),
    Objetivo_es = character(),
    Objetivo_pt = character(),
    stringsAsFactors = FALSE
  )

  if (!file.exists(path)) {
    warning(paste("Content translation file not found:", path))
    return(empty_translations)
  }

  translation_df <- read.csv(
    path,
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8",
    check.names = FALSE
  )

  translation_df <- ensure_columns(
    translation_df,
    list(
      Codigo_indicador = NA_character_,
      Linea_estrategica_num = NA_real_,
      Tipo_indicador = NA_character_,
      Indicador_en = NA_character_,
      Indicador_es = NA_character_,
      Indicador_pt = NA_character_,
      Linea_estrategica_en = NA_character_,
      Linea_estrategica_es = NA_character_,
      Linea_estrategica_pt = NA_character_,
      Actividad_en = NA_character_,
      Actividad_es = NA_character_,
      Actividad_pt = NA_character_,
      Objetivo_en = NA_character_,
      Objetivo_es = NA_character_,
      Objetivo_pt = NA_character_
    )
  )

  translation_df %>%
    transmute(
      Codigo_indicador = clean_text(Codigo_indicador),
      Linea_estrategica_num = suppressWarnings(as.numeric(Linea_estrategica_num)),
      Tipo_indicador = clean_text(Tipo_indicador),
      Indicador_en = clean_text(Indicador_en),
      Indicador_es = clean_text(Indicador_es),
      Indicador_pt = clean_text(Indicador_pt),
      Linea_estrategica_en = clean_text(Linea_estrategica_en),
      Linea_estrategica_es = clean_text(Linea_estrategica_es),
      Linea_estrategica_pt = clean_text(Linea_estrategica_pt),
      Actividad_en = clean_text(Actividad_en),
      Actividad_es = clean_text(Actividad_es),
      Actividad_pt = clean_text(Actividad_pt),
      Objetivo_en = clean_text(Objetivo_en),
      Objetivo_es = clean_text(Objetivo_es),
      Objetivo_pt = clean_text(Objetivo_pt)
    ) %>%
    distinct(Codigo_indicador, .keep_all = TRUE)
}

apply_content_translations <- function(df, translations_df, lang = "en") {
  if (is.null(df) || nrow(df) == 0) {
    return(df)
  }

  if (!lang %in% c("en", "es", "pt")) {
    lang <- "en"
  }

  if (is.null(translations_df) || nrow(translations_df) == 0) {
    return(apply_indicator_defaults(df))
  }

  df <- ensure_columns(
    df,
    list(
      Codigo_indicador = NA_character_,
      Indicador = NA_character_,
      Indicador_doc = NA_character_,
      Tipo_indicador = NA_character_,
      Tipo_indicador_label = NA_character_,
      Linea_estrategica = NA_character_,
      Actividad = NA_character_,
      Objetivo = NA_character_
    )
  )

  content_lookup <- translations_df %>%
    select(
      Codigo_indicador,
      Indicador_en,
      Indicador_es,
      Indicador_pt,
      Linea_estrategica_en,
      Linea_estrategica_es,
      Linea_estrategica_pt,
      Actividad_en,
      Actividad_es,
      Actividad_pt,
      Objetivo_en,
      Objetivo_es,
      Objetivo_pt
    )

  localized_df <- df %>%
    left_join(content_lookup, by = "Codigo_indicador") %>%
    mutate(
      Indicador_localized = case_when(
        lang == "es" ~ coalesce(Indicador_es, Indicador_en, Indicador_doc, Indicador),
        lang == "pt" ~ coalesce(Indicador_pt, Indicador_en, Indicador_doc, Indicador),
        TRUE ~ coalesce(Indicador_en, Indicador_doc, Indicador)
      ),
      Linea_localized = case_when(
        lang == "es" ~ coalesce(Linea_estrategica_es, Linea_estrategica_en, Linea_estrategica),
        lang == "pt" ~ coalesce(Linea_estrategica_pt, Linea_estrategica_en, Linea_estrategica),
        TRUE ~ coalesce(Linea_estrategica_en, Linea_estrategica)
      ),
      Actividad_localized = case_when(
        lang == "es" ~ coalesce(Actividad_es, Actividad_en, Actividad),
        lang == "pt" ~ coalesce(Actividad_pt, Actividad_en, Actividad),
        TRUE ~ coalesce(Actividad_en, Actividad)
      ),
      Objetivo_localized = case_when(
        lang == "es" ~ coalesce(Objetivo_es, Objetivo_en, Objetivo),
        lang == "pt" ~ coalesce(Objetivo_pt, Objetivo_en, Objetivo),
        TRUE ~ coalesce(Objetivo_en, Objetivo)
      ),
      Indicador_doc = coalesce(Indicador_localized, Indicador_doc, Indicador),
      Indicador = coalesce(Indicador_localized, Indicador, Indicador_doc),
      Tipo_indicador_label = localize_indicator_type_value(Tipo_indicador, lang),
      Linea_estrategica = coalesce(Linea_localized, Linea_estrategica),
      Actividad = coalesce(Actividad_localized, Actividad),
      Objetivo = coalesce(Objetivo_localized, Objetivo)
    ) %>%
    select(
      -ends_with("_en"),
      -ends_with("_es"),
      -ends_with("_pt"),
      -Indicador_localized,
      -Linea_localized,
      -Actividad_localized,
      -Objetivo_localized
    )

  apply_indicator_defaults(localized_df)
}

localize_data_bundle <- function(data_bundle, lang = "en", translations_df = NULL) {
  if (is.null(data_bundle)) {
    return(NULL)
  }

  if (is.null(translations_df)) {
    translations_df <- load_content_translations()
  }

  list(
    pais = apply_content_translations(data_bundle$pais, translations_df, lang),
    regional = apply_content_translations(data_bundle$regional, translations_df, lang)
  )
}

build_regional_structure <- function(mapping_df) {
  if (nrow(mapping_df) == 0) {
    return(
      data.frame(
        Linea_estrategica_num = numeric(),
        Codigo_indicador = character(),
        Indicador = character(),
        Indicador_doc = character(),
        Indicador_corto = character(),
        Tipo_indicador = character(),
        Linea_estrategica = character(),
        Actividad = character(),
        Actividad_corta = character(),
        Objetivo = character(),
        Objetivo_corta = character(),
        Linea_base_doc = character(),
        Meta_doc = character(),
        Valor_actual = character(),
        Periodo_reporte = character(),
        Fuente_dato = character(),
        Fecha_actualizacion = character(),
        stringsAsFactors = FALSE
      )
    )
  }

  regional_df <- mapping_df %>%
    filter(Tipo_indicador_map == "Regional") %>%
    transmute(
      Linea_estrategica_num = Linea_estrategica_num_map,
      Codigo_indicador = Codigo_indicador,
      Indicador = coalesce(Indicador_doc_map, "Not mapped"),
      Indicador_doc = coalesce(Indicador_doc_map, "Not mapped"),
      Indicador_corto = shorten_text(coalesce(Indicador_doc_map, "Not mapped")),
      Tipo_indicador = coalesce(Tipo_indicador_map, "Regional"),
      Linea_estrategica = coalesce(
        Linea_estrategica_map,
        ifelse(!is.na(Linea_estrategica_num_map), paste("Strategic Line", Linea_estrategica_num_map), "Not mapped")
      ),
      Actividad = coalesce(Actividad_map, "Not mapped"),
      Actividad_corta = shorten_text(coalesce(Actividad_map, "Not mapped")),
      Objetivo = coalesce(Objetivo_map, "Not mapped"),
      Objetivo_corta = shorten_text(coalesce(Objetivo_map, "Not mapped")),
      Linea_base_doc = "No operational update",
      Meta_doc = "No operational update",
      Valor_actual = "N/A",
      Periodo_reporte = "No report",
      Fuente_dato = "Strategic line mapping workbook",
      Fecha_actualizacion = format(Sys.Date(), "%Y-%m-%d")
    ) %>%
    arrange(Linea_estrategica_num, Codigo_indicador)

  regional_df
}

merge_indicator_mapping <- function(df, mapping_df) {
  df <- ensure_columns(
    df,
    list(
      Codigo_indicador = NA_character_,
      Indicador = NA_character_,
      Indicador_doc = NA_character_,
      Tipo_indicador = NA_character_,
      Linea_estrategica_num = NA_real_,
      Linea_estrategica = NA_character_,
      Actividad = NA_character_,
      Objetivo = NA_character_
    )
  )

  df <- df %>%
    mutate(
      Codigo_indicador = clean_text(str_trim(as.character(Codigo_indicador))),
      Indicador = clean_text(Indicador),
      Indicador_doc = clean_text(Indicador_doc),
      Tipo_indicador = clean_text(Tipo_indicador),
      Linea_estrategica_num = suppressWarnings(as.numeric(Linea_estrategica_num)),
      Linea_estrategica = clean_text(Linea_estrategica),
      Actividad = clean_text(Actividad),
      Objetivo = clean_text(Objetivo)
    )

  if (nrow(mapping_df) == 0) {
    return(df)
  }

  df %>%
    left_join(mapping_df, by = "Codigo_indicador") %>%
    mutate(
      Linea_estrategica_num = coalesce(Linea_estrategica_num_map, Linea_estrategica_num),
      Linea_estrategica = coalesce(Linea_estrategica_map, Linea_estrategica),
      Indicador_doc = coalesce(Indicador_doc_map, Indicador_doc, Indicador),
      Tipo_indicador = coalesce(Tipo_indicador_map, Tipo_indicador),
      Actividad = coalesce(Actividad_map, Actividad),
      Objetivo = coalesce(Objetivo_map, Objetivo)
    ) %>%
    select(-ends_with("_map"))
}

apply_indicator_defaults <- function(df) {
  df <- ensure_columns(
    df,
    list(
      Codigo_indicador = NA_character_,
      Indicador = NA_character_,
      Indicador_doc = NA_character_,
      Tipo_indicador = NA_character_,
      Tipo_indicador_label = NA_character_,
      Linea_estrategica_num = NA_real_,
      Linea_estrategica = NA_character_,
      Actividad = NA_character_,
      Objetivo = NA_character_,
      Periodo_reporte = NA_character_,
      Valor_actual = NA_character_,
      Observaciones = NA_character_,
      Clasificacion_documento = NA_character_
    )
  )

  df %>%
    mutate(
      Codigo_indicador = clean_text(str_trim(as.character(Codigo_indicador))),
      Indicador_doc = coalesce(clean_text(Indicador_doc), clean_text(Indicador), "Not mapped"),
      Tipo_indicador = coalesce(clean_text(Tipo_indicador), "Not mapped"),
      Tipo_indicador_label = coalesce(clean_text(Tipo_indicador_label), localize_indicator_type_value(Tipo_indicador, "en")),
      Linea_estrategica_num = suppressWarnings(as.numeric(Linea_estrategica_num)),
      Linea_estrategica = coalesce(
        clean_text(Linea_estrategica),
        ifelse(!is.na(Linea_estrategica_num), paste("Strategic Line", Linea_estrategica_num), NA_character_),
        "Not mapped"
      ),
      Actividad = coalesce(clean_text(Actividad), "Not mapped"),
      Objetivo = coalesce(clean_text(Objetivo), "Not mapped"),
      Indicador = Indicador_doc,
      Indicador_corto = shorten_text(Indicador_doc),
      Actividad_corta = shorten_text(Actividad),
      Objetivo_corta = shorten_text(Objetivo),
      Periodo_reporte = coalesce(clean_text(Periodo_reporte), "No report"),
      Valor_actual = coalesce(clean_text(Valor_actual), "N/A"),
      Observaciones = coalesce(clean_text(Observaciones), "None"),
      Clasificacion_documento = coalesce(clean_text(Clasificacion_documento), Tipo_indicador)
    )
}

load_data <- function(path) {
  if (!file.exists(path)) {
    warning("Data file not found. Please verify the path.")
    return(NULL)
  }

  mapping_df <- load_indicator_mapping()

  if (grepl("\\.csv$", path, ignore.case = TRUE)) {
    tryCatch({
      df <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
      names(df) <- make.unique(names(df))

      tokens_path <- "tokens_437284.csv"
      if (file.exists(tokens_path)) {
        tokens <- read.csv(tokens_path, stringsAsFactors = FALSE) %>%
          filter(completed != "N")

        df <- df %>% inner_join(tokens, by = c("Access code" = "token"))
        df$Codigo_pais <- df$firstname
        df$Pais <- df$lastname
      } else {
        warning("tokens_437284.csv not found; country mapping will be skipped.")
        df$Pais <- paste0("Unknown_", df$`Access code`)
        df$Codigo_pais <- "UNK"
      }

      # Keep the operational scope limited to the intended country set.
      df <- df %>%
        filter(
          !Codigo_pais %in% excluded_country_codes,
          !Pais %in% excluded_country_names
        )

      id_vars <- c(
        "Response ID",
        "Date submitted",
        "Last page",
        "Start language",
        "Seed",
        "Access code",
        "Date started",
        "Date last action",
        "Pais",
        "Codigo_pais"
      )
      valid_id_vars <- intersect(id_vars, names(df))
      ind_cols <- grep("\\[\\d+\\.\\d+", names(df), value = TRUE)

      df_long <- df %>%
        select(all_of(valid_id_vars), all_of(ind_cols)) %>%
        pivot_longer(
          cols = all_of(ind_cols),
          names_to = "Pregunta",
          values_to = "Respuesta"
        )

      match <- str_match(df_long$Pregunta, "\\[([0-9]+\\.[0-9]+)\\s+(.*?)\\]")

      df_long <- df_long %>%
        mutate(
          Codigo_indicador = match[, 2],
          Indicador = match[, 3],
          Linea_estrategica_num = suppressWarnings(as.numeric(sub("\\..*$", "", match[, 2]))),
          Linea_estrategica = ifelse(!is.na(Linea_estrategica_num), paste("Strategic Line", Linea_estrategica_num), NA_character_)
        ) %>%
        merge_indicator_mapping(mapping_df) %>%
        mutate(
          estado_doc = case_when(
            grepl("Target", Respuesta, ignore.case = TRUE) ~ "Target",
            grepl("Baseline", Respuesta, ignore.case = TRUE) ~ "Baseline",
            TRUE ~ "Unclassified"
          ),
          En_linea_base_doc = ifelse(estado_doc == "Baseline", 1, 0),
          En_meta_doc = ifelse(estado_doc == "Target", 1, 0),
          Valor_actual = "N/A",
          Observaciones = "None",
          Periodo_reporte = "2025",
          ID_registro = paste0(Codigo_indicador, "_", Codigo_pais),
          Clasificacion_documento = Tipo_indicador
        ) %>%
        apply_indicator_defaults() %>%
        filter(!is.na(Codigo_indicador))

      df_regional <- build_regional_structure(mapping_df)

      list(pais = df_long, regional = df_regional)
    }, error = function(e) {
      warning(paste("Error reading CSV file:", e$message))
      return(NULL)
    })
  } else {
    tryCatch({
      df_pais <- read_excel(path, sheet = "Indicadores_pais") %>%
        mutate(
          En_linea_base_doc = suppressWarnings(as.numeric(En_linea_base_doc)),
          En_meta_doc = suppressWarnings(as.numeric(En_meta_doc)),
          Linea_estrategica_num = suppressWarnings(as.numeric(Linea_estrategica_num)),
          estado_doc = case_when(
            En_meta_doc == 1 ~ "Target",
            En_linea_base_doc == 1 ~ "Baseline",
            TRUE ~ "Unclassified"
          )
        ) %>%
        merge_indicator_mapping(mapping_df) %>%
        apply_indicator_defaults() %>%
        filter(
          !Codigo_pais %in% excluded_country_codes,
          !Pais %in% excluded_country_names
        )

      df_regional <- read_excel(path, sheet = "Indicadores_regionales") %>%
        mutate(Linea_estrategica_num = suppressWarnings(as.numeric(Linea_estrategica_num))) %>%
        merge_indicator_mapping(mapping_df) %>%
        apply_indicator_defaults()

      list(pais = df_pais, regional = df_regional)
    }, error = function(e) {
      warning(paste("Error reading Excel file:", e$message))
      return(NULL)
    })
  }
}

get_paho_coords <- function() {
  data.frame(
    Pais = c(
      "Antigua and Barbuda", "Argentina", "Bahamas", "Barbados", "Belize", "Bolivia",
      "Brazil", "Brasil", "Canada", "Chile", "Colombia", "Costa Rica", "Cuba", "Dominica",
      "Dominican Republic", "Ecuador", "El Salvador", "Grenada", "Guatemala",
      "Guyana", "Haiti", "Honduras", "Jamaica", "Mexico", "Nicaragua", "Panama",
      "Paraguay", "Peru", "Saint Kitts and Nevis", "Saint Lucia", "Saint Vincent and the Grenadines",
      "Suriname", "Trinidad and Tobago", "United States", "Uruguay", "Venezuela"
    ),
    lat = c(
      17.06, -38.41, 25.03, 13.19, 17.18, -16.29,
      -14.23, -14.23, 56.13, -35.67, 4.57, 9.74, 21.52, 15.41,
      18.73, -1.83, 13.79, 12.11, 15.78,
      4.86, 18.97, 15.19, 18.10, 23.63, 12.86, 8.53,
      -23.44, -9.19, 17.35, 13.90, 13.25,
      3.91, 10.69, 37.09, -32.52, 7.13
    ),
    lon = c(
      -61.79, -63.61, -77.39, -59.54, -88.49, -63.58,
      -51.92, -51.92, -106.34, -71.54, -74.29, -83.75, -77.78, -61.37,
      -70.16, -78.18, -88.89, -61.67, -90.23,
      -58.93, -72.28, -86.24, -77.29, -102.55, -85.20, -80.78,
      -58.44, -75.01, -62.78, -60.97, -61.22,
      -56.02, -61.22, -95.71, -55.76, -66.58
    ),
    stringsAsFactors = FALSE
  )
}
