get_all_filter_value <- function() {
  if (exists("ALL_FILTER_VALUE", inherits = TRUE)) {
    ALL_FILTER_VALUE
  } else {
    "__all__"
  }
}

tooltip_span <- function(short_text, full_text) {
  short_text <- ifelse(is.na(short_text), "", as.character(short_text))
  full_text <- ifelse(is.na(full_text), "", as.character(full_text))
  full_text <- gsub("\"", "", full_text, fixed = TRUE)

  paste0(
    "<span style='cursor:help; border-bottom: 1px dotted #999;' title=\"",
    full_text,
    "\">",
    short_text,
    "</span>"
  )
}

normalize_map_country <- function(x) {
  case_when(
    x == "United States of America" ~ "United States",
    TRUE ~ x
  )
}

build_line_country_summary <- function(df, total_country_base = 32, base_countries = character()) {
  df <- df %>%
    filter(!is.na(Pais), Pais != "")

  total_indicators_scope <- dplyr::n_distinct(df$Codigo_indicador)

  if (length(base_countries) > 0) {
    total_country_base <- length(base_countries)
  }

  if (nrow(df) == 0) {
    country_stub <- if (length(base_countries) > 0) {
      data.frame(
        Pais = base_countries,
        baseline_items = 0,
        target_items = 0,
        no_information_items = 0,
        baseline_display_items = 0,
        status = "Baseline",
        map_country = normalize_map_country(base_countries),
        stringsAsFactors = FALSE
      )
    } else {
      data.frame()
    }

    return(
      list(
        counts = c(
          total = total_country_base,
          baseline = total_country_base,
          target = 0,
          no_information = 0
        ),
        countries = country_stub
      )
    )
  }

  observed_countries <- df %>%
    group_by(Pais) %>%
    summarise(
      baseline_items = sum(estado_doc == "Baseline", na.rm = TRUE),
      target_items = sum(estado_doc == "Target", na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      no_information_items = pmax(total_indicators_scope - baseline_items - target_items, 0),
      baseline_display_items = baseline_items + no_information_items,
      status = case_when(
        baseline_display_items > 0 ~ "Baseline",
        target_items > 0 ~ "Target",
        TRUE ~ "Baseline"
      ),
      map_country = normalize_map_country(Pais)
    )

  if (length(base_countries) > 0) {
    countries <- data.frame(Pais = base_countries, stringsAsFactors = FALSE) %>%
      left_join(observed_countries, by = "Pais") %>%
      mutate(
        baseline_items = coalesce(baseline_items, 0L),
        target_items = coalesce(target_items, 0L),
        no_information_items = coalesce(no_information_items, total_indicators_scope),
        baseline_display_items = coalesce(baseline_display_items, total_indicators_scope),
        status = coalesce(status, "Baseline"),
        map_country = coalesce(map_country, normalize_map_country(Pais))
      )
  } else {
    countries <- observed_countries
  }

  baseline_countries <- sum(countries$status == "Baseline", na.rm = TRUE)
  target_countries <- sum(countries$status == "Target", na.rm = TRUE)

  list(
    counts = c(
      total = total_country_base,
      baseline = baseline_countries,
      target = target_countries,
      no_information = 0
    ),
    countries = countries
  )
}

build_indicator_status_summary <- function(df, total_country_base = 32) {
  df <- df %>%
    filter(!is.na(Pais), Pais != "")

  if (nrow(df) == 0) {
    return(data.frame())
  }

  df %>%
    group_by(
      Codigo_indicador,
      Indicador,
      Indicador_doc,
      Indicador_corto,
      Tipo_indicador,
      Tipo_indicador_label,
      Actividad,
      Actividad_corta,
      Linea_estrategica
    ) %>%
    summarise(
      Paises_Baseline = n_distinct(Pais[estado_doc == "Baseline"]),
      Paises_Target = n_distinct(Pais[estado_doc == "Target"]),
      .groups = "drop"
    ) %>%
    mutate(
      Paises_Baseline = pmax(total_country_base - Paises_Target, 0),
      Total_Base_Metrica = total_country_base,
      Avance_pct = round(Paises_Baseline / total_country_base * 100, 1)
    )
}

countryBodyUI <- function(id, lang = "en", country_choices = NULL) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        6,
        div(class = "inline-filter-panel", uiOutput(ns("line_filter_ui")))
      ),
      column(
        6,
        div(
          class = "inline-filter-panel",
          selectInput(
            ns("country_select"),
            tr("sel_country", lang),
            choices = country_choices,
            width = "100%"
          )
        )
      )
    ),
    fluidRow(
      valueBoxOutput(ns("box_total"), width = 2),
      valueBoxOutput(ns("box_base"), width = 2),
      valueBoxOutput(ns("box_target"), width = 2),
      valueBoxOutput(ns("box_pct_base"), width = 3),
      valueBoxOutput(ns("box_pct_target"), width = 3)
    ),
    fluidRow(
      column(
        12,
        bs4Card(
          title = tr("strategic_line_dictionary", lang),
          width = 12,
          status = "secondary",
          div(
            style = "overflow-x: auto; max-height: 200px; overflow-y: auto;",
            tableOutput(ns("table_dict"))
          )
        )
      )
    ),
    fluidRow(
      column(
        6,
        bs4Card(
          title = tr("progress_by_target", lang),
          width = 12,
          status = "info",
          plotOutput(ns("plot_donut"))
        )
      ),
      column(
        6,
        bs4Card(
          title = tr("distribution", lang),
          width = 12,
          status = "info",
          plotOutput(ns("plot_bars"))
        )
      )
    ),
    fluidRow(
      column(
        12,
        bs4Card(
          title = tr("indicator_details", lang),
          width = 12,
          status = "primary",
          p(style = "font-size:0.9em; color:#666;", tr("tooltip_help", lang)),
          div(style = "overflow-x: auto;", tableOutput(ns("table_details")))
        )
      )
    )
  )
}

countryServer <- function(id, data, lang) {
  moduleServer(id, function(input, output, session) {
    all_filter <- get_all_filter_value()

    unfiltered_country_data <- reactive({
      req(input$country_select, data()$pais)
      data()$pais %>%
        filter(Pais == input$country_select) %>%
        filter(Tipo_indicador == "Country")
    })

    output$line_filter_ui <- renderUI({
      req(unfiltered_country_data())
      lin_nums <- sort(unique(unfiltered_country_data()$Linea_estrategica_num))
      line_choices <- c(all_filter, as.character(lin_nums))
      names(line_choices) <- c(tr("all", lang()), as.character(lin_nums))

      selectInput(
        session$ns("line_filter"),
        tr("strategic_line_filter", lang()),
        choices = line_choices,
        width = "100%"
      )
    })

    country_data <- reactive({
      req(unfiltered_country_data())
      df <- unfiltered_country_data()

      if (!is.null(input$line_filter) && input$line_filter != all_filter) {
        df <- df %>% filter(Linea_estrategica_num == as.numeric(input$line_filter))
      }

      df
    })

    output$box_total <- renderValueBox({
      req(country_data())
      valueBox(
        value = nrow(country_data()),
        subtitle = tr("total_indicators", lang()),
        icon = icon("list"),
        color = "primary"
      )
    })

    output$box_base <- renderValueBox({
      req(country_data())
      base <- sum(country_data()$estado_doc == "Baseline", na.rm = TRUE)
      valueBox(
        value = base,
        subtitle = tr("in_baseline", lang()),
        icon = icon("flag"),
        color = "success"
      )
    })

    output$box_target <- renderValueBox({
      req(country_data())
      target <- sum(country_data()$estado_doc == "Target", na.rm = TRUE)
      valueBox(
        value = target,
        subtitle = tr("in_target", lang()),
        icon = icon("check"),
        color = "warning"
      )
    })

    output$box_pct_base <- renderValueBox({
      req(country_data())
      df <- country_data()
      total <- nrow(df)
      base <- sum(df$estado_doc == "Baseline", na.rm = TRUE)
      pct <- ifelse(total > 0, round(base / total * 100, 1), 0)

      valueBox(
        value = paste0(pct, "%"),
        subtitle = tr("baseline_pct", lang()),
        icon = icon("percent"),
        color = "success"
      )
    })

    output$box_pct_target <- renderValueBox({
      req(country_data())
      df <- country_data()
      total <- nrow(df)
      target <- sum(df$estado_doc == "Target", na.rm = TRUE)
      pct <- ifelse(total > 0, round(target / total * 100, 1), 0)

      valueBox(
        value = paste0(pct, "%"),
        subtitle = tr("target_pct", lang()),
        icon = icon("percent"),
        color = "warning"
      )
    })

    output$plot_donut <- renderPlot({
      req(country_data())
      df <- country_data() %>%
        count(estado_doc) %>%
        mutate(
          frac = n / sum(n),
          ymax = cumsum(frac),
          ymin = c(0, head(ymax, n = -1)),
          labelPosition = (ymax + ymin) / 2,
          label = paste0(n, " (", round(frac * 100, 1), "%)")
        )

      if (nrow(df) == 0) return(NULL)

      ggplot(df, aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = estado_doc)) +
        geom_rect() +
        geom_text(x = 3.5, aes(y = labelPosition, label = label), size = 5, color = "white", fontface = "bold") +
        coord_polar(theta = "y") +
        xlim(c(2, 4)) +
        theme_void() +
        scale_fill_manual(values = c("Baseline" = "#28a745", "Target" = "#ffc107", "Unclassified" = "#6c757d")) +
        labs(fill = tr("status", lang()))
    })

    output$plot_bars <- renderPlot({
      req(country_data())
      df <- country_data()
      if (nrow(df) == 0) return(NULL)

      if (is.null(input$line_filter) || input$line_filter == all_filter) {
        ggplot(df, aes(x = factor(Linea_estrategica_num), fill = estado_doc)) +
          geom_bar(position = "stack") +
          theme_minimal() +
          coord_flip() +
          scale_fill_manual(values = c("Baseline" = "#28a745", "Target" = "#ffc107", "Unclassified" = "#6c757d")) +
          labs(
            x = tr("strategic_line", lang()),
            y = tr("count", lang()),
            fill = tr("status", lang()),
            title = tr("by_strategic_line", lang())
          )
      } else {
        graf_df <- df %>% distinct(Codigo_indicador, Indicador_corto, estado_doc)

        ggplot(graf_df, aes(x = stringr::str_wrap(paste(Codigo_indicador, Indicador_corto, sep = "- "), width = 50), fill = estado_doc)) +
          geom_bar(position = "dodge") +
          theme_minimal() +
          coord_flip() +
          scale_fill_manual(values = c("Baseline" = "#28a745", "Target" = "#ffc107", "Unclassified" = "#6c757d")) +
          labs(
            x = tr("indicator", lang()),
            y = tr("count", lang()),
            fill = tr("status", lang()),
            title = tr("by_indicator_grouped", lang())
          )
      }
    })

    output$table_dict <- renderTable({
      req(unfiltered_country_data())

      if (!is.null(input$line_filter) && input$line_filter != all_filter) {
        df_out <- country_data() %>%
          distinct(Codigo_indicador, Indicador) %>%
          arrange(Codigo_indicador) %>%
          mutate(Display = paste0(Codigo_indicador, " - ", Indicador)) %>%
          select(Display)
      } else {
        df_out <- unfiltered_country_data() %>%
          distinct(Num = Linea_estrategica_num, Description = Linea_estrategica) %>%
          arrange(Num) %>%
          mutate(Display = paste0(tr("line_prefix", lang()), " ", Num, " - ", Description)) %>%
          select(Display)
      }

      names(df_out) <- tr("description", lang())
      df_out
    }, colnames = FALSE)

    output$table_details <- renderTable({
      req(country_data())
      df <- country_data()

      df_out <- df %>%
        mutate(
          Tipo_indicador_visible = coalesce(Tipo_indicador_label, Tipo_indicador),
          Indicador_HT = tooltip_span(Indicador_corto, Indicador_doc),
          Actividad_HT = tooltip_span(Actividad_corta, Actividad),
          Objetivo_HT = tooltip_span(Objetivo_corta, Objetivo)
        ) %>%
        select(
          Codigo_indicador,
          Tipo_indicador = Tipo_indicador_visible,
          Indicador = Indicador_HT,
          Linea_estrategica_num,
          Linea_estrategica,
          Actividad = Actividad_HT,
          Objetivo = Objetivo_HT,
          En_linea_base_doc,
          En_meta_doc
        )

      names(df_out) <- c(
        tr("indicator_code", lang()),
        tr("indicator_type", lang()),
        tr("indicator", lang()),
        tr("line_number", lang()),
        tr("strategic_line", lang()),
        tr("activity", lang()),
        tr("objective", lang()),
        tr("baseline_flag", lang()),
        tr("target_flag", lang())
      )

      df_out
    }, sanitize.text.function = function(x) x)
  })
}

strategicLineUI <- function(id, choices = c("All" = "__all__"), lang = "en") {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        12,
        div(
          style = "padding-bottom: 15px;",
          selectInput(ns("ind_filter"), tr("sel_indicator", lang), choices = choices, width = "100%")
        )
      )
    ),
    fluidRow(
      valueBoxOutput(ns("box_total_ind"), width = 3),
      valueBoxOutput(ns("box_total_base"), width = 3),
      valueBoxOutput(ns("box_total_target"), width = 3),
      valueBoxOutput(ns("box_avg_advance"), width = 3)
    ),
    fluidRow(
      column(
        12,
        bs4Card(
          title = tr("progress_map", lang),
          width = 12,
          status = "primary",
          leafletOutput(ns("map_line"), height = "500px")
        )
      )
    ),
    fluidRow(
      column(
        12,
        bs4Card(
          title = tr("indicator_chart_total_32", lang),
          width = 12,
          status = "info",
          plotOutput(ns("plot_stacked"), height = "400px")
        )
      )
    ),
    fluidRow(
      column(
        12,
        bs4Card(
          title = tr("indicator_summary_table", lang),
          width = 12,
          status = "primary",
          p(style = "font-size:0.9em; color:#666;", tr("tooltip_help", lang)),
          div(style = "overflow-x: auto;", tableOutput(ns("table_summary")))
        )
      )
    ),
    fluidRow(
      column(
        12,
        bs4Card(
          title = tr("regional_progress_comments", lang),
          width = 12,
          status = "success",
          collapsible = TRUE,
          collapsed = TRUE,
          tableOutput(ns("table_regional"))
        )
      )
    )
  )
}

strategicLineServer <- function(id, data, lang) {
  moduleServer(id, function(input, output, session) {
    all_filter <- get_all_filter_value()
    total_country_base <- if (exists("TOTAL_COUNTRY_BASE", inherits = TRUE)) TOTAL_COUNTRY_BASE else 32
    base_countries <- if (exists("get_country_base_list", inherits = TRUE)) get_country_base_list() else character()

    line_data <- reactive({
      req(data()$pais)
      num_str <- sub("line", "", id)

      df <- data()$pais %>%
        filter(Linea_estrategica_num == as.numeric(num_str)) %>%
        filter(Tipo_indicador == "Country")

      if (!is.null(input$ind_filter) && input$ind_filter != all_filter) {
        cod_sel <- strsplit(input$ind_filter, " - ", fixed = TRUE)[[1]][1]
        df <- df %>% filter(Codigo_indicador == cod_sel)
      }

      df
    })

    agg_data <- reactive({
      req(line_data())
      build_indicator_status_summary(line_data(), total_country_base)
    })

    country_status_summary <- reactive({
      req(line_data())
      build_line_country_summary(line_data(), total_country_base, base_countries)
    })

    output$box_total_ind <- renderValueBox({
      counts <- country_status_summary()$counts
      valueBox(
        value = counts[["total"]],
        subtitle = tr("total_countries_base", lang()),
        icon = icon("list"),
        color = "primary"
      )
    })

    output$box_total_base <- renderValueBox({
      counts <- country_status_summary()$counts
      valueBox(
        value = counts[["baseline"]],
        subtitle = tr("unique_countries_baseline", lang()),
        icon = icon("flag"),
        color = "success"
      )
    })

    output$box_total_target <- renderValueBox({
      counts <- country_status_summary()$counts
      valueBox(
        value = counts[["target"]],
        subtitle = tr("unique_countries_target", lang()),
        icon = icon("check"),
        color = "warning"
      )
    })

    output$box_avg_advance <- renderValueBox({
      df <- agg_data()
      val <- if (nrow(df) > 0) pull(df, Avance_pct) else 0
      avg_adv <- if (length(val) > 0) round(mean(val, na.rm = TRUE), 1) else 0

      valueBox(
        value = paste0(avg_adv, "%"),
        subtitle = tr("average_progress", lang()),
        icon = icon("percent"),
        color = "success"
      )
    })

    output$plot_stacked <- renderPlot({
      df <- agg_data()
      if (nrow(df) == 0) return(NULL)

      graf_df <- df %>%
        select(Codigo_indicador, Indicador_corto, Paises_Baseline, Paises_Target) %>%
        pivot_longer(
          cols = c(Paises_Baseline, Paises_Target),
          names_to = "estado_doc",
          values_to = "country_count"
        ) %>%
        mutate(
          estado_doc = recode(
            estado_doc,
            Paises_Baseline = "Baseline",
            Paises_Target = "Target"
          )
        )

      ggplot(graf_df, aes(x = stringr::str_wrap(paste(Codigo_indicador, Indicador_corto, sep = "- "), width = 50), y = country_count, fill = estado_doc)) +
        geom_col(position = "stack") +
        coord_flip() +
        theme_minimal() +
        scale_fill_manual(values = c("Baseline" = "#28a745", "Target" = "#ffc107")) +
        labs(
          x = tr("indicator", lang()),
          y = tr("unique_countries_max32", lang()),
          fill = tr("status", lang())
        )
    })

    output$table_summary <- renderTable({
      df <- agg_data()
      if (nrow(df) == 0) {
        return(data.frame(Message = tr("no_data_line", lang())))
      }

      df_out <- df %>%
        mutate(
          Tipo_indicador_visible = coalesce(Tipo_indicador_label, Tipo_indicador),
          Indicador_HT = tooltip_span(Indicador_corto, Indicador_doc)
        ) %>%
        select(Codigo_indicador, Tipo_indicador = Tipo_indicador_visible, Indicador = Indicador_HT, Paises_Baseline, Paises_Target, Avance_pct) %>%
        mutate(Avance_pct = paste0(Avance_pct, "%"))

      names(df_out) <- c(
        tr("indicator_code", lang()),
        tr("indicator_type", lang()),
        tr("indicator", lang()),
        tr("countries_baseline", lang()),
        tr("countries_target", lang()),
        tr("progress_percent", lang())
      )

      df_out
    }, sanitize.text.function = function(x) x)

    output$map_line <- renderLeaflet({
      country_summary <- country_status_summary()$countries
      if (nrow(country_summary) == 0) {
        return(leaflet() %>% addProviderTiles(providers$CartoDB.Positron) %>% setView(lng = -80, lat = 10, zoom = 3))
      }

      coords <- get_paho_coords()
      map_df <- country_summary %>%
        left_join(coords, by = c("map_country" = "Pais")) %>%
        filter(!is.na(lat))

      pal <- colorFactor(
        palette = c("Baseline" = "#28a745", "Target" = "#ffc107"),
        domain = c("Baseline", "Target")
      )

      leaflet(map_df) %>%
        addProviderTiles(providers$CartoDB.Positron) %>%
        setView(lng = -80, lat = 10, zoom = 3) %>%
        addCircleMarkers(
          ~lon, ~lat,
          radius = 8,
          color = ~pal(status),
          fillOpacity = 0.8,
          popup = ~paste0(
            "<b>", Pais, "</b><br>",
            tr("status", lang()), ": ", status, "<br>",
            tr("in_baseline", lang()), ": ", baseline_display_items, "<br>",
            tr("in_target", lang()), ": ", target_items, "<br>",
            tr("progress_percent", lang()), ": ", round((baseline_display_items / (baseline_display_items + target_items)) * 100, 1), "%"
          ),
          label = ~paste0(Pais, " - ", status)
        ) %>%
        addLegend("bottomright", pal = pal, values = ~status, title = tr("status", lang()), opacity = 1)
    })

    output$table_regional <- renderTable({
      req(data()$regional)
      df_reg <- data()$regional
      num_str <- sub("line", "", id)

      df_reg <- df_reg %>% filter(Linea_estrategica_num == as.numeric(num_str))

      cols <- c(
        "Codigo_indicador",
        "Indicador",
        "Actividad",
        "Objetivo",
        "Fecha_actualizacion"
      )
      cols_present <- intersect(cols, names(df_reg))

      res <- df_reg %>%
        select(all_of(cols_present)) %>%
        mutate(across(everything(), ~ifelse(is.na(.), tr("no_operational_update", lang()), .)))

      if (nrow(res) == 0) {
        return(data.frame(Message = tr("no_regional_progress", lang())))
      }

      pretty_names <- c(
        Codigo_indicador = tr("indicator_code", lang()),
        Indicador = tr("indicator", lang()),
        Actividad = tr("activity", lang()),
        Objetivo = tr("objective", lang()),
        Fecha_actualizacion = tr("updated_at", lang())
      )

      names(res) <- unname(pretty_names[names(res)])
      res
    })
  })
}
