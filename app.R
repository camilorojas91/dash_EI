# Global Setup
library(shiny)
library(bs4Dash)
library(dplyr)
library(tidyr)
library(stringr)
library(readxl)
library(ggplot2)
library(leaflet)

source("R/helpers.R")
source("R/modules.R")

data_file <- "results-survey437284.csv"
content_translation_file <- "data/indicator_content_translations.csv"
content_translations <- load_content_translations(content_translation_file)
app_data_raw <- load_data(data_file)
app_data <- localize_data_bundle(app_data_raw, "en", content_translations)

localize_app_data <- function(lang = "en") {
  localize_data_bundle(app_data_raw, lang, content_translations)
}

translations <- read.csv("data/translations.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")

ALL_FILTER_VALUE <- "__all__"
TOTAL_COUNTRY_BASE <- 32

tr <- function(id, lang = "en") {
  if (is.null(lang) || !lang %in% names(translations)) {
    lang <- "en"
  }

  res <- translations[translations$id == id, lang]
  if (length(res) == 0) return(id)
  res
}

# UI Definition
ui <- bs4DashPage(
  dark = NULL,
  help = NULL,
  fullscreen = FALSE,
  scrollToTop = TRUE,
  header = bs4DashNavbar(
    title = NULL,
    leftUi = uiOutput("topbar_brand"),
    rightUi = uiOutput("topbar_logo"),
    skin = "dark",
    status = "primary",
    border = TRUE,
    sidebarIcon = NULL,
    controlbarIcon = NULL,
    fixed = TRUE
  ),
  sidebar = bs4DashSidebar(
    disable = TRUE
  ),
  body = bs4DashBody(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
      tags$script(HTML("
        (function() {
          function updateHeaderHeight() {
            var header = document.querySelector('.main-header');
            if (!header) return;
            var height = Math.ceil(header.getBoundingClientRect().height);
            document.documentElement.style.setProperty('--ops-header-height', height + 'px');
          }

          function initHeaderObserver() {
            updateHeaderHeight();
            var header = document.querySelector('.main-header');
            if (!header || !window.ResizeObserver) return;
            var observer = new ResizeObserver(function() {
              updateHeaderHeight();
            });
            observer.observe(header);
          }

          document.addEventListener('DOMContentLoaded', function() {
            initHeaderObserver();
            window.addEventListener('resize', updateHeaderHeight);
            setTimeout(updateHeaderHeight, 100);
            setTimeout(updateHeaderHeight, 500);
          });

          document.addEventListener('shiny:connected', function() {
            setTimeout(updateHeaderHeight, 100);
            setTimeout(updateHeaderHeight, 500);
          });
        })();
      "))
    ),
    div(
      class = "dashboard-header-spacer",
      div(class = "dashboard-top-spacer"),
      #div(class = "dashboard-top-spacer"),
      #div(class = "dashboard-top-spacer"),
      div(class = "dashboard-top-spacer")
    ),
    uiOutput("dashboard_toolbar"),
    uiOutput("body_content")
  ),
  footer = bs4DashFooter(
    left = textOutput("footer_copyright"),
    right = textOutput("footer_version")
  )
)

# Server Logic
server <- function(input, output, session) {
  lang <- reactive({
    if (is.null(input$language)) "en" else input$language
  })

  app_data_localized <- reactive({
    localize_app_data(lang())
  })

  line_definitions <- reactive({
    req(app_data_localized()$pais)
    app_data_localized()$pais %>%
      distinct(Linea_estrategica_num, Linea_estrategica) %>%
      filter(Linea_estrategica_num %in% 1:4) %>%
      filter(!is.na(Linea_estrategica_num), !is.na(Linea_estrategica), Linea_estrategica != "") %>%
      arrange(Linea_estrategica_num)
  })

  output$topbar_brand <- renderUI({
    tags$li(
      class = "nav-item topbar-brand-item",
      div(
        class = "topbar-brand",
        div(
          class = "topbar-brand__copy",
          tags$span(class = "topbar-brand__eyebrow", tr("dashboard_eyebrow", lang())),
          tags$span(class = "topbar-brand__title", tr("dashboard_title", lang())),
          tags$span(class = "topbar-brand__subtitle", tr("dashboard_subtitle", lang()))
        )
      )
    )
  })

  output$topbar_logo <- renderUI({
    tags$li(
      class = "nav-item topbar-logo-item",
      div(
        class = "topbar-logo-wrap",
        tags$img(
          class = "topbar-logo",
          src = "ops_logo.png",
          alt = "PAHO logo"
        )
      )
    )
  })

  output$dashboard_toolbar <- renderUI({
    mode_selected <- if (is.null(input$app_mode)) "line" else input$app_mode
    lang_selected <- if (is.null(input$language)) "en" else input$language

    div(
      class = "dashboard-toolbar",
      div(
        class = "dashboard-toolbar__control",
        tags$div(
          class = "dashboard-toolbar__label",
          tr("analysis_mode", lang())
        ),
        selectInput(
          "app_mode",
          NULL,
          choices = setNames(
            c("line", "country"),
            c(tr("by_strategic_line", lang()), tr("by_country", lang()))
          ),
          selected = mode_selected,
          width = "240px"
        )
      ),
      div(
        class = "dashboard-toolbar__control dashboard-toolbar__language",
        tags$div(
          class = "dashboard-toolbar__label",
          tr("language_label", lang())
        ),
        selectInput(
          "language",
          NULL,
          choices = c("English" = "en", "Spanish" = "es", "Portuguese" = "pt"),
          selected = lang_selected,
          width = "200px"
        )
      )
    )
  })

  get_indicator_choices <- function(line_num, lang_value) {
    df_line <- app_data_localized()$pais %>%
      filter(Linea_estrategica_num == line_num) %>%
      filter(Tipo_indicador == "Country") %>%
      distinct(Codigo_indicador, Indicador) %>%
      arrange(Codigo_indicador)

    indicator_labels <- paste(df_line$Codigo_indicador, df_line$Indicador, sep = " - ")
    choices <- c(ALL_FILTER_VALUE, indicator_labels)
    names(choices) <- c(tr("all", lang_value), indicator_labels)
    choices
  }

  output$body_content <- renderUI({
    mode <- input$app_mode
    if (is.null(mode)) mode <- "line"
    paises <- sort(unique(app_data_localized()$pais$Pais))
    paises <- paises[!is.na(paises) & paises != ""]

    if (mode == "line") {
      line_defs <- line_definitions()
      tabs <- lapply(seq_len(nrow(line_defs)), function(i) {
        line_num <- line_defs$Linea_estrategica_num[i]
        tabPanel(
          title = paste(tr("line_prefix", lang()), line_num),
          value = paste0("line", line_num),
          strategicLineUI(
            paste0("line", line_num),
            choices = get_indicator_choices(line_num, lang()),
            lang = lang()
          )
        )
      })

      tagList(
        fluidRow(
          column(
            12,
            bs4Card(
              title = tr("strategic_line_dictionary", lang()),
              width = 12,
              status = "secondary",
              div(
                style = "overflow-x: auto; max-height: 200px; overflow-y: auto;",
                tableOutput("line_mode_dictionary")
              )
            )
          )
        )
      ,
        div(
          class = "line-tabs-shell",
          do.call(
            tabsetPanel,
            c(
              list(id = "line_tabs", type = "pills"),
              tabs
            )
          )
        )
      )
    } else {
      countryBodyUI("country_module", lang(), country_choices = paises)
    }
  })

  output$line_mode_dictionary <- renderTable({
    df_out <- line_definitions() %>%
      transmute(Display = paste0(tr("line_prefix", lang()), " ", Linea_estrategica_num, " - ", Linea_estrategica))

    names(df_out) <- tr("description", lang())
    df_out
  }, colnames = FALSE)

  output$footer_copyright <- renderText({ tr("footer_copy", lang()) })
  output$footer_version <- renderText({ tr("footer_right", lang()) })

  for (line_num in 1:4) {
    local({
      current_line <- line_num
      strategicLineServer(paste0("line", current_line), app_data_localized, lang)
    })
  }

  countryServer("country_module", app_data_localized, lang)
}

shinyApp(ui, server)
