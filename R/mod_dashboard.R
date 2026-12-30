############################################################
# mod_dashboard.R
# Monitor Dinamico 2.0 - Editorial & Data Storytelling
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

GRAV_COLORS <- c(
  "extrema"    = "#991B1B",
  "muito alta" = "#C2410C",
  "alta"       = "#B45309",
  "media"      = "#1D4ED8",
  "baixa"      = "#0F766E",
  "indefinida" = "#64748B"
)

EDITORIAL_PALETTE <- c(
  "#1B365D", "#0F766E", "#991B1B", "#B45309",
  "#475569", "#2563EB", "#C2410C", "#64748B"
)

grav_badge_html <- function(grav) {
  g <- tolower(trimws(ifelse(is.na(grav) | !nzchar(grav), "indefinida", as.character(grav))))
  cls <- dplyr::case_when(
    g == "extrema"             ~ "grav-extrema",
    g == "muito alta"          ~ "grav-muito-alta",
    g == "alta"                ~ "grav-alta",
    g %in% c("media", "média") ~ "grav-media",
    g == "baixa"               ~ "grav-baixa",
    TRUE                       ~ "grav-indefinida"
  )
  sprintf("<span class='grav-badge %s'>%s</span>", cls, htmltools::htmlEscape(g))
}

titulo_link_html <- function(titulo, url) {
  tit_safe <- htmltools::htmlEscape(ifelse(is.na(titulo), "(sem título)", as.character(titulo)))
  url_str  <- ifelse(is.na(url), "", trimws(as.character(url)))
  valido   <- grepl("^https?://", url_str, ignore.case = TRUE)
  ifelse(
    valido,
    sprintf(
      "<a class='news-link' href='%s' target='_blank' rel='noopener noreferrer'>%s</a>",
      htmltools::htmlEscape(url_str, attribute = TRUE),
      tit_safe
    ),
    tit_safe
  )
}

mod_dashboard_ui <- function(id) {
  ns <- NS(id)

  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      title = tags$span(icon("sliders-h"), " Filtros Analíticos"),
      width = 305,
      open = "desktop",
      textInput(
        ns("filtro_busca"),
        label = "Buscar no título:",
        placeholder = "Ex.: zona leste, Manaus, arma..."
      ),
      dateRangeInput(
        ns("filtro_data"),
        "Período:",
        start = as.Date(format(Sys.Date(), "%Y-01-01")),
        end   = Sys.Date(),
        format = "dd/mm/yyyy",
        language = "pt-BR"
      ),
      div(
        class = "d-flex flex-wrap gap-1 mb-2",
        actionButton(ns("btn_range_ano"), "Todo período", class = "btn btn-outline-secondary btn-sm"),
        actionButton(ns("btn_range_90d"), "90d", class = "btn btn-outline-secondary btn-sm"),
        actionButton(ns("btn_range_30d"), "30d", class = "btn btn-outline-secondary btn-sm")
      ),
      checkboxInput(ns("filtro_violento"), "Apenas crimes violentos", value = TRUE),
      checkboxInput(ns("filtro_vida"), "Apenas crimes letais (CLV)", value = FALSE),
      checkboxInput(ns("filtro_eventos_unicos"), "Deduplicar eventos cross-portal", value = FALSE),
      selectInput(
        ns("filtro_portal"),
        "Portais:",
        choices = NULL,
        multiple = TRUE,
        selectize = TRUE
      ),
      selectInput(ns("filtro_municipio"), "Município (AM):", choices = "Todos"),
      selectInput(ns("filtro_zona"), "Zona de Manaus:", choices = "Todas"),
      selectInput(ns("filtro_categoria"), "Categoria:", choices = "Todas"),
      selectInput(ns("filtro_tipo"), "Tipo de crime:", choices = "Todos"),
      selectInput(
        ns("filtro_gravidade"),
        "Gravidade:",
        choices = c("Todas", "extrema", "muito alta", "alta", "media", "baixa", "indefinida")
      ),
      selectInput(ns("filtro_genero"), "Gênero da vítima:", choices = "Todos"),
      div(
        class = "d-grid gap-2 mt-2",
        actionButton(ns("btn_limpar"), "Limpar filtros", icon = icon("eraser"), class = "btn btn-outline-secondary btn-sm"),
        downloadButton(ns("btn_download_csv"), "Baixar recorte (CSV)", class = "btn btn-outline-primary btn-sm"),
        actionButton(ns("btn_refresh"), "Atualizar base", icon = icon("sync"), class = "btn btn-primary btn-sm")
      ),
      tags$hr(),
      h6(class = "text-muted mb-1", "Cobertura na base"),
      tableOutput(ns("tab_resumo_portal"))
    ),

    # 1. Piramide Invertida: Resumo Narrativo Automatico (Storytelling)
    uiOutput(ns("story_brief")),

    # 2. KPIs Editoriais Minimalistas (Regra 60-30-10)
    bslib::layout_column_wrap(
      width = 1 / 4,
      fill = FALSE,
      class = "mb-3",
      div(
        class = "kpi-editorial",
        div(class = "kpi-editorial-label", "Notícias no recorte"),
        div(class = "kpi-editorial-value", textOutput(ns("kpi_total"), inline = TRUE)),
        div(class = "kpi-editorial-sub", textOutput(ns("kpi_periodo"), inline = TRUE))
      ),
      div(
        class = "kpi-editorial kpi-letal",
        div(class = "kpi-editorial-label", "Crimes letais (CLV)"),
        div(class = "kpi-editorial-value", textOutput(ns("kpi_letais"), inline = TRUE)),
        div(class = "kpi-editorial-sub", textOutput(ns("kpi_letal_pct"), inline = TRUE))
      ),
      div(
        class = "kpi-editorial kpi-alerta",
        div(class = "kpi-editorial-label", "Gravidade crítica"),
        div(class = "kpi-editorial-value", textOutput(ns("kpi_criticos"), inline = TRUE)),
        div(class = "kpi-editorial-sub", textOutput(ns("kpi_criticos_pct"), inline = TRUE))
      ),
      div(
        class = "kpi-editorial kpi-teal",
        div(class = "kpi-editorial-label", "Portais ativos no recorte"),
        div(class = "kpi-editorial-value", textOutput(ns("kpi_portais"), inline = TRUE)),
        div(class = "kpi-editorial-sub", textOutput(ns("kpi_top_tipos"), inline = TRUE))
      )
    ),

    # 3. Cards Analiticos com Subtitulos de Achado (Takeaways)
    bslib::navset_card_tab(
      id = ns("tabs_dyn"),
      full_screen = TRUE,
      bslib::nav_panel(
        title = tagList(icon("chart-line"), " Tendência Temporal"),
        div(class = "story-takeaway", textOutput(ns("takeaway_serie"))),
        div(
          class = "d-flex flex-wrap align-items-center gap-3 mb-2",
          radioButtons(
            ns("serie_gran"),
            label = NULL,
            choices = c("Diária" = "day", "Semanal" = "week", "Mensal" = "month"),
            selected = "day",
            inline = TRUE
          ),
          checkboxInput(ns("serie_mm"), "Média móvel (7 períodos)", value = TRUE),
          checkboxInput(ns("serie_acum"), "Curva acumulada", value = FALSE)
        ),
        plotly::plotlyOutput(ns("plot_serie"), height = "420px")
      ),
      bslib::nav_panel(
        title = tagList(icon("map-marked-alt"), " Território (AM)"),
        bslib::layout_column_wrap(
          width = 1 / 2,
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Zonas de Manaus Mais Citadas"),
            plotly::plotlyOutput(ns("plot_zonas_manaus"), height = "400px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Top 10 Municípios do Interior do AM"),
            plotly::plotlyOutput(ns("plot_municipios_am"), height = "400px")
          )
        )
      ),
      bslib::nav_panel(
        title = tagList(icon("chart-bar"), " Composição & Gravidade"),
        bslib::layout_column_wrap(
          width = 1 / 2,
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Top 15 Tipos de Crime (cor = gravidade)"),
            div(class = "story-takeaway px-2 pt-1", textOutput(ns("takeaway_tipo"))),
            plotly::plotlyOutput(ns("plot_tipo"), height = "410px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Ranking por Categoria (destaque na líder)"),
            div(class = "story-takeaway px-2 pt-1", textOutput(ns("takeaway_categoria"))),
            plotly::plotlyOutput(ns("plot_categoria"), height = "410px")
          )
        )
      ),
      bslib::nav_panel(
        title = tagList(icon("users"), " Perfil & Cobertura Midiática"),
        bslib::layout_column_wrap(
          width = 1 / 2,
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Perfil das Vítimas (Gênero × Faixa Etária)"),
            plotly::plotlyOutput(ns("plot_perfil"), height = "400px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Viés de Cobertura (Portal × Categoria)"),
            plotly::plotlyOutput(ns("plot_portal_cat"), height = "400px")
          )
        )
      ),
      bslib::nav_panel(
        title = tagList(icon("table"), " Evidências (Notícias)"),
        tags$small(class = "text-muted d-block mb-2", "Unidade de análise: notícia publicada. Clique no título para abrir a fonte original."),
        DT::DTOutput(ns("tab_todas"))
      )
    )
  )
}

mod_dashboard_server <- function(id, dados_enr) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    busca_debounced <- debounce(reactive(input$filtro_busca), 300)

    observeEvent(dados_enr(), {
      df <- dados_enr()
      if (is.null(df) || nrow(df) == 0) return()

      datas_validas <- df$data_pub[!is.na(df$data_pub)]
      start_default <- if (length(datas_validas) > 0) min(datas_validas) else as.Date(format(Sys.Date(), "%Y-01-01"))
      end_default   <- if (length(datas_validas) > 0) max(datas_validas) else Sys.Date()

      updateDateRangeInput(session, "filtro_data", start = start_default, end = end_default)

      portais <- sort(unique(na.omit(df$portal)))
      updateSelectInput(session, "filtro_portal", choices = portais, selected = character(0))

      cats <- sort(unique(na.omit(df$categoria)))
      updateSelectInput(session, "filtro_categoria", choices = c("Todas", cats), selected = "Todas")

      tipos <- sort(unique(na.omit(df$tipo_principal)))
      updateSelectInput(session, "filtro_tipo", choices = c("Todos", tipos), selected = "Todos")

      gravs <- sort(unique(na.omit(df$gravidade)))
      updateSelectInput(session, "filtro_gravidade", choices = c("Todas", gravs), selected = "Todas")

      generos <- sort(unique(na.omit(df$genero_vitima)))
      updateSelectInput(session, "filtro_genero", choices = c("Todos", generos), selected = "Todos")

      if ("municipio_am" %in% names(df)) {
        muns <- sort(unique(na.omit(df$municipio_am)))
        updateSelectInput(session, "filtro_municipio", choices = c("Todos", muns), selected = "Todos")
      }
      if ("zona_manaus" %in% names(df)) {
        zonas <- sort(unique(na.omit(df$zona_manaus)))
        updateSelectInput(session, "filtro_zona", choices = c("Todas", zonas), selected = "Todas")
      }
    }, ignoreNULL = FALSE)

    observeEvent(input$btn_refresh, {
      dados_enr(carregar_principal())
      showNotification("Base recarregada do disco.", type = "message")
    })

    observeEvent(input$btn_range_ano, {
      df <- dados_enr()
      datas_validas <- if (!is.null(df) && "data_pub" %in% names(df)) df$data_pub[!is.na(df$data_pub)] else as.Date(character())
      start_dt <- if (length(datas_validas) > 0) min(datas_validas) else as.Date(format(Sys.Date(), "%Y-01-01"))
      end_dt   <- if (length(datas_validas) > 0) max(datas_validas) else Sys.Date()
      updateDateRangeInput(session, "filtro_data", start = start_dt, end = end_dt)
    })

    observeEvent(input$btn_range_90d, {
      df <- dados_enr()
      ref <- if (!is.null(df) && any(!is.na(df$data_pub))) max(df$data_pub, na.rm = TRUE) else Sys.Date()
      updateDateRangeInput(session, "filtro_data", start = ref - 90, end = ref)
    })

    observeEvent(input$btn_range_30d, {
      df <- dados_enr()
      ref <- if (!is.null(df) && any(!is.na(df$data_pub))) max(df$data_pub, na.rm = TRUE) else Sys.Date()
      updateDateRangeInput(session, "filtro_data", start = ref - 30, end = ref)
    })

    observeEvent(input$btn_limpar, {
      df <- dados_enr()
      datas_validas <- if (!is.null(df) && "data_pub" %in% names(df)) df$data_pub[!is.na(df$data_pub)] else as.Date(character())
      start_dt <- if (length(datas_validas) > 0) min(datas_validas) else as.Date(format(Sys.Date(), "%Y-01-01"))
      end_dt   <- if (length(datas_validas) > 0) max(datas_validas) else Sys.Date()

      updateTextInput(session, "filtro_busca", value = "")
      updateDateRangeInput(session, "filtro_data", start = start_dt, end = end_dt)
      updateCheckboxInput(session, "filtro_violento", value = TRUE)
      updateCheckboxInput(session, "filtro_vida", value = FALSE)
      updateCheckboxInput(session, "filtro_eventos_unicos", value = FALSE)
      updateSelectInput(session, "filtro_portal", selected = character(0))
      updateSelectInput(session, "filtro_municipio", selected = "Todos")
      updateSelectInput(session, "filtro_zona", selected = "Todas")
      updateSelectInput(session, "filtro_categoria", selected = "Todas")
      updateSelectInput(session, "filtro_tipo", selected = "Todos")
      updateSelectInput(session, "filtro_gravidade", selected = "Todas")
      updateSelectInput(session, "filtro_genero", selected = "Todos")
    })

    output$tab_resumo_portal <- renderTable({
      df <- dados_enr()
      if (is.null(df) || nrow(df) == 0) return(NULL)
      df %>%
        filter(!is.na(data_pub)) %>%
        group_by(Portal = portal) %>%
        summarise(
          Total = n(),
          Fim = format(max(data_pub, na.rm = TRUE), "%d/%m/%y"),
          .groups = "drop"
        ) %>%
        arrange(desc(Total))
    }, rownames = FALSE, spacing = "xs", width = "100%")

    aplicar_filtros_sem_data <- function(df) {
      if (is.null(df) || nrow(df) == 0) return(df)
      if (isTRUE(input$filtro_violento) && "crime_violento" %in% names(df)) {
        df <- df %>% filter(isTRUE(crime_violento) | crime_violento == TRUE)
      }
      if (isTRUE(input$filtro_vida) && "categoria" %in% names(df)) {
        df <- df %>% filter(categoria == "Crime Letal Violento")
      }
      if (isTRUE(input$filtro_eventos_unicos) && "possivel_duplicata_cross_portal" %in% names(df)) {
        df <- df %>% filter(!isTRUE(possivel_duplicata_cross_portal) & (is.na(possivel_duplicata_cross_portal) | !possivel_duplicata_cross_portal))
      }
      if (!is.null(input$filtro_portal) && length(input$filtro_portal) > 0) {
        df <- df %>% filter(portal %in% input$filtro_portal)
      }
      if (!is.null(input$filtro_municipio) && input$filtro_municipio != "Todos" && "municipio_am" %in% names(df)) {
        df <- df %>% filter(municipio_am == input$filtro_municipio)
      }
      if (!is.null(input$filtro_zona) && input$filtro_zona != "Todas" && "zona_manaus" %in% names(df)) {
        df <- df %>% filter(zona_manaus == input$filtro_zona)
      }
      if (!is.null(input$filtro_categoria) && input$filtro_categoria != "Todas") {
        df <- df %>% filter(categoria == input$filtro_categoria)
      }
      if (!is.null(input$filtro_tipo) && input$filtro_tipo != "Todos") {
        df <- df %>% filter(tipo_principal == input$filtro_tipo)
      }
      if (!is.null(input$filtro_gravidade) && input$filtro_gravidade != "Todas") {
        df <- df %>% filter(gravidade == input$filtro_gravidade)
      }
      if (!is.null(input$filtro_genero) && input$filtro_genero != "Todos") {
        df <- df %>% filter(genero_vitima == input$filtro_genero)
      }
      termo <- trimws(if (is.null(busca_debounced())) "" else busca_debounced())
      if (nzchar(termo) && "titulo" %in% names(df)) {
        df <- df %>% filter(stringr::str_detect(tolower(titulo), stringr::fixed(tolower(termo))))
      }
      df
    }

    dados_filt <- reactive({
      df <- aplicar_filtros_sem_data(dados_enr())
      if (is.null(df) || nrow(df) == 0) return(df)

      if (!is.null(input$filtro_data) && length(input$filtro_data) == 2 && !any(is.na(input$filtro_data))) {
        d1 <- as.Date(input$filtro_data[1])
        d2 <- as.Date(input$filtro_data[2])
        df <- df %>% filter(!is.na(data_pub), data_pub >= d1, data_pub <= d2)
      }
      df
    })

    # Periodo imediatamente anterior (mesma duracao) para calculo de delta
    delta_periodo <- reactive({
      df_all <- aplicar_filtros_sem_data(dados_enr())
      df_cur <- dados_filt()
      if (is.null(df_all) || is.null(df_cur) || nrow(df_cur) == 0) return(NULL)
      if (is.null(input$filtro_data) || length(input$filtro_data) != 2 || any(is.na(input$filtro_data))) return(NULL)

      d1 <- as.Date(input$filtro_data[1])
      d2 <- as.Date(input$filtro_data[2])
      span <- as.integer(d2 - d1)
      if (is.na(span) || span < 1 || span > 366) return(NULL)

      prev_d2 <- d1 - 1
      prev_d1 <- prev_d2 - span
      n_prev <- nrow(df_all %>% filter(!is.na(data_pub), data_pub >= prev_d1, data_pub <= prev_d2))
      if (n_prev == 0) return(NULL)

      pct <- round(100 * (nrow(df_cur) - n_prev) / n_prev, 1)
      list(n_prev = n_prev, pct = pct)
    })

    # Resumo Narrativo Automatico (Piramide Invertida)
    output$story_brief <- renderUI({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0) {
        return(div(
          class = "story-brief",
          div(class = "story-brief-kicker", "Síntese do Recorte"),
          p(class = "story-brief-text", "Nenhuma notícia encontrada para os filtros atuais. Experimente ampliar o período ou clicar em 'Limpar filtros'.")
        ))
      }

      n_tot <- nrow(df)
      dmin <- format(min(df$data_pub, na.rm = TRUE), "%d/%m/%Y")
      dmax <- format(max(df$data_pub, na.rm = TRUE), "%d/%m/%Y")
      n_letais <- sum(df$categoria == "Crime Letal Violento", na.rm = TRUE)
      pct_letal <- round(100 * n_letais / n_tot, 1)

      top_tipos <- df %>%
        count(tipo_principal, sort = TRUE) %>%
        head(2)
      texto_tipos <- if (nrow(top_tipos) >= 2) {
        pct_top2 <- round(100 * sum(top_tipos$n) / n_tot, 1)
        sprintf(
          "%s (%d) e %s (%d) concentram %s%% das ocorrências.",
          top_tipos$tipo_principal[1], top_tipos$n[1],
          top_tipos$tipo_principal[2], top_tipos$n[2],
          format(pct_top2, decimal.mark = ",")
        )
      } else {
        sprintf("Tipo predominante: %s (%d).", top_tipos$tipo_principal[1], top_tipos$n[1])
      }

      top_portal <- df %>% count(portal, sort = TRUE) %>% slice(1)
      delta <- delta_periodo()
      texto_delta <- if (!is.null(delta)) {
        sinal <- if (delta$pct > 0) "▲ +" else if (delta$pct < 0) "▼ " else "• "
        sprintf(" (%s%s%% vs. período anterior)", sinal, format(delta$pct, decimal.mark = ","))
      } else {
        ""
      }

      div(
        class = "story-brief",
        div(class = "story-brief-kicker", "Síntese Executiva do Recorte"),
        p(
          class = "story-brief-text",
          sprintf(
            "Entre %s e %s, o monitor registrou %s notícias%s, das quais %s (%s%%) correspondem a crimes letais violentos. %s Maior volume de cobertura: %s (%d registros).",
            dmin, dmax,
            format(n_tot, big.mark = ".", decimal.mark = ","),
            texto_delta,
            format(n_letais, big.mark = ".", decimal.mark = ","),
            format(pct_letal, decimal.mark = ","),
            texto_tipos,
            top_portal$portal[1], top_portal$n[1]
          )
        )
      )
    })

    # KPIs
    output$kpi_total <- renderText({
      df <- dados_filt()
      if (is.null(df)) return("0")
      format(nrow(df), big.mark = ".", decimal.mark = ",")
    })

    output$kpi_periodo <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0) return("Sem dados no recorte")
      delta <- delta_periodo()
      base_txt <- sprintf(
        "%s a %s",
        format(min(df$data_pub, na.rm = TRUE), "%d/%m/%Y"),
        format(max(df$data_pub, na.rm = TRUE), "%d/%m/%Y")
      )
      if (!is.null(delta)) {
        sinal <- if (delta$pct > 0) "▲ +" else if (delta$pct < 0) "▼ " else ""
        return(sprintf("%s (%s%s%%)", base_txt, sinal, format(delta$pct, decimal.mark = ",")))
      }
      base_txt
    })

    output$kpi_letais <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0 || !"categoria" %in% names(df)) return("0")
      format(sum(df$categoria == "Crime Letal Violento", na.rm = TRUE), big.mark = ".", decimal.mark = ",")
    })

    output$kpi_letal_pct <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0 || !"categoria" %in% names(df)) return("")
      pct <- round(100 * sum(df$categoria == "Crime Letal Violento", na.rm = TRUE) / nrow(df), 1)
      sprintf("%s%% do recorte", format(pct, decimal.mark = ","))
    })

    output$kpi_criticos <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0 || !"gravidade" %in% names(df)) return("0")
      n_crit <- sum(df$gravidade %in% c("extrema", "muito alta"), na.rm = TRUE)
      format(n_crit, big.mark = ".", decimal.mark = ",")
    })

    output$kpi_criticos_pct <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0 || !"gravidade" %in% names(df)) return("")
      n_crit <- sum(df$gravidade %in% c("extrema", "muito alta"), na.rm = TRUE)
      pct <- round(100 * n_crit / nrow(df), 1)
      sprintf("%s%% extrema ou muito alta", format(pct, decimal.mark = ","))
    })

    output$kpi_portais <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0) return("0")
      as.character(dplyr::n_distinct(df$portal))
    })

    output$kpi_top_tipos <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0) return("Sem tipos predominantes")
      top <- df %>% count(tipo_principal, sort = TRUE) %>% head(2) %>% pull(tipo_principal)
      paste("Líderes:", paste(top, collapse = " · "))
    })

    # Subtitulos de Achado (Takeaways)
    output$takeaway_serie <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0) return("")
      gran <- if (is.null(input$serie_gran)) "day" else input$serie_gran
      serie <- df %>%
        filter(!is.na(data_pub)) %>%
        mutate(periodo = lubridate::floor_date(data_pub, unit = gran)) %>%
        count(periodo, name = "n")
      if (nrow(serie) == 0) return("")
      pico <- serie[which.max(serie$n), ]
      media <- round(mean(serie$n), 1)
      sprintf(
        "Média do recorte: %s notícias/período · Pico máximo registrado em %s (%d notícias).",
        format(media, decimal.mark = ","),
        format(pico$periodo, "%d/%m/%Y"),
        pico$n
      )
    })

    output$takeaway_tipo <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0) return("")
      top <- df %>% count(tipo_principal, sort = TRUE) %>% head(1)
      pct <- round(100 * top$n[1] / nrow(df), 1)
      sprintf("%s lidera o recorte com %s%% (%d registros).", top$tipo_principal[1], format(pct, decimal.mark = ","), top$n[1])
    })

    output$takeaway_categoria <- renderText({
      df <- dados_filt()
      if (is.null(df) || nrow(df) == 0) return("")
      top <- df %>% count(categoria, sort = TRUE) %>% head(1)
      pct <- round(100 * top$n[1] / nrow(df), 1)
      sprintf("Categoria dominante: %s (%s%% do total).", top$categoria[1], format(pct, decimal.mark = ","))
    })

    # Grafico 1: Serie Temporal com linha de media e anotacao de pico
    output$plot_serie <- plotly::renderPlotly({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0, "Sem dados no recorte selecionado."))

      gran <- if (is.null(input$serie_gran)) "day" else input$serie_gran
      serie <- df %>%
        filter(!is.na(data_pub)) %>%
        mutate(periodo = lubridate::floor_date(data_pub, unit = gran)) %>%
        count(periodo, name = "n") %>%
        arrange(periodo)

      validate(need(nrow(serie) > 0, "Sem datas válidas no recorte."))

      usar_acum <- isTRUE(input$serie_acum)
      if (usar_acum) {
        serie$y_plot <- cumsum(serie$n)
        return(
          plotly::plot_ly(serie, x = ~periodo) %>%
            plotly::add_trace(
              y = ~y_plot,
              type = "scatter",
              mode = "lines",
              fill = "tozeroy",
              fillcolor = "rgba(27, 54, 93, 0.12)",
              name = "Notícias (acumulado)",
              line = list(color = "#1B365D", width = 2.5),
              hovertemplate = "<b>%{x|%d/%m/%Y}</b><br>Acumulado: %{y:,}<extra></extra>"
            ) %>%
            plotly::layout(
              xaxis = list(title = "Período", showgrid = FALSE),
              yaxis = list(title = "Notícias acumuladas", rangemode = "tozero", gridcolor = "rgba(148,163,184,0.2)"),
              legend = list(orientation = "h", y = 1.09),
              hovermode = "x unified",
              margin = list(t = 35, r = 20)
            )
        )
      }

      media_val <- mean(serie$n)
      pico <- serie[which.max(serie$n), ]

      if (nrow(serie) >= 3) {
        k <- min(7L, nrow(serie))
        serie$mm <- as.numeric(stats::filter(serie$n, rep(1 / k, k), sides = 1))
      } else {
        serie$mm <- NA_real_
      }

      p <- plotly::plot_ly(serie, x = ~periodo) %>%
        plotly::add_trace(
          y = ~n,
          type = "scatter",
          mode = "lines+markers",
          name = "Notícias",
          line = list(color = "#1B365D", width = 2),
          marker = list(color = "#1B365D", size = 5),
          hovertemplate = "<b>%{x|%d/%m/%Y}</b><br>Notícias: %{y}<extra></extra>"
        ) %>%
        plotly::add_lines(
          y = rep(media_val, nrow(serie)),
          name = sprintf("Média (%.1f)", media_val),
          line = list(color = "#94A3B8", width = 1.5, dash = "dash"),
          hoverinfo = "skip"
        )

      if (isTRUE(input$serie_mm) && any(!is.na(serie$mm))) {
        p <- p %>%
          plotly::add_lines(
            y = ~mm,
            name = "Média móvel (7)",
            line = list(color = "#0F766E", width = 2.5),
            hovertemplate = "<b>%{x|%d/%m/%Y}</b><br>Média móvel: %{y:.1f}<extra></extra>"
          )
      }

      p %>%
        plotly::layout(
          xaxis = list(title = "Período", showgrid = FALSE),
          yaxis = list(title = "Notícias", rangemode = "tozero", gridcolor = "rgba(148,163,184,0.2)"),
          legend = list(orientation = "h", y = 1.09),
          hovermode = "x unified",
          annotations = list(
            list(
              x = pico$periodo,
              y = pico$n,
              text = sprintf("Pico: %d (%s)", pico$n, format(pico$periodo, "%d/%m")),
              showarrow = TRUE,
              arrowhead = 2,
              ax = 0,
              ay = -32,
              font = list(color = "#991B1B", size = 11),
              arrowcolor = "#991B1B"
            )
          ),
          margin = list(t = 40, r = 20)
        )
    })

    # Grafico Territorial 1: Zonas de Manaus
    output$plot_zonas_manaus <- plotly::renderPlotly({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0 && "zona_manaus" %in% names(df),
                    "Sem menções explícitas às zonas de Manaus no recorte."))
      tab <- df %>%
        filter(!is.na(zona_manaus), zona_manaus != "Não informado") %>%
        count(zona_manaus, sort = TRUE)
      validate(need(nrow(tab) > 0, "Nenhuma zona de Manaus citada neste recorte."))

      tab <- tab %>% mutate(
        zona_manaus = forcats::fct_reorder(zona_manaus, n),
        cor = ifelse(row_number() == 1L, "#991B1B", "#1B365D")
      )
      plotly::plot_ly(
        tab, x = ~n, y = ~zona_manaus, type = "bar", orientation = "h",
        marker = list(color = ~cor),
        text = ~n, textposition = "outside",
        hovertemplate = "<b>%{y}</b><br>Menções: %{x}<extra></extra>"
      ) %>%
        plotly::layout(
          xaxis = list(title = "Menções nas manchetes", rangemode = "tozero"),
          yaxis = list(title = ""),
          margin = list(l = 110, r = 30, t = 15)
        )
    })

    # Grafico Territorial 2: Top 10 Municipios do Interior do AM
    output$plot_municipios_am <- plotly::renderPlotly({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0 && "municipio_am" %in% names(df),
                    "Sem menções a municípios do interior no recorte."))
      tab <- df %>%
        filter(!is.na(municipio_am), !(municipio_am %in% c("Não informado", "Manaus", "Interior (não especificado)"))) %>%
        count(municipio_am, sort = TRUE) %>%
        slice_head(n = 10)
      validate(need(nrow(tab) > 0, "Nenhum município do interior citado neste recorte."))

      tab <- tab %>% mutate(
        municipio_am = forcats::fct_reorder(municipio_am, n),
        cor = ifelse(row_number() == 1L, "#0F766E", "#64748B")
      )
      plotly::plot_ly(
        tab, x = ~n, y = ~municipio_am, type = "bar", orientation = "h",
        marker = list(color = ~cor),
        text = ~n, textposition = "outside",
        hovertemplate = "<b>%{y}</b><br>Menções: %{x}<extra></extra>"
      ) %>%
        plotly::layout(
          xaxis = list(title = "Menções nas manchetes", rangemode = "tozero"),
          yaxis = list(title = ""),
          margin = list(l = 140, r = 30, t = 15)
        )
    })

    # Grafico 2: Top 15 Tipos de Crime (colorido pela paleta semantica sobria)
    output$plot_tipo <- plotly::renderPlotly({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0, "Sem dados no recorte selecionado."))

      top <- df %>%
        group_by(tipo_principal) %>%
        summarise(
          n = n(),
          grav = names(sort(table(gravidade), decreasing = TRUE))[1],
          .groups = "drop"
        ) %>%
        slice_max(n, n = 15, with_ties = FALSE) %>%
        mutate(
          pct = round(100 * n / sum(n), 1),
          cor = unname(GRAV_COLORS[tolower(grav)]),
          cor = ifelse(is.na(cor), "#64748B", cor)
        ) %>%
        arrange(n)

      plotly::plot_ly(
        top,
        x = ~n,
        y = ~factor(tipo_principal, levels = tipo_principal),
        type = "bar",
        orientation = "h",
        marker = list(color = ~cor),
        text = ~paste0(n, " (", pct, "%)"),
        textposition = "outside",
        hovertemplate = "<b>%{y}</b><br>Registros: %{x}<br>Gravidade: %{customdata}<extra></extra>",
        customdata = ~grav
      ) %>%
        plotly::layout(
          xaxis = list(title = "Notícias", showgrid = FALSE),
          yaxis = list(title = ""),
          margin = list(l = 165, r = 60, t = 10)
        )
    })

    # Grafico 3: Barras Horizontais Ordenadas por Categoria (substitui rosca — destaque pre-atentivo na lider)
    output$plot_categoria <- plotly::renderPlotly({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0, "Sem dados no recorte selecionado."))

      cats <- df %>%
        count(categoria, sort = TRUE) %>%
        mutate(
          pct = round(100 * n / sum(n), 1),
          cor = ifelse(row_number() == 1, "#1B365D", "#94A3B8")
        ) %>%
        arrange(n)

      plotly::plot_ly(
        cats,
        x = ~n,
        y = ~factor(categoria, levels = categoria),
        type = "bar",
        orientation = "h",
        marker = list(color = ~cor),
        text = ~paste0(n, " (", pct, "%)"),
        textposition = "outside",
        hovertemplate = "<b>%{y}</b><br>Registros: %{x} (%{customdata}%)<extra></extra>",
        customdata = ~pct
      ) %>%
        plotly::layout(
          xaxis = list(title = "Notícias", showgrid = FALSE),
          yaxis = list(title = ""),
          margin = list(l = 165, r = 60, t = 10)
        )
    })

    # Grafico 4: Perfil das Vitimas (Paleta editorial sobria)
    output$plot_perfil <- plotly::renderPlotly({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0, "Sem dados no recorte selecionado."))

      perfil <- df %>%
        mutate(
          genero_vitima = ifelse(is.na(genero_vitima) | !nzchar(genero_vitima), "indefinido", genero_vitima),
          faixa_etaria  = ifelse(is.na(faixa_etaria) | !nzchar(faixa_etaria), "idade não informada", faixa_etaria)
        ) %>%
        count(faixa_etaria, genero_vitima)

      plotly::plot_ly(
        perfil,
        x = ~faixa_etaria,
        y = ~n,
        color = ~genero_vitima,
        colors = c("feminino" = "#991B1B", "masculino" = "#1B365D", "indefinido" = "#94A3B8"),
        type = "bar",
        hovertemplate = "<b>%{x}</b><br>Gênero: %{fullData.name}<br>Registros: %{y}<extra></extra>"
      ) %>%
        plotly::layout(
          barmode = "stack",
          xaxis = list(title = "Faixa etária", showgrid = FALSE),
          yaxis = list(title = "Notícias"),
          legend = list(orientation = "h", y = 1.08)
        )
    })

    # Grafico 5: Vies de Cobertura (Portal x Categoria)
    output$plot_portal_cat <- plotly::renderPlotly({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0, "Sem dados no recorte selecionado."))

      pc <- df %>% count(portal, categoria)

      plotly::plot_ly(
        pc,
        x = ~portal,
        y = ~n,
        color = ~categoria,
        colors = EDITORIAL_PALETTE,
        type = "bar",
        hovertemplate = "<b>%{x}</b><br>Categoria: %{fullData.name}<br>Registros: %{y}<extra></extra>"
      ) %>%
        plotly::layout(
          barmode = "stack",
          xaxis = list(title = "Portal", showgrid = FALSE),
          yaxis = list(title = "Notícias"),
          legend = list(orientation = "h", y = 1.12)
        )
    })

    # Tabela de Evidencias (XSS-safe + badges sobrios)
    output$tab_todas <- DT::renderDT({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0, "Sem dados para exibir."))

      url_col <- if ("url" %in% names(df)) df$url else rep(NA_character_, nrow(df))

      tbl <- df %>%
        mutate(
          Titulo_Link = titulo_link_html(titulo, url_col),
          Gravidade_Badge = grav_badge_html(gravidade)
        ) %>%
        arrange(desc(data_pub)) %>%
        select(
          Data = data_pub,
          Portal = portal,
          `Título (clique para abrir)` = Titulo_Link,
          Categoria = categoria,
          Tipo = tipo_principal,
          Gravidade = Gravidade_Badge,
          `Gênero` = genero_vitima,
          `Faixa Etária` = faixa_etaria
        )

      DT::datatable(
        tbl,
        rownames = FALSE,
        escape = FALSE,
        extensions = "Buttons",
        options = list(
          dom = "Bfrtip",
          buttons = c("copy", "csv"),
          pageLength = 20,
          scrollX = TRUE,
          order = list(list(0, "desc"))
        ),
        filter = "top"
      )
    })

    output$btn_download_csv <- downloadHandler(
      filename = function() {
        sprintf("crimes_am_recorte_%s.csv", format(Sys.Date(), "%Y%m%d"))
      },
      content = function(file) {
        df <- dados_filt()
        if (is.null(df)) df <- tibble::tibble()
        readr::write_excel_csv(df, file)
      }
    )
  })
}
