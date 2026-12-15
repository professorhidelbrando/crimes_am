############################################################
# mod_dashboard.R
# Modulo principal de monitoramento dinamico (Dashboard 2.0)
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

GRAV_COLORS <- c(
  "extrema"    = "#dc2626",
  "muito alta" = "#ea580c",
  "alta"       = "#d97706",
  "media"      = "#2563eb",
  "baixa"      = "#16a34a",
  "indefinida" = "#64748b"
)

grav_badge_html <- function(grav) {
  g <- tolower(trimws(ifelse(is.na(grav) | !nzchar(grav), "indefinida", as.character(grav))))
  cls <- dplyr::case_when(
    g == "extrema"    ~ "grav-extrema",
    g == "muito alta" ~ "grav-muito-alta",
    g == "alta"       ~ "grav-alta",
    g %in% c("media", "média") ~ "grav-media",
    g == "baixa"      ~ "grav-baixa",
    TRUE              ~ "grav-indefinida"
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
      width = 310,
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
      selectInput(
        ns("filtro_portal"),
        "Portais:",
        choices = NULL,
        multiple = TRUE,
        selectize = TRUE
      ),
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

    # Area principal: Value Boxes
    bslib::layout_column_wrap(
      width = 1 / 4,
      fill = FALSE,
      class = "mb-3",
      bslib::value_box(
        title = "Notícias no recorte",
        value = textOutput(ns("kpi_total")),
        showcase = icon("newspaper"),
        theme = "primary",
        p(class = "mb-0 small", textOutput(ns("kpi_periodo"), inline = TRUE))
      ),
      bslib::value_box(
        title = "Crimes letais (CLV)",
        value = textOutput(ns("kpi_letais")),
        showcase = icon("exclamation-triangle"),
        theme = "danger",
        p(class = "mb-0 small", textOutput(ns("kpi_letal_pct"), inline = TRUE))
      ),
      bslib::value_box(
        title = "Gravidade crítica",
        value = textOutput(ns("kpi_criticos")),
        showcase = icon("fire"),
        theme = "warning",
        p(class = "mb-0 small", textOutput(ns("kpi_criticos_pct"), inline = TRUE))
      ),
      bslib::value_box(
        title = "Portais no recorte",
        value = textOutput(ns("kpi_portais")),
        showcase = icon("globe"),
        theme = "info",
        p(class = "mb-0 small", textOutput(ns("kpi_top_tipos"), inline = TRUE))
      )
    ),

    # Area principal: Cards com graficos e tabela
    bslib::navset_card_tab(
      id = ns("tabs_dyn"),
      full_screen = TRUE,
      bslib::nav_panel(
        title = tagList(icon("chart-line"), " Série Temporal"),
        div(
          class = "d-flex flex-wrap align-items-center gap-3 mb-2",
          radioButtons(
            ns("serie_gran"),
            label = NULL,
            choices = c("Diária" = "day", "Semanal" = "week", "Mensal" = "month"),
            selected = "day",
            inline = TRUE
          ),
          checkboxInput(ns("serie_mm"), "Exibir média móvel (7 períodos)", value = TRUE)
        ),
        plotly::plotlyOutput(ns("plot_serie"), height = "420px")
      ),
      bslib::nav_panel(
        title = tagList(icon("chart-bar"), " Tipos & Categorias"),
        bslib::layout_column_wrap(
          width = 1 / 2,
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Top 15 Tipos de Crime"),
            plotly::plotlyOutput(ns("plot_tipo"), height = "420px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Distribuição por Categoria"),
            plotly::plotlyOutput(ns("plot_categoria"), height = "420px")
          )
        )
      ),
      bslib::nav_panel(
        title = tagList(icon("users"), " Perfil & Portais"),
        bslib::layout_column_wrap(
          width = 1 / 2,
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Perfil das Vítimas (Gênero × Faixa Etária)"),
            plotly::plotlyOutput(ns("plot_perfil"), height = "400px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Cobertura por Portal × Categoria"),
            plotly::plotlyOutput(ns("plot_portal_cat"), height = "400px")
          )
        )
      ),
      bslib::nav_panel(
        title = tagList(icon("table"), " Tabela de Notícias"),
        tags$small(class = "text-muted d-block mb-2", "Clique no título para abrir a notícia original no portal."),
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
      updateSelectInput(session, "filtro_portal", selected = character(0))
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

    dados_filt <- reactive({
      df <- dados_enr()
      if (is.null(df) || nrow(df) == 0) return(df)

      if (!is.null(input$filtro_data) && length(input$filtro_data) == 2 && !any(is.na(input$filtro_data))) {
        d1 <- as.Date(input$filtro_data[1])
        d2 <- as.Date(input$filtro_data[2])
        df <- df %>% filter(!is.na(data_pub), data_pub >= d1, data_pub <= d2)
      }

      if (isTRUE(input$filtro_violento) && "crime_violento" %in% names(df)) {
        df <- df %>% filter(isTRUE(crime_violento) | crime_violento == TRUE)
      }

      if (isTRUE(input$filtro_vida) && "categoria" %in% names(df)) {
        df <- df %>% filter(categoria == "Crime Letal Violento")
      }

      if (!is.null(input$filtro_portal) && length(input$filtro_portal) > 0) {
        df <- df %>% filter(portal %in% input$filtro_portal)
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
      sprintf(
        "%s a %s",
        format(min(df$data_pub, na.rm = TRUE), "%d/%m/%Y"),
        format(max(df$data_pub, na.rm = TRUE), "%d/%m/%Y")
      )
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
      top <- df %>%
        count(tipo_principal, sort = TRUE) %>%
        head(2) %>%
        pull(tipo_principal)
      paste("Top:", paste(top, collapse = " · "))
    })

    # Grafico 1: Serie Temporal (Plotly nativo + granularidade + media movel)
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
          line = list(color = "#4f46e5", width = 2),
          marker = list(color = "#4f46e5", size = 5),
          hovertemplate = "<b>%{x|%d/%m/%Y}</b><br>Notícias: %{y}<extra></extra>"
        )

      if (isTRUE(input$serie_mm) && any(!is.na(serie$mm))) {
        p <- p %>%
          plotly::add_lines(
            y = ~mm,
            name = "Média móvel (7)",
            line = list(color = "#ea580c", width = 2.5, dash = "dot"),
            hovertemplate = "<b>%{x|%d/%m/%Y}</b><br>Média móvel: %{y:.1f}<extra></extra>"
          )
      }

      p %>%
        plotly::layout(
          xaxis = list(title = "Período"),
          yaxis = list(title = "Quantidade de notícias", rangemode = "tozero"),
          legend = list(orientation = "h", y = 1.08),
          hovermode = "x unified",
          margin = list(t = 35, r = 20)
        )
    })

    # Grafico 2: Top 15 Tipos de Crime (colorido por gravidade)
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
          cor = ifelse(is.na(cor), "#64748b", cor)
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
          xaxis = list(title = "Notícias"),
          yaxis = list(title = ""),
          margin = list(l = 160, r = 55, t = 20)
        )
    })

    # Grafico 3: Distribuicao por Categoria
    output$plot_categoria <- plotly::renderPlotly({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0, "Sem dados no recorte selecionado."))

      cats <- df %>%
        count(categoria, sort = TRUE) %>%
        mutate(pct = round(100 * n / sum(n), 1))

      plotly::plot_ly(
        cats,
        labels = ~categoria,
        values = ~n,
        type = "pie",
        hole = 0.45,
        textinfo = "label+percent",
        hovertemplate = "<b>%{label}</b><br>Registros: %{value} (%{percent})<extra></extra>"
      ) %>%
        plotly::layout(
          showlegend = TRUE,
          legend = list(orientation = "h", y = -0.1),
          margin = list(t = 20, b = 40)
        )
    })

    # Grafico 4: Perfil das Vitimas (Genero x Faixa Etaria)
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
        type = "bar",
        hovertemplate = "<b>%{x}</b><br>Gênero: %{fullData.name}<br>Registros: %{y}<extra></extra>"
      ) %>%
        plotly::layout(
          barmode = "stack",
          xaxis = list(title = "Faixa etária"),
          yaxis = list(title = "Notícias"),
          legend = list(orientation = "h", y = 1.08)
        )
    })

    # Grafico 5: Cobertura por Portal x Categoria
    output$plot_portal_cat <- plotly::renderPlotly({
      df <- dados_filt()
      validate(need(!is.null(df) && nrow(df) > 0, "Sem dados no recorte selecionado."))

      pc <- df %>%
        count(portal, categoria)

      plotly::plot_ly(
        pc,
        x = ~portal,
        y = ~n,
        color = ~categoria,
        type = "bar",
        hovertemplate = "<b>%{x}</b><br>Categoria: %{fullData.name}<br>Registros: %{y}<extra></extra>"
      ) %>%
        plotly::layout(
          barmode = "stack",
          xaxis = list(title = "Portal"),
          yaxis = list(title = "Notícias"),
          legend = list(orientation = "h", y = 1.12)
        )
    })

    # Tabela de Noticias com titulos clicaveis (XSS-safe) e badges de gravidade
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

    # Download direto do recorte filtrado (UTF-8 com BOM para abrir perfeito no Excel BR)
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
