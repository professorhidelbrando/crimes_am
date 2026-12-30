############################################################
# R/mod_evolucao_anual.R
# Aba Evolucao Anual (2015-2026): Coortes balanceadas, marcos
# de entrada dos portais, YoY, CAGR, Mann-Kendall e sazonalidade
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

mod_evolucao_anual_ui <- function(id) {
  ns <- NS(id)

  tagList(
    # Controles e Nota Metodologica de Entrada dos Portais
    bslib::card(
      class = "mb-3",
      bslib::card_header(
        class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
        tags$span(icon("calendar-alt"), " Análise Longitudinal — Evolução Ano a Ano"),
        tags$small(class = "text-muted", "Controle de viés de cobertura + marcos de entrada de cada portal")
      ),
      bslib::card_body(
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("coorte"),
              "Coorte de comparabilidade:",
              choices = c(
                "Coorte Longa Balanceada (2017–2026 · A Crítica + D24AM)" = "longa_2017",
                "Coorte Multiportal Balanceada (2022–2026 · 3 Portais WP)" = "multiportal_2022",
                "Todos os portais (série completa 2016–2026)" = "todos"
              ),
              selected = "longa_2017",
              width = "100%"
            )
          ),
          column(
            width = 3,
            div(
              class = "pt-4",
              checkboxInput(ns("eventos_unicos"), "Deduplicar eventos cross-portal", value = FALSE)
            )
          ),
          column(
            width = 3,
            div(
              class = "pt-4",
              checkboxInput(ns("mostrar_marcos"), "Apontar entrada dos portais", value = TRUE)
            )
          )
        ),
        uiOutput(ns("nota_coorte")),
        uiOutput(ns("marcos_portais_badges"))
      )
    ),

    # KPIs Longitudinais
    bslib::layout_column_wrap(
      width = 1 / 4,
      fill = FALSE,
      class = "mb-3",
      div(
        class = "kpi-editorial",
        div(class = "kpi-editorial-label", "Ritmo anual (CAGR)"),
        div(class = "kpi-editorial-value", textOutput(ns("kpi_cagr"), inline = TRUE)),
        div(class = "kpi-editorial-sub", textOutput(ns("kpi_cagr_sub"), inline = TRUE))
      ),
      div(
        class = "kpi-editorial kpi-teal",
        div(class = "kpi-editorial-label", "Tendência (Mann-Kendall)"),
        div(class = "kpi-editorial-value", textOutput(ns("kpi_mk"), inline = TRUE)),
        div(class = "kpi-editorial-sub", textOutput(ns("kpi_mk_sub"), inline = TRUE))
      ),
      div(
        class = "kpi-editorial kpi-alerta",
        div(class = "kpi-editorial-label", "Pico histórico anual"),
        div(class = "kpi-editorial-value", textOutput(ns("kpi_pico"), inline = TRUE)),
        div(class = "kpi-editorial-sub", textOutput(ns("kpi_pico_sub"), inline = TRUE))
      ),
      div(
        class = "kpi-editorial kpi-letal",
        div(class = "kpi-editorial-label", "Letalidade (último ano)"),
        div(class = "kpi-editorial-value", textOutput(ns("kpi_letal"), inline = TRUE)),
        div(class = "kpi-editorial-sub", textOutput(ns("kpi_letal_sub"), inline = TRUE))
      )
    ),

    # Grafico Principal: Evolucao Anual + Marcos de Entrada + Letalidade
    bslib::card(
      full_screen = TRUE,
      class = "mb-3",
      bslib::card_header(
        tags$span(icon("chart-bar"), " Evolução Anual de Crimes Violentos (com Δ% YoY, Letalidade e Entrada dos Portais)")
      ),
      bslib::card_body(
        div(class = "story-takeaway", textOutput(ns("takeaway_anual"))),
        plotly::plotlyOutput(ns("plot_evolucao_anual"), height = "420px")
      )
    ),

    # Linha 2: Sazonalidade (Jan-Dez por Ano) + Composicao Estrutural
    bslib::layout_column_wrap(
      width = 1 / 2,
      class = "mb-3",
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tags$span(icon("wave-square"), " Sazonalidade Comparativa (Jan–Dez por Ano)")),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_sazonal_anual"), height = "380px")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tags$span(icon("layer-group"), " Mudança Estrutural (Composição % por Categoria)")),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_composicao_anual"), height = "380px")
        )
      )
    ),

    # Linha 3: Interiorizacao + Tabela Anual Exportavel
    bslib::layout_column_wrap(
      width = 1 / 2,
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tags$span(icon("map-marked-alt"), " Interiorização Ano a Ano (Manaus × Interior do AM)")),
        bslib::card_body(
          plotly::plotlyOutput(ns("plot_territorio_anual"), height = "360px")
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tags$span(icon("table"), " Tabela Consolidada Ano a Ano (YoY)")),
        bslib::card_body(
          DT::DTOutput(ns("tbl_anual"))
        )
      )
    )
  )
}

mod_evolucao_anual_server <- function(id, dados_enr) {
  moduleServer(id, function(input, output, session) {
    marcos_portais <- reactive({
      df <- dados_enr()
      if (is.null(df) || nrow(df) == 0) return(tibble::tibble())
      obter_marcos_entrada_portais(df)
    })

    evolucao <- reactive({
      df <- dados_enr()
      if (is.null(df) || nrow(df) == 0) return(NULL)
      calcular_evolucao_anual(
        df,
        coorte = input$coorte %||% "longa_2017",
        apenas_violentos = TRUE,
        eventos_unicos = isTRUE(input$eventos_unicos)
      )
    })

    output$nota_coorte <- renderUI({
      cfg <- COORTES_ANUAIS[[input$coorte %||% "longa_2017"]] %||% COORTES_ANUAIS$longa_2017
      div(class = "alert alert-info py-2 px-3 mb-2 small", tags$strong(cfg$label, ": "), cfg$descricao)
    })

    output$marcos_portais_badges <- renderUI({
      m <- marcos_portais()
      if (is.null(m) || nrow(m) == 0) return(NULL)
      itens <- lapply(seq_len(nrow(m)), function(i) {
        tags$span(
          class = "badge bg-light text-dark border me-2 mb-1",
          style = "font-size: 0.78rem; padding: 5px 9px;",
          tags$strong(m$portal_label[i]),
          sprintf(": 1º registro %s · série contínua em %d (%s notícias)",
                  format(m$primeira_data[i], "%d/%m/%Y"),
                  m$ano_inicio_continuo[i],
                  format(m$total_noticias[i], big.mark = ".", decimal.mark = ","))
        )
      })
      div(
        class = "mt-1",
        tags$small(class = "text-muted d-block mb-1", tags$strong("Marcos de entrada dos portais na coleta:")),
        div(class = "d-flex flex-wrap", itens)
      )
    })

    output$kpi_cagr <- renderText({
      ev <- evolucao()
      if (is.null(ev) || is.na(ev$cagr_pct)) return("—")
      sprintf("%+.1f%%/ano", ev$cagr_pct)
    })

    output$kpi_cagr_sub <- renderText({
      ev <- evolucao()
      if (is.null(ev) || nrow(ev$tabela) < 2) return("Sem série suficiente")
      tab <- ev$tabela
      ultimo_yoy <- tab$yoy_pct[nrow(tab)]
      if (is.na(ultimo_yoy)) return("Taxa composta anual")
      sprintf("Último YoY (%d vs %d): %+.1f%%", tab$ano[nrow(tab)], tab$ano[nrow(tab) - 1], ultimo_yoy)
    })

    output$kpi_mk <- renderText({
      ev <- evolucao()
      if (is.null(ev) || is.na(ev$tendencia$tau)) return("—")
      sprintf("τ = %+.2f", ev$tendencia$tau)
    })

    output$kpi_mk_sub <- renderText({
      ev <- evolucao()
      if (is.null(ev) || is.na(ev$tendencia$p_valor)) return("Mann-Kendall")
      sprintf("p = %.3f · Sen = %+.0f/ano", ev$tendencia$p_valor, ev$tendencia$inclinacao_sen)
    })

    output$kpi_pico <- renderText({
      ev <- evolucao()
      if (is.null(ev) || nrow(ev$tabela) == 0) return("—")
      p <- ev$tabela[which.max(ev$tabela$total), ]
      as.character(p$ano)
    })

    output$kpi_pico_sub <- renderText({
      ev <- evolucao()
      if (is.null(ev) || nrow(ev$tabela) == 0) return("")
      p <- ev$tabela[which.max(ev$tabela$total), ]
      sprintf("%s crimes violentos (%.0f/mês)", format(p$total, big.mark = ".", decimal.mark = ","), p$media_mensal)
    })

    output$kpi_letal <- renderText({
      ev <- evolucao()
      if (is.null(ev) || nrow(ev$tabela) == 0) return("—")
      sprintf("%.1f%%", ev$tabela$letalidade_pct[nrow(ev$tabela)])
    })

    output$kpi_letal_sub <- renderText({
      ev <- evolucao()
      if (is.null(ev) || nrow(ev$tabela) == 0) return("")
      sprintf("Média da coorte: %.1f%%", mean(ev$tabela$letalidade_pct, na.rm = TRUE))
    })

    output$takeaway_anual <- renderText({
      ev <- evolucao()
      if (is.null(ev) || nrow(ev$tabela) < 2) return("Dados insuficientes para análise anual.")
      tab <- ev$tabela
      p <- tab[which.max(tab$total), ]
      sprintf(
        "%s · Pico em %d (%s casos) · Último ano (%d): %s casos (%+.1f%% vs %d).",
        ev$tendencia$direcao,
        p$ano, format(p$total, big.mark = ".", decimal.mark = ","),
        tab$ano[nrow(tab)], format(tab$total[nrow(tab)], big.mark = ".", decimal.mark = ","),
        coalesce(tab$yoy_pct[nrow(tab)], 0), tab$ano[nrow(tab) - 1]
      )
    })

    output$plot_evolucao_anual <- plotly::renderPlotly({
      ev <- evolucao()
      if (is.null(ev) || nrow(ev$tabela) == 0) {
        return(plotly::plotly_empty(type = "scatter", mode = "markers") %>%
                 plotly::layout(title = "Sem dados para a coorte selecionada"))
      }

      tab <- ev$tabela %>%
        mutate(
          yoy_lbl = ifelse(is.na(yoy_pct), "", sprintf("%+.1f%%", yoy_pct)),
          bar_txt = ifelse(nzchar(yoy_lbl), sprintf("%s\n(%s)", format(total, big.mark = ".", decimal.mark = ","), yoy_lbl),
                           format(total, big.mark = ".", decimal.mark = ","))
        )

      p <- plotly::plot_ly(tab, x = ~ano) %>%
        plotly::add_bars(
          y = ~total,
          name = "Crimes Violentos",
          marker = list(color = "#1B365D"),
          text = ~bar_txt,
          textposition = "outside",
          hovertemplate = "<b>%{x}</b><br>Crimes violentos: %{y:,}<br>Portais ativos: %{customdata}<extra></extra>",
          customdata = ~portais_ativos
        ) %>%
        plotly::add_trace(
          y = ~letalidade_pct,
          name = "Índice de Letalidade (%)",
          yaxis = "y2",
          type = "scatter",
          mode = "lines+markers",
          line = list(color = "#991B1B", width = 2.5),
          marker = list(color = "#991B1B", size = 7),
          hovertemplate = "<b>%{x}</b><br>Letalidade: %{y:.1f}%<extra></extra>"
        )

      # Anotacoes verticais marcando o ano de entrada de cada portal na serie
      shapes_list <- list()
      ann_list <- list()
      if (isTRUE(input$mostrar_marcos)) {
        m <- marcos_portais()
        if (nrow(m) > 0) {
          m_vis <- m %>% filter(ano_inicio_continuo >= min(tab$ano), ano_inicio_continuo <= max(tab$ano))
          # Agrupar portais que entram no mesmo ano para evitar sobreposicao de texto
          if (nrow(m_vis) > 0) {
            m_grp <- m_vis %>%
              group_by(ano_inicio_continuo) %>%
              summarise(
                txt = paste(sprintf("▸ %s (%s)", portal_label, format(primeira_data, "%m/%Y")), collapse = "<br>"),
                .groups = "drop"
              )
            for (i in seq_len(nrow(m_grp))) {
              x_pos <- m_grp$ano_inicio_continuo[i] - 0.42
              shapes_list[[length(shapes_list) + 1L]] <- list(
                type = "line", x0 = x_pos, x1 = x_pos,
                y0 = 0, y1 = 1, yref = "paper",
                line = list(color = "#0F766E", width = 1.5, dash = "dot")
              )
              ann_list[[length(ann_list) + 1L]] <- list(
                x = x_pos, y = 1.02, yref = "paper",
                text = m_grp$txt[i],
                showarrow = FALSE, xanchor = "left", yanchor = "bottom",
                font = list(size = 10, color = "#0F766E")
              )
            }
          }
        }
      }

      p %>%
        plotly::layout(
          xaxis = list(title = "Ano", dtick = 1, showgrid = FALSE),
          yaxis = list(title = "Crimes Violentos", rangemode = "tozero"),
          yaxis2 = list(title = "Letalidade (%)", overlaying = "y", side = "right", rangemode = "tozero", showgrid = FALSE),
          shapes = shapes_list,
          annotations = ann_list,
          legend = list(orientation = "h", y = -0.18),
          margin = list(t = 55, r = 55, b = 60)
        )
    })

    output$plot_sazonal_anual <- plotly::renderPlotly({
      df <- dados_enr()
      saz <- calcular_sazonalidade_anual(
        df, coorte = input$coorte %||% "longa_2017",
        apenas_violentos = TRUE, eventos_unicos = isTRUE(input$eventos_unicos)
      )
      if (nrow(saz) == 0) {
        return(plotly::plotly_empty(type = "scatter", mode = "markers"))
      }

      anos_u <- sort(unique(saz$ano))
      ano_ult <- max(anos_u)
      ano_pen <- if (length(anos_u) >= 2) anos_u[length(anos_u) - 1] else NA_integer_

      p <- plotly::plot_ly()
      for (a in anos_u) {
        sub <- saz %>% filter(ano == a)
        cor <- if (a == ano_ult) "#991B1B" else if (!is.na(ano_pen) && a == ano_pen) "#1B365D" else "rgba(148,163,184,0.45)"
        larg <- if (a == ano_ult) 3 else if (!is.na(ano_pen) && a == ano_pen) 2.2 else 1.2
        p <- p %>% plotly::add_trace(
          data = sub, x = ~mes_lbl, y = ~n,
          type = "scatter", mode = if (a == ano_ult) "lines+markers" else "lines",
          name = as.character(a),
          line = list(color = cor, width = larg),
          hovertemplate = sprintf("<b>%d - %%{x}</b><br>Violentos: %%{y}<extra></extra>", a)
        )
      }
      p %>% plotly::layout(
        xaxis = list(title = "Mês"),
        yaxis = list(title = "Crimes Violentos", rangemode = "tozero"),
        legend = list(orientation = "h", y = -0.22),
        margin = list(t = 20, b = 60)
      )
    })

    output$plot_composicao_anual <- plotly::renderPlotly({
      df <- dados_enr()
      comp <- calcular_composicao_anual(
        df, coorte = input$coorte %||% "longa_2017",
        eventos_unicos = isTRUE(input$eventos_unicos)
      )
      if (nrow(comp) == 0) {
        return(plotly::plotly_empty(type = "scatter", mode = "markers"))
      }

      cores_cat <- c(
        "Crime Letal Violento" = "#991B1B",
        "Crime Organizado"     = "#1B365D",
        "Roubo Violento"       = "#B45309",
        "Violência Sexual"     = "#7C3AED",
        "Violência Doméstica"  = "#0F766E",
        "Lesão Corporal Grave" = "#C2410C",
        "Privação de Liberdade" = "#475569",
        "Violência Letal Contextual" = "#64748B"
      )

      plotly::plot_ly(
        comp, x = ~factor(ano), y = ~pct, color = ~categoria,
        colors = cores_cat, type = "bar",
        hovertemplate = "<b>%{x} · %{fullData.name}</b><br>Participação: %{y:.1f}%<extra></extra>"
      ) %>%
        plotly::layout(
          barmode = "stack",
          xaxis = list(title = "Ano"),
          yaxis = list(title = "Participação (%)", range = c(0, 100)),
          legend = list(orientation = "h", y = -0.25),
          margin = list(t = 20, b = 70)
        )
    })

    output$plot_territorio_anual <- plotly::renderPlotly({
      df <- dados_enr()
      ter <- calcular_territorio_anual(
        df, coorte = input$coorte %||% "longa_2017",
        eventos_unicos = isTRUE(input$eventos_unicos)
      )
      if (nrow(ter) == 0) {
        return(plotly::plotly_empty(type = "scatter", mode = "markers") %>%
                 plotly::layout(title = "Dados territoriais indisponíveis"))
      }

      plotly::plot_ly(
        ter, x = ~factor(ano), y = ~pct, color = ~regiao,
        colors = c("Capital (Manaus)" = "#1B365D", "Interior do Amazonas" = "#0F766E"),
        type = "bar",
        hovertemplate = "<b>%{x} · %{fullData.name}</b><br>Participação: %{y:.1f}% (%{customdata} casos)<extra></extra>",
        customdata = ~n
      ) %>%
        plotly::layout(
          barmode = "stack",
          xaxis = list(title = "Ano"),
          yaxis = list(title = "Participação (%)", range = c(0, 100)),
          legend = list(orientation = "h", y = -0.2),
          margin = list(t = 20, b = 55)
        )
    })

    output$tbl_anual <- DT::renderDT({
      ev <- evolucao()
      validate(need(!is.null(ev) && nrow(ev$tabela) > 0, "Sem dados anuais."))
      tab_show <- ev$tabela %>%
        transmute(
          Ano = ano,
          Violentos = total,
          `Δ% YoY` = ifelse(is.na(yoy_pct), "—", sprintf("%+.1f%%", yoy_pct)),
          `Letais (CLV)` = letais,
          `Letalidade %` = sprintf("%.1f%%", letalidade_pct),
          `Média/Mês` = media_mensal,
          `Portais` = portais_ativos
        )
      DT::datatable(
        tab_show,
        rownames = FALSE,
        extensions = "Buttons",
        options = list(dom = "Bt", buttons = c("copy", "csv"), paging = FALSE, scrollX = TRUE)
      )
    })
  })
}
