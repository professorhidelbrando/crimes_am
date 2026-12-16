############################################################
# mod_relatorios.R
# Modulo de relatorios e auditoria (dinamico com fallback estatico)
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

mod_relatorios_ui <- function(id) {
  ns <- NS(id)

  tagList(
    bslib::card(
      class = "mb-3",
      bslib::card_header(
        class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
        tags$span(icon("clipboard-check"), " Auditoria, Validação e Cobertura da Base (Q01–Q10)"),
        div(
          class = "d-flex flex-wrap align-items-center gap-2",
          checkboxInput(ns("aud_checar_api"), "Comparar com API oficial (WP)", value = FALSE),
          actionButton(ns("btn_auditar"), "Executar Auditoria", icon = icon("shield-alt"), class = "btn btn-primary btn-sm"),
          downloadButton(ns("btn_download_auditoria"), "Baixar Relatório (.md)", class = "btn btn-outline-secondary btn-sm")
        )
      ),
      bslib::card_body(
        uiOutput(ns("aud_status_banner")),
        bslib::navset_tab(
          bslib::nav_panel(
            title = "Validação (Q01–Q10)",
            div(class = "pt-2", DT::DTOutput(ns("tbl_aud_checks")))
          ),
          bslib::nav_panel(
            title = "Cobertura Ano × Portal",
            div(class = "pt-2", DT::DTOutput(ns("tbl_aud_cobertura")))
          ),
          bslib::nav_panel(
            title = "Auditoria Externa (API)",
            div(class = "pt-2", DT::DTOutput(ns("tbl_aud_api")))
          )
        )
      )
    ),

    bslib::card(
      class = "mb-3",
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center",
        tags$span(icon("file-alt"), " Resumo Geral (Crimes Violentos)"),
        tags$small(class = "text-muted", "Atualizado dinamicamente a partir da base carregada")
      ),
      bslib::card_body(
        p(class = "text-muted small mb-2", "Mostra a completude da coleta, intervalo consolidado e proporção de crimes letais e feminicídios."),
        DT::DTOutput(ns("tbl_resumo_geral"))
      )
    ),

    bslib::card(
      full_screen = TRUE,
      class = "mb-3",
      bslib::card_header(
        tags$span(icon("chart-line"), " Índice de Letalidade Mensal")
      ),
      bslib::card_body(
        div(class = "story-takeaway", textOutput(ns("takeaway_letalidade"))),
        plotly::plotlyOutput(ns("plot_indice_mensal"), height = "380px")
      )
    ),

    bslib::card(
      full_screen = TRUE,
      bslib::card_header(
        tags$span(icon("search"), " Anomalias de Classificação (Auditoria)")
      ),
      bslib::card_body(
        p(class = "text-muted small mb-2", "Notícias rotuladas como 'Outros' ou fora dos padrões principais — úteis para revisão humana e refinamento das regras heurísticas."),
        DT::DTOutput(ns("tbl_anomalias"))
      )
    )
  )
}

mod_relatorios_server <- function(id, dados_est, dados_enr = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    base_dinamica <- reactive({
      if (is.null(dados_enr)) return(NULL)
      df <- dados_enr()
      if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(NULL)
      df
    })

    resumo_geral <- reactive({
      df <- base_dinamica()
      if (!is.null(df) && "crime_violento" %in% names(df)) {
        viol <- df %>% filter(crime_violento == TRUE)
        if (nrow(viol) > 0) {
          eh_letal <- viol$categoria == "Crime Letal Violento"
          return(tibble::tibble(
            `Notícias Violentas` = nrow(viol),
            `Portais` = dplyr::n_distinct(viol$portal),
            `Data Início` = format(min(viol$data_pub, na.rm = TRUE), "%d/%m/%Y"),
            `Data Fim` = format(max(viol$data_pub, na.rm = TRUE), "%d/%m/%Y"),
            `% Letal` = round(100 * mean(eh_letal, na.rm = TRUE), 1),
            `% Feminicídio (dos letais)` = if (any(eh_letal, na.rm = TRUE)) {
              round(100 * sum(viol$tipo_principal == "Feminicídio" & eh_letal, na.rm = TRUE) / sum(eh_letal, na.rm = TRUE), 1)
            } else {
              0
            }
          ))
        }
      }
      est <- dados_est()
      if (is.null(est$resumo)) return(NULL)
      est$resumo
    })

    indice_mensal <- reactive({
      df <- base_dinamica()
      if (!is.null(df) && "crime_violento" %in% names(df)) {
        viol <- df %>%
          filter(crime_violento == TRUE, !is.na(data_pub)) %>%
          mutate(
            mes_ano = lubridate::floor_date(data_pub, "month"),
            eh_letal = categoria == "Crime Letal Violento"
          )
        if (nrow(viol) > 0) {
          return(
            viol %>%
              group_by(mes_ano) %>%
              summarise(
                n_violentos = n(),
                n_letais = sum(eh_letal, na.rm = TRUE),
                indice_letal = n_letais / n_violentos,
                .groups = "drop"
              )
          )
        }
      }
      est <- dados_est()
      if (is.null(est$mensal)) return(NULL)
      est$mensal
    })

    anomalias <- reactive({
      df <- base_dinamica()
      if (!is.null(df) && "categoria" %in% names(df)) {
        return(
          df %>%
            filter(categoria == "Outros") %>%
            arrange(desc(data_pub)) %>%
            select(
              Data = data_pub,
              Portal = portal,
              `Título` = titulo,
              Tipo = tipo_principal,
              Categoria = categoria,
              Gravidade = gravidade
            )
        )
      }
      est <- dados_est()
      if (is.null(est$anomalias)) return(NULL)
      est$anomalias
    })

    output$tbl_resumo_geral <- DT::renderDT({
      df <- resumo_geral()
      validate(need(!is.null(df), "Resumo geral indisponível. Carregue a base ou rode a pipeline."))
      DT::datatable(
        df,
        rownames = FALSE,
        options = list(dom = "t", paging = FALSE, scrollX = TRUE)
      )
    })

    output$takeaway_letalidade <- renderText({
      df <- indice_mensal()
      if (is.null(df) || nrow(df) == 0) return("Índice de letalidade mensal indisponível.")
      media_hist <- round(100 * mean(df$indice_letal, na.rm = TRUE), 1)
      pico <- df[which.max(df$indice_letal), ]
      sprintf(
        "Média histórica de letalidade: %s%% dos crimes violentos · Pico mensal em %s (%s%%).",
        format(media_hist, decimal.mark = ","),
        format(as.Date(pico$mes_ano), "%m/%Y"),
        format(round(100 * pico$indice_letal, 1), decimal.mark = ",")
      )
    })

    output$plot_indice_mensal <- plotly::renderPlotly({
      df <- indice_mensal()
      validate(need(!is.null(df) && nrow(df) > 0, "Índice de letalidade mensal ainda não disponível."))

      meses_abrev_pt <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")
      df <- df %>%
        mutate(
          mes_data = suppressWarnings(as.Date(mes_ano)),
          mes_data = dplyr::coalesce(mes_data, suppressWarnings(lubridate::ymd(mes_ano))),
          mes_ord = lubridate::month(mes_data),
          ano_ord = lubridate::year(mes_data),
          mes_label = sprintf("%s/%s", meses_abrev_pt[mes_ord], ano_ord),
          pct_label = sprintf("%.1f%%", 100 * indice_letal)
        ) %>%
        arrange(ano_ord, mes_ord) %>%
        mutate(mes_label = factor(mes_label, levels = unique(mes_label)))

      media_hist <- mean(df$indice_letal, na.rm = TRUE)

      plotly::plot_ly(df, x = ~mes_label) %>%
        plotly::add_trace(
          y = ~indice_letal,
          type = "scatter",
          mode = "lines+markers+text",
          name = "Índice mensal",
          text = ~pct_label,
          textposition = "top center",
          line = list(color = "#991B1B", width = 2.5),
          marker = list(color = "#991B1B", size = 7),
          hovertemplate = "<b>%{x}</b><br>Índice de letalidade: %{y:.1%}<extra></extra>"
        ) %>%
        plotly::add_lines(
          y = rep(media_hist, nrow(df)),
          name = sprintf("Média histórica (%.1f%%)", 100 * media_hist),
          line = list(color = "#64748B", width = 1.5, dash = "dash"),
          hoverinfo = "skip"
        ) %>%
        plotly::layout(
          xaxis = list(title = "Mês/Ano", showgrid = FALSE),
          yaxis = list(title = "Índice de letalidade", tickformat = ".0%", rangemode = "tozero"),
          legend = list(orientation = "h", y = 1.1),
          margin = list(t = 35, r = 20)
        )
    })

    auditoria_rv <- reactiveVal(NULL)

    rodar_auditoria_atual <- function(checar_api = FALSE) {
      df <- base_dinamica()
      if (is.null(df) || nrow(df) == 0 || !exists("validar_integridade_base", mode = "function")) {
        return(NULL)
      }
      checks  <- validar_integridade_base(df, dir_processed = DIR_PROCESSED)
      interna <- auditar_cobertura_interna(df)
      api     <- if (isTRUE(checar_api)) auditar_contra_fontes_api(df) else tibble::tibble()
      res <- list(timestamp = Sys.time(), checks = checks, interna = interna, api = api)
      res$markdown <- formatar_relatorio_auditoria_md(res)
      auditoria_rv(res)
      res
    }

    observeEvent(base_dinamica(), {
      if (is.null(auditoria_rv())) {
        try(rodar_auditoria_atual(checar_api = FALSE), silent = TRUE)
      }
    }, ignoreNULL = TRUE)

    observeEvent(input$btn_auditar, {
      withProgress(message = "Executando auditoria completa da base...", value = 0.4, {
        rodar_auditoria_atual(checar_api = isTRUE(input$aud_checar_api))
        incProgress(0.6)
      })
      showNotification("Auditoria atualizada com sucesso.", type = "message")
    })

    output$aud_status_banner <- renderUI({
      res <- auditoria_rv()
      if (is.null(res)) return(NULL)
      n_pass <- sum(res$checks$status == "PASS")
      n_warn <- sum(res$checks$status == "WARN")
      n_fail <- sum(res$checks$status == "FAIL")
      cls <- if (n_fail > 0L) "alert-danger" else if (n_warn > 0L) "alert-warning" else "alert-success"
      div(
        class = paste("alert py-2 px-3 mb-2 small", cls),
        sprintf(
          "Última auditoria (%s): %d PASS · %d WARN · %d FAIL | %s notícias (%s eventos únicos estimados).",
          format(res$timestamp, "%d/%m/%Y %H:%M"),
          n_pass, n_warn, n_fail,
          format(res$interna$resumo_geral$total_noticias, big.mark = ".", decimal.mark = ","),
          format(res$interna$resumo_geral$eventos_unicos, big.mark = ".", decimal.mark = ",")
        )
      )
    })

    output$tbl_aud_checks <- DT::renderDT({
      res <- auditoria_rv()
      validate(need(!is.null(res), "Clique em 'Executar Auditoria' para validar a base."))
      DT::datatable(
        res$checks,
        rownames = FALSE,
        options = list(dom = "t", paging = FALSE, scrollX = TRUE)
      ) %>%
        DT::formatStyle(
          "status",
          backgroundColor = DT::styleEqual(c("PASS", "WARN", "FAIL"), c("#DCFCE7", "#FEF3C7", "#FEE2E2")),
          color = DT::styleEqual(c("PASS", "WARN", "FAIL"), c("#166534", "#92400E", "#991B1B")),
          fontWeight = "bold"
        )
    })

    output$tbl_aud_cobertura <- DT::renderDT({
      res <- auditoria_rv()
      validate(need(!is.null(res) && nrow(res$interna$matriz_ano) > 0, "Cobertura anual indisponível."))
      DT::datatable(
        res$interna$matriz_ano,
        rownames = FALSE,
        options = list(dom = "t", paging = FALSE, scrollX = TRUE)
      )
    })

    output$tbl_aud_api <- DT::renderDT({
      res <- auditoria_rv()
      validate(need(!is.null(res) && nrow(res$api) > 0,
                    "Marque 'Comparar com API oficial (WP)' e clique em 'Executar Auditoria' para consultar X-WP-Total."))
      DT::datatable(
        res$api,
        rownames = FALSE,
        options = list(pageLength = 12, scrollX = TRUE)
      )
    })

    output$btn_download_auditoria <- downloadHandler(
      filename = function() sprintf("auditoria_crimes_am_%s.md", format(Sys.time(), "%Y%m%d_%H%M")),
      content = function(file) {
        res <- auditoria_rv()
        if (is.null(res)) res <- rodar_auditoria_atual(checar_api = FALSE)
        writeLines(if (is.null(res)) "Auditoria indisponivel." else res$markdown, file, useBytes = TRUE)
      }
    )

    output$tbl_anomalias <- DT::renderDT({
      df <- anomalias()
      validate(need(!is.null(df) && nrow(df) > 0, "Nenhuma anomalia encontrada."))
      DT::datatable(
        df,
        rownames = FALSE,
        extensions = "Buttons",
        filter = "top",
        options = list(
          dom = "Bfrtip",
          buttons = c("copy", "csv"),
          pageLength = 10,
          scrollX = TRUE
        )
      )
    })
  })
}
