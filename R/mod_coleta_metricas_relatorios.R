############################################################
# mod_coleta_metricas_relatorios.R
# Submodulo server: Metricas, KPIs, Alertas e Exportacao
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

register_coleta_metricas_relatorios_server <- function(
  input,
  output,
  session,
  dados_enr,
  inventario_raw,
  sugestoes_coleta
) {
  # Reactive para KPIs
  kpis_cobertura <- reactive({
    dados <- dados_enr()
    if (is.null(dados) || nrow(dados) == 0) {
      return(NULL)
    }

    range_sel <- input$lacunas_range
    if (is.null(range_sel) || any(is.na(range_sel))) {
      return(NULL)
    }

    tryCatch({
      calcular_kpis_cobertura(
        dados_processados = dados,
        data_inicio = as.Date(range_sel[1]),
        data_fim = as.Date(range_sel[2])
      )
    }, error = function(e) {
      message("Erro ao calcular KPIs: ", e$message)
      NULL
    })
  })

  # Output: KPIs principais
  output$kpis_principais <- renderUI({
    kpis <- kpis_cobertura()
    if (is.null(kpis)) {
      return(tags$div(class = "text-muted", "Selecione um intervalo para ver os KPIs."))
    }

    tags$div(
      class = "row",
      tags$div(
        class = "col-md-3",
        tags$div(
          class = "well well-sm text-center",
          tags$h3(class = "text-primary", sprintf("%.1f%%", kpis$cobertura_media_geral)),
          tags$small("Cobertura Média Geral")
        )
      ),
      tags$div(
        class = "col-md-3",
        tags$div(
          class = "well well-sm text-center",
          tags$h3(class = "text-success", kpis$total_dias_coletados),
          tags$small("Dias Coletados")
        )
      ),
      tags$div(
        class = "col-md-3",
        tags$div(
          class = "well well-sm text-center",
          tags$h3(class = "text-info", format(kpis$total_registros, big.mark = ".", scientific = FALSE)),
          tags$small("Total de Registros")
        )
      ),
      tags$div(
        class = "col-md-3",
        tags$div(
          class = "well well-sm text-center",
          tags$h3(class = "text-warning", kpis$portais_ativos),
          tags$small("Portais Ativos")
        )
      )
    )
  })

  # Output: Métricas por portal
  output$tab_metricas_portal <- DT::renderDT({
    kpis <- kpis_cobertura()
    if (is.null(kpis) || nrow(kpis$cobertura_media_por_portal) == 0) {
      return(DT::datatable(tibble(Mensagem = "Selecione um intervalo para ver as métricas."), rownames = FALSE))
    }

    metricas <- kpis$cobertura_media_por_portal %>%
      rename(
        "Portal" = portal,
        "Cobertura %" = cobertura_pct,
        "Dias Coletados" = dias_coletados,
        "Registros" = registros
      )

    DT::datatable(
      metricas,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        order = list(list(1, "desc"))
      )
    ) %>%
      DT::formatStyle(
        "Cobertura %",
        backgroundColor = DT::styleInterval(
          c(50, 80, 100),
          c("#ffcccc", "#fff4cc", "#e6ffcc", "#ccffcc")
        )
      )
  })

  # Output: Métricas de qualidade
  output$metricas_qualidade <- renderUI({
    dados <- dados_enr()
    if (is.null(dados) || nrow(dados) == 0) {
      return(tags$div(class = "text-muted", "Nenhum dado disponível."))
    }

    qualidade <- tryCatch({
      calcular_metricas_qualidade(dados)
    }, error = function(e) {
      message("Erro ao calcular qualidade: ", e$message)
      NULL
    })

    if (is.null(qualidade)) {
      return(tags$div(class = "text-muted", "Erro ao calcular métricas de qualidade."))
    }

    tags$div(
      class = "row",
      tags$div(
        class = "col-md-3",
        tags$div(
          class = "well well-sm text-center",
          tags$h4(
            class = ifelse(qualidade$pct_com_titulo >= 95, "text-success", "text-warning"),
            sprintf("%.1f%%", qualidade$pct_com_titulo)
          ),
          tags$small("Com Título")
        )
      ),
      tags$div(
        class = "col-md-3",
        tags$div(
          class = "well well-sm text-center",
          tags$h4(
            class = ifelse(qualidade$pct_com_texto >= 95, "text-success", "text-warning"),
            sprintf("%.1f%%", qualidade$pct_com_texto)
          ),
          tags$small("Com Texto")
        )
      ),
      tags$div(
        class = "col-md-3",
        tags$div(
          class = "well well-sm text-center",
          tags$h4(
            class = ifelse(qualidade$pct_com_data >= 95, "text-success", "text-warning"),
            sprintf("%.1f%%", qualidade$pct_com_data)
          ),
          tags$small("Com Data")
        )
      ),
      tags$div(
        class = "col-md-3",
        tags$div(
          class = "well well-sm text-center",
          tags$h4(
            class = ifelse(qualidade$registros_duplicados == 0, "text-success", "text-warning"),
            qualidade$registros_duplicados
          ),
          tags$small("Duplicados")
        )
      )
    )
  })

  # Output: Gráfico de comparação entre portais
  output$grafico_comparacao_portais <- plotly::renderPlotly({
    dados <- dados_enr()
    if (is.null(dados) || nrow(dados) == 0) {
      return(plotly::plotly_empty(type = "scatter", mode = "markers") %>%
               plotly::layout(title = "Selecione um intervalo para ver a comparação"))
    }

    range_sel <- input$lacunas_range
    if (is.null(range_sel) || any(is.na(range_sel))) {
      return(plotly::plotly_empty(type = "scatter", mode = "markers"))
    }

    comparacao <- tryCatch({
      comparar_portais(
        dados_processados = dados,
        data_inicio = as.Date(range_sel[1]),
        data_fim = as.Date(range_sel[2])
      )
    }, error = function(e) {
      message("Erro ao comparar portais: ", e$message)
      tibble()
    })

    if (nrow(comparacao) == 0) {
      return(plotly::plotly_empty(type = "scatter", mode = "markers") %>%
               plotly::layout(title = "Nenhum dado disponível para comparação"))
    }

    comparacao %>%
      plotly::plot_ly(
        x = ~portal,
        y = ~cobertura_pct,
        type = "bar",
        text = ~sprintf("%.1f%%", cobertura_pct),
        textposition = "outside",
        marker = list(
          color = ~cobertura_pct,
          colorscale = list(c(0, "#ffcccc"), c(0.5, "#fff4cc"), c(1, "#ccffcc")),
          showscale = TRUE
        )
      ) %>%
      plotly::layout(
        title = "Cobertura por Portal",
        xaxis = list(title = "Portal"),
        yaxis = list(title = "Cobertura (%)", range = c(0, 105))
      )
  })

  # Reactive para alertas
  alertas_lacunas <- reactive({
    dados <- dados_enr()
    if (is.null(dados) || nrow(dados) == 0) {
      return(NULL)
    }

    range_sel <- input$lacunas_range
    if (is.null(range_sel) || any(is.na(range_sel))) {
      return(NULL)
    }

    tryCatch({
      verificar_alertas_lacunas(
        dados_processados = dados,
        portal = NULL,
        data_inicio = as.Date(range_sel[1]),
        data_fim = as.Date(range_sel[2]),
        limite_dias_critico = 7
      )
    }, error = function(e) {
      message("Erro ao verificar alertas: ", e$message)
      NULL
    })
  })

  # Output: Alertas de lacunas
  output$alertas_lacunas <- renderUI({
    alertas <- alertas_lacunas()
    if (is.null(alertas) || alertas$total_alertas == 0) {
      return(tags$div(
        class = "alert alert-success",
        tags$strong("✓ Nenhum alerta crítico!"),
        tags$p("Não foram detectadas lacunas de 7+ dias consecutivos no período selecionado.")
      ))
    }

    cor_alerta <- ifelse(alertas$criticidade_alta > 0, "danger", "warning")

    tags$div(
      class = sprintf("alert alert-%s", cor_alerta),
      tags$strong(sprintf("⚠ %d alerta(s) detectado(s)", alertas$total_alertas)),
      tags$p(sprintf("%d com criticidade alta ou crítica", alertas$criticidade_alta))
    )
  })

  # Output: Tabela de alertas
  output$tab_alertas_lacunas <- DT::renderDT({
    alertas <- alertas_lacunas()
    if (is.null(alertas) || alertas$total_alertas == 0) {
      return(DT::datatable(tibble(Mensagem = "Nenhum alerta crítico detectado."), rownames = FALSE))
    }

    alertas_display <- alertas$alertas %>%
      mutate(
        periodo = sprintf(
          "%s a %s",
          format(data_inicio, "%d/%m/%Y"),
          format(data_fim, "%d/%m/%Y")
        )
      ) %>%
      select(portal, periodo, dias_consecutivos, criticidade) %>%
      rename(
        "Portal" = portal,
        "Período" = periodo,
        "Dias Consecutivos" = dias_consecutivos,
        "Criticidade" = criticidade
      )

    DT::datatable(
      alertas_display,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        order = list(list(2, "desc"))
      )
    ) %>%
      DT::formatStyle(
        "Criticidade",
        backgroundColor = DT::styleEqual(
          c("Crítica", "Alta", "Média"),
          c("#ffcccc", "#ffe6cc", "#fff4cc")
        )
      )
  })

  # Observador para exportar relatório
  observeEvent(input$btn_exportar_relatorio, {
    dados <- dados_enr()
    if (is.null(dados) || nrow(dados) == 0) {
      showNotification("Nenhum dado disponível para exportar", type = "warning")
      return()
    }

    range_sel <- input$lacunas_range
    if (is.null(range_sel) || any(is.na(range_sel))) {
      showNotification("Selecione um intervalo de datas", type = "warning")
      return()
    }

    formato <- input$formato_exportacao

    if (formato == "csv") {
      arquivo <- tryCatch({
        gerar_relatorio_cobertura_csv(
          dados_processados = dados,
          inventario = inventario_raw(),
          sugestoes = sugestoes_coleta(),
          arquivo_saida = NULL,
          data_inicio = as.Date(range_sel[1]),
          data_fim = as.Date(range_sel[2])
        )
      }, error = function(e) {
        showNotification(paste("Erro ao exportar:", e$message), type = "error")
        NULL
      })

      if (!is.null(arquivo)) {
        showNotification(
          sprintf("Relatório exportado com sucesso: %s", basename(arquivo)),
          type = "message"
        )
      }
    } else {
      showNotification("Exportação para Excel ainda não implementada", type = "info")
    }
  })

  output$status_exportacao <- renderUI({
    NULL
  })

  # Output: Histórico de coletas
  output$tab_historico_coletas <- DT::renderDT({
    inventario <- inventario_raw()
    if (is.null(inventario) || nrow(inventario) == 0) {
      return(DT::datatable(tibble(Mensagem = "Nenhum arquivo coletado encontrado."), rownames = FALSE))
    }

    historico <- tryCatch({
      gerar_historico_coletas(inventario)
    }, error = function(e) {
      message("Erro ao gerar histórico: ", e$message)
      tibble()
    })

    if (nrow(historico) == 0) {
      return(DT::datatable(tibble(Mensagem = "Nenhum histórico disponível."), rownames = FALSE))
    }

    historico_display <- historico %>%
      mutate(
        mes_label = sprintf("%s/%04d", sprintf("%02d", month(mes_coleta)), ano_coleta),
        tamanho_total_mb = sprintf("%.2f MB", tamanho_total_mb)
      ) %>%
      select(portal, mes_label, n_coletas, total_registros_estimado, tamanho_total_mb) %>%
      rename(
        "Portal" = portal,
        "Mês" = mes_label,
        "Coletas" = n_coletas,
        "Registros (est.)" = total_registros_estimado,
        "Tamanho" = tamanho_total_mb
      )

    DT::datatable(
      historico_display,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 12,
        scrollX = TRUE,
        order = list(list(1, "desc"))
      )
    )
  })
}
