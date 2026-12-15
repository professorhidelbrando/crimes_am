############################################################
# mod_coleta_inventario.R
# Submodulo server: Inventario e Gestao de Arquivos Raw
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

register_coleta_inventario_server <- function(
  input,
  output,
  session,
  dados_enr,
  inventario_raw,
  analise_gestao
) {
  # Atualizar filtro de portal do inventário quando portais mudarem
  observeEvent(input$portais, {
    portais <- input$portais
    if (!is.null(portais) && length(portais) > 0) {
      choices <- c("Todos", portais)
      updateSelectInput(session, "inventario_portal_filtro", choices = choices)
    }
  }, ignoreInit = TRUE)

  # Output: Resumo do inventário por portal
  output$tab_inventario_resumo <- DT::renderDT({
    inventario <- inventario_raw()
    if (is.null(inventario) || nrow(inventario) == 0) {
      return(DT::datatable(tibble(Mensagem = "Nenhum arquivo coletado encontrado."), rownames = FALSE))
    }

    resumo <- resumir_inventario_por_portal(inventario)
    if (nrow(resumo) == 0) {
      return(DT::datatable(tibble(Mensagem = "Nenhum arquivo válido encontrado."), rownames = FALSE))
    }

    resumo_display <- resumo %>%
      select(
        portal,
        periodo,
        n_arquivos,
        tamanho_total_mb,
        dias_coletados_total,
        n_processados,
        n_nao_processados,
        pct_processado,
        ultima_coleta
      ) %>%
      mutate(
        ultima_coleta = format(ultima_coleta, "%d/%m/%Y %H:%M"),
        tamanho_total_mb = sprintf("%.2f MB", tamanho_total_mb),
        pct_processado = sprintf("%.1f%%", pct_processado)
      ) %>%
      rename(
        "Portal" = portal,
        "Período" = periodo,
        "Arquivos" = n_arquivos,
        "Tamanho Total" = tamanho_total_mb,
        "Dias Coletados" = dias_coletados_total,
        "Processados" = n_processados,
        "Não Processados" = n_nao_processados,
        "% Processado" = pct_processado,
        "Última Coleta" = ultima_coleta
      )

    DT::datatable(
      resumo_display,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        order = list(list(8, "desc"))
      )
    ) %>%
      DT::formatStyle("Processados", backgroundColor = DT::styleEqual(0, "#ffcccc")) %>%
      DT::formatStyle("Não Processados", backgroundColor = DT::styleInterval(0, c("#ccffcc", "#ffffcc")))
  })

  # Output: Detalhamento de arquivos do inventário
  output$tab_inventario_detalhes <- DT::renderDT({
    inventario <- inventario_raw()
    if (is.null(inventario) || nrow(inventario) == 0) {
      return(DT::datatable(tibble(Mensagem = "Nenhum arquivo coletado encontrado."), rownames = FALSE))
    }

    portal_filtro <- input$inventario_portal_filtro
    inventario_filtrado <- inventario
    if (!is.null(portal_filtro) && portal_filtro != "Todos") {
      inventario_filtrado <- inventario_filtrado %>%
        filter(portal == portal_filtro)
    }

    if (nrow(inventario_filtrado) == 0) {
      return(DT::datatable(tibble(Mensagem = "Nenhum arquivo encontrado para o filtro selecionado."), rownames = FALSE))
    }

    detalhes <- inventario_filtrado %>%
      mutate(
        periodo = sprintf(
          "%s a %s",
          format(data_inicio, "%d/%m/%Y"),
          format(data_fim, "%d/%m/%Y")
        ),
        tamanho_kb = sprintf("%.2f KB", tamanho_kb),
        data_criacao = format(data_criacao, "%d/%m/%Y %H:%M"),
        status_display = ifelse(processado, "✓ Processado", "○ Não processado")
      ) %>%
      select(
        arquivo,
        portal,
        periodo,
        data_inicio,
        data_fim,
        dias_coletados,
        tamanho_kb,
        data_criacao,
        status_display
      ) %>%
      arrange(desc(data_criacao)) %>%
      rename(
        "Arquivo" = arquivo,
        "Portal" = portal,
        "Período" = periodo,
        "Data Início" = data_inicio,
        "Data Fim" = data_fim,
        "Dias" = dias_coletados,
        "Tamanho" = tamanho_kb,
        "Data Criação" = data_criacao,
        "Status" = status_display
      )

    DT::datatable(
      detalhes,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        order = list(list(7, "desc"))
      )
    ) %>%
      DT::formatStyle("Status", backgroundColor = DT::styleEqual("✓ Processado", "#ccffcc"))
  })

  # Output: Sobreposições detectadas
  output$tab_inventario_sobreposicoes <- DT::renderDT({
    inventario <- inventario_raw()
    if (is.null(inventario) || nrow(inventario) == 0) {
      return(DT::datatable(tibble(Mensagem = "Nenhum arquivo coletado encontrado."), rownames = FALSE))
    }

    sobreposicoes <- tryCatch({
      detectar_sobreposicoes(inventario)
    }, error = function(e) {
      tibble()
    })

    if (is.null(sobreposicoes) || nrow(sobreposicoes) == 0) {
      return(DT::datatable(
        tibble(Mensagem = "Nenhuma sobreposição detectada. Todos os arquivos têm períodos distintos."),
        rownames = FALSE
      ))
    }

    sobreposicoes_display <- sobreposicoes %>%
      mutate(
        periodo = sprintf(
          "%s a %s",
          format(data_inicio, "%d/%m/%Y"),
          format(data_fim, "%d/%m/%Y")
        )
      ) %>%
      select(
        arquivo,
        portal,
        periodo,
        data_inicio,
        data_fim,
        n_sobrepostos,
        arquivos_sobrepostos
      ) %>%
      arrange(portal, desc(data_inicio)) %>%
      rename(
        "Arquivo" = arquivo,
        "Portal" = portal,
        "Período" = periodo,
        "Data Início" = data_inicio,
        "Data Fim" = data_fim,
        "Nº Sobrepostos" = n_sobrepostos,
        "Arquivos Sobrepostos" = arquivos_sobrepostos
      )

    DT::datatable(
      sobreposicoes_display,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        order = list(list(2, "asc"), list(3, "desc"))
      )
    ) %>%
      DT::formatStyle("Nº Sobrepostos", backgroundColor = DT::styleInterval(0, c("#ccffcc", "#fff4cc")))
  })

  # Observador para análise de gestão
  observeEvent(input$btn_analisar_gestao, {
    inventario <- inventario_raw()
    dados_proc <- dados_enr()

    if (is.null(inventario) || nrow(inventario) == 0) {
      showNotification("Nenhum arquivo para analisar", type = "warning")
      return()
    }

    analise <- tryCatch({
      analisar_arquivos_para_gestao(
        inventario = inventario,
        dados_processados = dados_proc,
        dias_retencao = 180,
        manter_sempre_ultimos_meses = 3
      )
    }, error = function(e) {
      showNotification(paste("Erro na análise:", e$message), type = "error")
      NULL
    })

    if (!is.null(analise)) {
      analise_gestao(analise)
      showNotification("Análise concluída", type = "message")
    }
  })

  # Output: Tabela de gestão de arquivos
  output$tab_gestao_arquivos <- DT::renderDT({
    analise <- analise_gestao()
    if (is.null(analise)) {
      return(DT::datatable(
        tibble(Mensagem = "Clique em 'Analisar Arquivos' para ver recomendações de gestão."),
        rownames = FALSE
      ))
    }

    manter_display <- analise$manter %>%
      mutate(
        periodo_display = sprintf(
          "%s a %s",
          format(.data$data_inicio, "%d/%m/%Y"),
          format(.data$data_fim, "%d/%m/%Y")
        ),
        tamanho_display = sprintf("%.2f KB", .data$tamanho_kb),
        categoria = "Manter"
      ) %>%
      select(arquivo, portal, periodo_display, idade_dias, motivo, tamanho_display, categoria)

    consolidar_display <- analise$consolidar %>%
      mutate(
        periodo_display = sprintf(
          "%s a %s",
          format(.data$data_inicio, "%d/%m/%Y"),
          format(.data$data_fim, "%d/%m/%Y")
        ),
        tamanho_display = sprintf("%.2f KB", .data$tamanho_kb),
        categoria = "Consolidar"
      ) %>%
      select(arquivo, portal, periodo_display, idade_dias, motivo, tamanho_display, categoria)

    gestao <- bind_rows(manter_display, consolidar_display) %>%
      arrange(categoria, desc(idade_dias)) %>%
      rename(
        "Categoria" = categoria,
        "Arquivo" = arquivo,
        "Portal" = portal,
        "Período" = periodo_display,
        "Idade (dias)" = idade_dias,
        "Motivo" = motivo,
        "Tamanho" = tamanho_display
      )

    DT::datatable(
      gestao,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        order = list(list(0, "asc"), list(4, "desc"))
      )
    ) %>%
      DT::formatStyle(
        "Categoria",
        backgroundColor = DT::styleEqual(
          c("Manter", "Consolidar"),
          c("#ccffcc", "#fff4cc")
        )
      )
  })
}
