############################################################
# mod_analise_textual.R
# Modulo Shiny: Analise Textual & Qualitativa da Violencia
# Bigramas, TF-IDF, Enquadramento Tematico e KWIC
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

if (file.exists("R/analise_textual.R")) source("R/analise_textual.R")

mod_analise_textual_ui <- function(id) {
  ns <- NS(id)

  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      title = tags$span(icon("align-left"), " Filtros Textuais"),
      width = 300,
      open = "desktop",
      dateRangeInput(
        ns("txt_data"),
        "Período:",
        start = as.Date(format(Sys.Date(), "%Y-01-01")),
        end   = Sys.Date(),
        format = "dd/mm/yyyy",
        language = "pt-BR"
      ),
      checkboxInput(ns("txt_violento"), "Apenas crimes violentos", value = TRUE),
      selectInput(ns("txt_portal"), "Portal:", choices = "Todos"),
      selectInput(ns("txt_categoria"), "Categoria:", choices = "Todas"),
      checkboxInput(
        ns("txt_remover_genericos"),
        "Remover termos genéricos (Manaus, AM, polícia, preso)",
        value = TRUE
      ),
      sliderInput(ns("txt_top_n"), "Top termos/bigramas:", min = 8, max = 30, value = 18, step = 2),
      tags$hr(),
      textInput(
        ns("kwic_termo"),
        label = "Busca KWIC (termo ou expressão):",
        value = "tiros",
        placeholder = "Ex.: zona leste, facção, medida protetiva..."
      ),
      tags$small(
        class = "text-muted",
        "Dica: na aba KWIC, pesquise qualquer termo/bigrama para ler as manchetes reais com destaque no contexto."
      )
    ),

    # Sintese Qualitativa (Storytelling)
    uiOutput(ns("story_textual")),

    bslib::navset_card_tab(
      id = ns("tabs_textual"),
      full_screen = TRUE,

      bslib::nav_panel(
        title = tagList(icon("project-diagram"), " Bigramas (Padrões)"),
        div(class = "story-takeaway", textOutput(ns("takeaway_bigramas"))),
        plotly::plotlyOutput(ns("plot_bigramas"), height = "460px")
      ),

      bslib::nav_panel(
        title = tagList(icon("balance-scale"), " TF-IDF (Viés Editorial)"),
        div(
          class = "d-flex flex-wrap align-items-center justify-content-between gap-2 mb-2",
          div(class = "story-takeaway mb-0", "Termos estatisticamente mais distintivos de cada grupo (revela diferenças de enquadramento editorial e vocabulário típico)."),
          radioButtons(
            ns("tfidf_grupo"),
            label = NULL,
            choices = c("Comparar por Portal" = "portal", "Comparar por Categoria" = "categoria"),
            selected = "portal",
            inline = TRUE
          )
        ),
        plotly::plotlyOutput(ns("plot_tfidf"), height = "480px")
      ),

      bslib::nav_panel(
        title = tagList(icon("layer-group"), " Enquadramento (Meio × Espaço × Mídia)"),
        div(class = "story-takeaway", textOutput(ns("takeaway_enquadramento"))),
        bslib::layout_column_wrap(
          width = 1 / 3,
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Meio / Instrumento"),
            plotly::plotlyOutput(ns("plot_meio"), height = "340px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Espaço / Território"),
            plotly::plotlyOutput(ns("plot_espaco"), height = "340px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Enquadramento Midiático"),
            plotly::plotlyOutput(ns("plot_midia"), height = "340px")
          )
        )
      ),

      bslib::nav_panel(
        title = tagList(icon("search"), " KWIC (Concordância Qualitativa)"),
        div(class = "story-takeaway", textOutput(ns("takeaway_kwic"))),
        DT::DTOutput(ns("tab_kwic"))
      )
    )
  )
}

mod_analise_textual_server <- function(id, dados_enr) {
  moduleServer(id, function(input, output, session) {
    kwic_debounced <- debounce(reactive(input$kwic_termo), 300)

    observeEvent(dados_enr(), {
      df <- dados_enr()
      if (is.null(df) || nrow(df) == 0) return()

      datas_validas <- df$data_pub[!is.na(df$data_pub)]
      if (length(datas_validas) > 0) {
        updateDateRangeInput(session, "txt_data", start = min(datas_validas), end = max(datas_validas))
      }
      updateSelectInput(session, "txt_portal", choices = c("Todos", sort(unique(na.omit(df$portal)))), selected = "Todos")
      updateSelectInput(session, "txt_categoria", choices = c("Todas", sort(unique(na.omit(df$categoria)))), selected = "Todas")
    }, ignoreNULL = FALSE)

    dados_txt <- reactive({
      df <- dados_enr()
      if (is.null(df) || nrow(df) == 0) return(df)

      if (!is.null(input$txt_data) && length(input$txt_data) == 2 && !any(is.na(input$txt_data))) {
        df <- df %>% filter(!is.na(data_pub), data_pub >= as.Date(input$txt_data[1]), data_pub <= as.Date(input$txt_data[2]))
      }
      if (isTRUE(input$txt_violento) && "crime_violento" %in% names(df)) {
        df <- df %>% filter(crime_violento == TRUE)
      }
      if (!is.null(input$txt_portal) && input$txt_portal != "Todos") {
        df <- df %>% filter(portal == input$txt_portal)
      }
      if (!is.null(input$txt_categoria) && input$txt_categoria != "Todas") {
        df <- df %>% filter(categoria == input$txt_categoria)
      }
      df
    })

    enquadramento_df <- reactive({
      df <- dados_txt()
      if (is.null(df) || nrow(df) == 0) return(NULL)
      classificar_enquadramento_violencia(df$titulo)
    })

    bigramas_df <- reactive({
      df <- dados_txt()
      if (is.null(df) || nrow(df) == 0) return(tibble())
      extrair_bigramas(
        df$titulo,
        top_n = if (is.null(input$txt_top_n)) 18 else input$txt_top_n,
        remover_genericos = isTRUE(input$txt_remover_genericos)
      )
    })

    output$story_textual <- renderUI({
      df <- dados_txt()
      if (is.null(df) || nrow(df) == 0) {
        return(div(
          class = "story-brief",
          div(class = "story-brief-kicker", "Síntese Textual & Qualitativa"),
          p(class = "story-brief-text", "Sem manchetes no recorte atual para minerar.")
        ))
      }

      bg <- bigramas_df()
      enq <- enquadramento_df()

      top_bg <- if (nrow(bg) > 0) sprintf("'%s' (%d ocorrências)", bg$bigrama[1], bg$n[1]) else "sem bigrama dominante"
      meio_esp <- enq %>% filter(meio_instrumento != "Não especificado") %>% count(meio_instrumento, sort = TRUE)
      top_meio <- if (nrow(meio_esp) > 0) sprintf("%s (%d)", meio_esp$meio_instrumento[1], meio_esp$n[1]) else "não especificado"
      enq_top <- enq %>% count(enquadramento_midiatico, sort = TRUE) %>% slice(1)
      pct_enq <- round(100 * enq_top$n[1] / nrow(enq), 1)

      div(
        class = "story-brief",
        div(class = "story-brief-kicker", "Síntese Qualitativa do Corpus"),
        p(
          class = "story-brief-text",
          sprintf(
            "Análise de %s manchetes: o padrão léxico mais recorrente é %s. Entre os casos com instrumento explícito, predomina %s. No enquadramento jornalístico, %s%% das manchetes seguem o perfil '%s'.",
            format(nrow(df), big.mark = ".", decimal.mark = ","),
            top_bg,
            top_meio,
            format(pct_enq, decimal.mark = ","),
            enq_top$enquadramento_midiatico[1]
          )
        )
      )
    })

    output$takeaway_bigramas <- renderText({
      bg <- bigramas_df()
      if (nrow(bg) == 0) return("Sem bigramas suficientes no recorte.")
      sprintf(
        "Pares de palavras consecutivas revelam modus operandi e territorialidade. Líder: '%s' (%d manchetes; %s%% do recorte).",
        bg$bigrama[1], bg$n[1], format(bg$pct[1], decimal.mark = ",")
      )
    })

    output$plot_bigramas <- plotly::renderPlotly({
      bg <- bigramas_df()
      validate(need(nrow(bg) > 0, "Sem bigramas suficientes no recorte selecionado."))

      bg_plot <- bg %>%
        mutate(cor = ifelse(row_number() <= 2, "#1B365D", "#94A3B8")) %>%
        arrange(n)

      plotly::plot_ly(
        bg_plot,
        x = ~n,
        y = ~factor(bigrama, levels = bigrama),
        type = "bar",
        orientation = "h",
        marker = list(color = ~cor),
        text = ~paste0(n, " (", pct, "%)"),
        textposition = "outside",
        hovertemplate = "<b>%{y}</b><br>Ocorrências: %{x} (%{customdata}%)<extra></extra>",
        customdata = ~pct
      ) %>%
        plotly::layout(
          xaxis = list(title = "Frequência nas manchetes", showgrid = FALSE),
          yaxis = list(title = ""),
          margin = list(l = 175, r = 65, t = 15)
        )
    })

    output$plot_tfidf <- plotly::renderPlotly({
      df <- dados_txt()
      validate(need(!is.null(df) && nrow(df) > 0, "Sem dados no recorte."))
      col_g <- if (is.null(input$tfidf_grupo)) "portal" else input$tfidf_grupo

      tf <- calcular_tfidf_grupos(
        df,
        col_grupo = col_g,
        top_n = 6,
        remover_genericos = isTRUE(input$txt_remover_genericos)
      )
      validate(need(nrow(tf) > 0, "É necessário ter ao menos 2 grupos com termos recorrentes no recorte para calcular TF-IDF."))

      tf <- tf %>%
        mutate(label = paste0(termo, " (", grupo, ")")) %>%
        arrange(tfidf)

      plotly::plot_ly(
        tf,
        x = ~round(tfidf, 4),
        y = ~factor(label, levels = label),
        color = ~grupo,
        colors = c("#1B365D", "#0F766E", "#991B1B", "#B45309", "#475569", "#2563EB", "#C2410C"),
        type = "bar",
        orientation = "h",
        hovertemplate = "<b>%{customdata}</b><br>Grupo: %{fullData.name}<br>TF-IDF: %{x:.4f}<extra></extra>",
        customdata = ~termo
      ) %>%
        plotly::layout(
          xaxis = list(title = "Score TF-IDF (distintividade)", showgrid = FALSE),
          yaxis = list(title = ""),
          legend = list(orientation = "h", y = 1.08),
          margin = list(l = 185, r = 25, t = 35)
        )
    })

    output$takeaway_enquadramento <- renderText({
      enq <- enquadramento_df()
      if (is.null(enq) || nrow(enq) == 0) return("")
      n_sens <- sum(enq$enquadramento_midiatico == "Sensacionalista / visual")
      n_rio  <- sum(enq$espaco_territorio == "Rio / embarcação (AM)")
      sprintf(
        "Codificação temática automática: %d manchetes com enquadramento sensacionalista/visual e %d ocorrências em ambiente fluvial/embarcações (especificidade amazônica).",
        n_sens, n_rio
      )
    })

    plot_bar_tema <- function(vec, cor_destaque = "#1B365D") {
      tab <- tibble(item = vec) %>%
        count(item, sort = TRUE) %>%
        mutate(
          pct = round(100 * n / sum(n), 1),
          cor = ifelse(row_number() == 1 & item != "Não especificado", cor_destaque,
                       ifelse(item == "Não especificado", "#CBD5E1", "#64748B"))
        ) %>%
        arrange(n)

      plotly::plot_ly(
        tab,
        x = ~n,
        y = ~factor(item, levels = item),
        type = "bar",
        orientation = "h",
        marker = list(color = ~cor),
        text = ~paste0(pct, "%"),
        textposition = "outside",
        hovertemplate = "<b>%{y}</b><br>Manchetes: %{x} (%{customdata}%)<extra></extra>",
        customdata = ~pct
      ) %>%
        plotly::layout(
          xaxis = list(title = "Manchetes", showgrid = FALSE),
          yaxis = list(title = ""),
          margin = list(l = 155, r = 45, t = 10)
        )
    }

    output$plot_meio <- plotly::renderPlotly({
      enq <- enquadramento_df()
      validate(need(!is.null(enq) && nrow(enq) > 0, "Sem dados."))
      plot_bar_tema(enq$meio_instrumento, cor_destaque = "#991B1B")
    })

    output$plot_espaco <- plotly::renderPlotly({
      enq <- enquadramento_df()
      validate(need(!is.null(enq) && nrow(enq) > 0, "Sem dados."))
      plot_bar_tema(enq$espaco_territorio, cor_destaque = "#0F766E")
    })

    output$plot_midia <- plotly::renderPlotly({
      enq <- enquadramento_df()
      validate(need(!is.null(enq) && nrow(enq) > 0, "Sem dados."))
      plot_bar_tema(enq$enquadramento_midiatico, cor_destaque = "#1B365D")
    })

    kwic_df <- reactive({
      buscar_kwic(dados_txt(), kwic_debounced())
    })

    output$takeaway_kwic <- renderText({
      termo <- trimws(if (is.null(kwic_debounced())) "" else kwic_debounced())
      if (!nzchar(termo)) return("Digite um termo ou bigrama na barra lateral para inspecionar o contexto real das manchetes.")
      k <- kwic_df()
      sprintf("Encontradas %d manchetes contendo '%s' no recorte atual.", nrow(k), termo)
    })

    output$tab_kwic <- DT::renderDT({
      k <- kwic_df()
      validate(need(nrow(k) > 0, "Nenhuma manchete encontrada para este termo no recorte selecionado."))
      DT::datatable(
        k,
        rownames = FALSE,
        escape = FALSE,
        extensions = "Buttons",
        options = list(
          dom = "Bfrtip",
          buttons = c("copy", "csv"),
          pageLength = 15,
          scrollX = TRUE,
          order = list(list(0, "desc"))
        )
      )
    })
  })
}
