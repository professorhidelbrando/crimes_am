############################################################
# APP SHINY - Monitor de Crimes Violentos (Amazonas)
# Versao 1.9.3 - Capa Editorial Executiva, Navegacao Fluida & Artigo Embutido (www/)
############################################################
library(shiny)
source("global.R")
source("R/mod_dashboard.R")
source("R/mod_evolucao_anual.R")
source("R/mod_analise_textual.R")
source("R/mod_relatorios.R")
source("R/mod_controle_coleta.R")
source("R/mod_equipes_e_parcerias.R")

ui <- bslib::page_navbar(
  title = tags$span(icon("shield-alt"), " Crimes AM"),
  id = "tabs_main",
  selected = "tab_inicio",
  fillable = FALSE,
  theme = bslib::bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#1B365D",
    secondary = "#0F766E"
  ),
  header = tags$head(
    tags$link(rel = "stylesheet", href = "style.css"),
    tags$script(HTML("
      document.addEventListener('DOMContentLoaded', function() {
        // Rola suavemente ao topo ao trocar de aba principal
        document.addEventListener('shown.bs.tab', function(ev) {
          if (ev.target && ev.target.closest('.navbar')) {
            window.scrollTo({ top: 0, behavior: 'smooth' });
          }
        });
        // Botao flutuante Voltar ao Topo
        var btn = document.createElement('button');
        btn.id = 'btnScrollTop';
        btn.type = 'button';
        btn.title = 'Voltar ao topo';
        btn.setAttribute('aria-label', 'Voltar ao topo');
        btn.innerHTML = '&#8593;';
        btn.onclick = function() { window.scrollTo({ top: 0, behavior: 'smooth' }); };
        document.body.appendChild(btn);
        window.addEventListener('scroll', function() {
          btn.classList.toggle('visible', window.scrollY > 320);
        }, { passive: true });
      });
    "))
  ),
  footer = tags$footer(
    class = "app-footer",
    tags$span("Monitor de Crimes Violentos — Amazonas · NuPeC / LAMAPP (UFAM / ICET) · v1.9.3"),
    tags$span(
      class = "app-footer-links",
      tags$a(href = "https://professorhidelbrando.github.io/crimes_am/", target = "_blank", rel = "noopener noreferrer", "Portal HTML"),
      " · ",
      tags$a(href = "https://github.com/professorhidelbrando/crimes_am", target = "_blank", rel = "noopener noreferrer", "GitHub")
    )
  ),

  # 1. INICIO (Capa Editorial Executiva: Header + KPIs + Grafico da Decada + Sobre)
  bslib::nav_panel(
    title = "Início",
    value = "tab_inicio",
    icon = icon("home"),
    div(
      class = "header-nupec",
      div(
        class = "titulo-projeto",
        div(
          class = "titulo-projeto-row",
          div(
            class = "titulo-projeto-logos titulo-projeto-logos-left",
            tags$img(src = "logo_lamapp.jpg", class = "logo-parceiro", alt = "LAMAPP"),
            tags$img(src = "logo_nupec.jpg", class = "logo-parceiro", alt = "NuPeC")
          ),
          div(
            class = "titulo-projeto-text",
            "Monitor de Crimes Violentos — Amazonas"
          ),
          div(
            class = "titulo-projeto-logos titulo-projeto-logos-right",
            tags$img(src = "Logo_UFAM.png", class = "logo-parceiro", alt = "UFAM"),
            tags$img(src = "Logomarca ICET sem fundo PNG P.png", class = "logo-parceiro", alt = "ICET")
          )
        )
      ),
      div(class = "subtitulo-projeto", "Observatório Quanti-Quali de Segurança Pública · NUPEC / LAMAPP — UFAM / ICET"),
      div(class = "subtitulo-meta", textOutput("ultima_atualizacao", inline = TRUE)),
      div(
        class = "d-flex flex-wrap justify-content-center gap-2 mt-3",
        actionButton("go_monitor", "Explorar Monitor Dinâmico", icon = icon("chart-line"), class = "btn btn-sm hero-cta-primary"),
        actionButton("go_anual", "Evolução na Década (2015–2026)", icon = icon("calendar-alt"), class = "btn btn-sm hero-cta-secondary")
      )
    ),

    # KPIs ao vivo da base
    uiOutput("home_kpis"),

    # Painel Executivo da Capa: Grafico da Decada (8 cols) + Sobre o Observatorio (4 cols)
    bslib::layout_columns(
      col_widths = c(8, 4),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          class = "d-flex justify-content-between align-items-center",
          tags$span(icon("chart-bar"), " Panorama da Década — Crimes Violentos × Letalidade"),
          tags$small(class = "text-muted", "2016–2026 · todos os portais")
        ),
        bslib::card_body(
          plotly::plotlyOutput("home_plot_decada", height = "345px")
        )
      ),
      bslib::card(
        bslib::card_header(tags$span(icon("info-circle"), " Sobre o Observatório")),
        bslib::card_body(
          class = "d-flex flex-column justify-content-between",
          div(
            p(class = "small text-muted mb-2",
              "Sistema aberto e reprodutível do NuPeC e LAMAPP (UFAM/ICET) para monitoramento automatizado, classificação semântica e análise longitudinal de notícias policiais no Amazonas."),
            p(class = "small text-muted mb-3",
              "Use o menu superior fixo para navegar entre o Monitor Dinâmico (filtros e território), Década (coortes balanceadas), Análise Textual (KWIC/TF-IDF) e Auditoria (Q01–Q10)."),
            tags$div(
              class = "mb-3",
              tags$small(class = "fw-bold d-block mb-1", "Fontes monitoradas:"),
              tags$span(class = "badge bg-light text-dark border me-1 mb-1", "A Crítica"),
              tags$span(class = "badge bg-light text-dark border me-1 mb-1", "D24AM"),
              tags$span(class = "badge bg-light text-dark border me-1 mb-1", "Em Tempo"),
              tags$span(class = "badge bg-light text-dark border me-1 mb-1", "G1 Amazonas")
            )
          ),
          div(
            class = "d-grid gap-2",
            actionButton("btn_modal_metodo", "Metodologia completa", icon = icon("book-open"), class = "btn btn-outline-primary btn-sm"),
            actionButton("btn_modal_citar", "Como Citar (ABNT / BibTeX)", icon = icon("quote-right"), class = "btn btn-outline-secondary btn-sm")
          )
        )
      )
    )
  ),

  # 2. MONITOR DINAMICO
  bslib::nav_panel(
    title = "Monitor",
    value = "tab_monitor",
    icon = icon("chart-line"),
    mod_dashboard_ui("dashboard")
  ),

  # 3. EVOLUCAO ANUAL (DECADA)
  bslib::nav_panel(
    title = "Década",
    value = "tab_anual",
    icon = icon("calendar-alt"),
    mod_evolucao_anual_ui("evolucao_anual")
  ),

  # 4. ANALISE TEXTUAL
  bslib::nav_panel(
    title = "Textual",
    value = "tab_textual",
    icon = icon("align-left"),
    mod_analise_textual_ui("textual")
  ),

  # 5. AUDITORIA & RELATORIOS
  bslib::nav_panel(
    title = "Auditoria",
    value = "tab_auditoria",
    icon = icon("clipboard-check"),
    mod_relatorios_ui("relatorios")
  ),

  # 6. GESTAO & PROJETO (menu consolidado)
  bslib::nav_menu(
    title = "Gestão",
    icon = icon("sliders-h"),
    bslib::nav_panel(
      title = "Controle da Coleta",
      value = "tab_coleta",
      icon = icon("database"),
      mod_controle_coleta_ui("coleta")
    ),
    bslib::nav_panel(
      title = "Artigo em elaboração",
      value = "tab_artigo",
      icon = icon("file-alt"),
      bslib::card(
        bslib::card_body(uiOutput("artigo_ui"))
      )
    ),
    bslib::nav_panel(
      title = "Equipe e Parcerias",
      value = "tab_equipe",
      icon = icon("users"),
      mod_equipes_e_parcerias_ui("equipes")
    ),
    bslib::nav_item(
      tags$a(
        href = "https://professorhidelbrando.github.io/crimes_am/",
        target = "_blank",
        rel = "noopener noreferrer",
        icon("external-link-alt"), " Portal HTML Público"
      )
    )
  ),

  bslib::nav_spacer(),
  bslib::nav_item(
    bslib::input_dark_mode(id = "dark_mode", mode = "light")
  )
)

server <- function(input, output, session) {
  dados_enr <- reactiveVal(carregar_principal())
  dados_est <- reactiveVal(carregar_estaticos())

  # Atalhos limpos da Capa
  observeEvent(input$go_monitor, { bslib::nav_select("tabs_main", "tab_monitor", session = session) })
  observeEvent(input$go_anual,   { bslib::nav_select("tabs_main", "tab_anual",   session = session) })

  observeEvent(input$btn_modal_metodo, {
    showModal(modalDialog(
      title = tags$span(icon("book-open"), " Sobre o Projeto e Metodologia"),
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Fechar"),
      carregar_apresentacao()
    ))
  })

  observeEvent(input$btn_modal_citar, {
    showModal(modalDialog(
      title = tags$span(icon("quote-right"), " Como Citar este Observatório"),
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Fechar"),
      tags$strong("ABNT:"),
      tags$pre(
        id = "cite_abnt_modal",
        class = "p-2 bg-light border rounded small mt-1",
        style = "white-space: pre-wrap;",
        "RODRIGUES, Hidelbrando Ferreira; NUPEC; LAMAPP. Monitor de Crimes Violentos — Amazonas (v1.9.2). Itacoatiara: Universidade Federal do Amazonas (UFAM/ICET), 2026. Disponível em: https://professorhidelbrando.github.io/crimes_am/."
      ),
      tags$button(
        type = "button",
        class = "btn btn-outline-primary btn-sm mb-3",
        onclick = "navigator.clipboard.writeText(document.getElementById('cite_abnt_modal').innerText); this.innerText='Copiado!'; setTimeout(() => this.innerText='Copiar ABNT', 1800);",
        "Copiar ABNT"
      ),
      tags$br(),
      tags$strong("BibTeX:"),
      tags$pre(
        id = "cite_bib_modal",
        class = "p-2 bg-light border rounded small mt-1",
        style = "white-space: pre-wrap;",
        "@misc{rodrigues2026crimesam,\n  author = {Rodrigues, Hidelbrando Ferreira and NuPeC and LAMAPP},\n  title  = {Monitor de Crimes Violentos -- Amazonas (v1.9.2)},\n  year   = {2026},\n  publisher = {UFAM / ICET},\n  url    = {https://professorhidelbrando.github.io/crimes_am/}\n}"
      ),
      tags$button(
        type = "button",
        class = "btn btn-outline-primary btn-sm",
        onclick = "navigator.clipboard.writeText(document.getElementById('cite_bib_modal').innerText); this.innerText='Copiado!'; setTimeout(() => this.innerText='Copiar BibTeX', 1800);",
        "Copiar BibTeX"
      )
    ))
  })

  output$home_plot_decada <- plotly::renderPlotly({
    df <- dados_enr()
    if (is.null(df) || nrow(df) == 0 || !exists("calcular_evolucao_anual", mode = "function")) {
      return(plotly::plotly_empty(type = "scatter", mode = "markers"))
    }
    ev <- calcular_evolucao_anual(df, coorte = "todos", apenas_violentos = TRUE, eventos_unicos = FALSE)
    tab <- ev$tabela
    if (nrow(tab) == 0) return(plotly::plotly_empty(type = "scatter", mode = "markers"))

    plotly::plot_ly(tab, x = ~ano) %>%
      plotly::add_bars(
        y = ~total,
        name = "Crimes Violentos",
        marker = list(color = "#1B365D"),
        hovertemplate = "<b>%{x}</b><br>Crimes violentos: %{y:,}<extra></extra>"
      ) %>%
      plotly::add_trace(
        y = ~letalidade_pct,
        name = "Letalidade (%)",
        yaxis = "y2",
        type = "scatter",
        mode = "lines+markers",
        line = list(color = "#991B1B", width = 2.4),
        marker = list(color = "#991B1B", size = 6),
        hovertemplate = "<b>%{x}</b><br>Letalidade: %{y:.1f}%<extra></extra>"
      ) %>%
      plotly::layout(
        xaxis = list(title = "", dtick = 1, showgrid = FALSE),
        yaxis = list(title = "Crimes Violentos", rangemode = "tozero"),
        yaxis2 = list(title = "Letalidade (%)", overlaying = "y", side = "right", rangemode = "tozero", showgrid = FALSE),
        legend = list(orientation = "h", y = 1.12),
        margin = list(t = 30, r = 50, b = 30)
      )
  })

  output$home_kpis <- renderUI({
    df <- dados_enr()
    if (is.null(df) || nrow(df) == 0) return(NULL)
    n_tot  <- nrow(df)
    n_viol <- sum(df$crime_violento == TRUE, na.rm = TRUE)
    n_uniq <- if ("possivel_duplicata_cross_portal" %in% names(df)) sum(!df$possivel_duplicata_cross_portal, na.rm = TRUE) else n_tot
    dts    <- df$data_pub[!is.na(df$data_pub)]
    span   <- if (length(dts) > 0) sprintf("%s a %s", format(min(dts), "%Y"), format(max(dts), "%Y")) else "—"
    n_port <- dplyr::n_distinct(df$portal)

    bslib::layout_column_wrap(
      width = 1 / 4,
      fill = FALSE,
      class = "mb-3",
      div(
        class = "kpi-editorial",
        div(class = "kpi-editorial-label", "Notícias consolidadas"),
        div(class = "kpi-editorial-value", format(n_tot, big.mark = ".", decimal.mark = ",")),
        div(class = "kpi-editorial-sub", sprintf("%d portais monitorados", n_port))
      ),
      div(
        class = "kpi-editorial kpi-letal",
        div(class = "kpi-editorial-label", "Crimes violentos"),
        div(class = "kpi-editorial-value", format(n_viol, big.mark = ".", decimal.mark = ",")),
        div(class = "kpi-editorial-sub", sprintf("%.1f%% da base classificada", 100 * n_viol / max(n_tot, 1)))
      ),
      div(
        class = "kpi-editorial kpi-teal",
        div(class = "kpi-editorial-label", "Eventos únicos estimados"),
        div(class = "kpi-editorial-value", format(n_uniq, big.mark = ".", decimal.mark = ",")),
        div(class = "kpi-editorial-sub", "Após deduplicação cross-portal")
      ),
      div(
        class = "kpi-editorial kpi-alerta",
        div(class = "kpi-editorial-label", "Horizonte histórico"),
        div(class = "kpi-editorial-value", span),
        div(class = "kpi-editorial-sub", if (length(dts) > 0) sprintf("Até %s", format(max(dts), "%d/%m/%Y")) else "")
      )
    )
  })

  stamp_arquivo <- function(path) {
    if (is.null(path) || !file.exists(path)) return("missing")
    info <- file.info(path)
    paste(path, info$mtime, info$size, sep = "|")
  }

  dados_enr_poll <- reactivePoll(
    intervalMillis = 5000,
    session = session,
    checkFunc = function() {
      stamp_arquivo(localizar_arquivo(DIR_PROCESSED, "crimes_classificados.csv"))
    },
    valueFunc = function() {
      carregar_principal()
    }
  )

  observeEvent(dados_enr_poll(), {
    dados_enr(dados_enr_poll())
  }, ignoreInit = TRUE)

  dados_est_poll <- reactivePoll(
    intervalMillis = 5000,
    session = session,
    checkFunc = function() {
      arquivos <- c(
        "04_resumo_geral.csv",
        "04_indice_letal_mensal.csv",
        "04_anomalias_classificacao.csv"
      )
      stamps <- vapply(arquivos, function(nome) {
        stamp_arquivo(localizar_arquivo(DIR_OUTPUTS, nome))
      }, character(1))
      paste(stamps, collapse = "||")
    },
    valueFunc = function() {
      carregar_estaticos()
    }
  )

  observeEvent(dados_est_poll(), {
    dados_est(dados_est_poll())
  }, ignoreInit = TRUE)

  output$ultima_atualizacao <- renderText({
    dados_enr()
    arq <- localizar_arquivo(DIR_PROCESSED, "crimes_classificados.csv")
    if (!is.null(arq) && file.exists(arq)) {
      mtime <- file.info(arq)$mtime
      return(paste0("Última atualização dos dados: ", format(mtime, "%d/%m/%Y %H:%M")))
    }
    "Base de dados ainda não carregada"
  })

  output$apresentacao_md <- renderUI({
    carregar_apresentacao()
  })

  output$artigo_ui <- renderUI({
    if (file.exists(file.path("www", "artigo_crimes_am.html"))) {
      src_iframe <- "artigo_crimes_am.html"
    } else if (file.exists(file.path("docs", "ArtigoWebSrapingSegurancapublica.html"))) {
      shiny::addResourcePath("artigo_docs", normalizePath("docs", mustWork = FALSE))
      src_iframe <- "artigo_docs/ArtigoWebSrapingSegurancapublica.html"
    } else {
      return(HTML("<p><strong>Artigo indisponível:</strong> execute a compilação do RMarkdown para gerar <code>www/artigo_crimes_am.html</code>.</p>"))
    }

    tagList(
      div(
        class = "d-flex flex-wrap justify-content-between align-items-center gap-2 mb-2",
        tags$small(class = "text-muted", "Artigo científico compilado com a base consolidada (2015–2026, 4 figuras e 3 tabelas dinâmicas)."),
        tags$a(
          href = src_iframe,
          target = "_blank",
          rel = "noopener noreferrer",
          class = "btn btn-outline-primary btn-sm",
          icon("external-link-alt"), " Abrir em tela cheia"
        )
      ),
      tags$iframe(
        src = src_iframe,
        style = "width: 100%; height: 82vh; border: 1px solid var(--cm-border); border-radius: 10px; background: #fff;"
      )
    )
  })
  outputOptions(output, "artigo_ui", suspendWhenHidden = TRUE)

  mod_dashboard_server("dashboard", dados_enr)
  mod_evolucao_anual_server("evolucao_anual", dados_enr)
  mod_analise_textual_server("textual", dados_enr)
  mod_relatorios_server("relatorios", dados_est, dados_enr)
  mod_controle_coleta_server("coleta", dados_enr, dados_est)
  mod_equipes_e_parcerias_server("equipes")
}

shinyApp(ui, server)
