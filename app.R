############################################################
# APP SHINY - Monitor de Crimes Violentos (Amazonas)
# Versao 1.9.0 - Navegacao Fluida, Hub Interativo & bslib 5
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
    tags$span("Monitor de Crimes Violentos — Amazonas · NuPeC / LAMAPP (UFAM / ICET) · v1.9.0"),
    tags$span(
      class = "app-footer-links",
      tags$a(href = "https://professorhidelbrando.github.io/crimes_am/", target = "_blank", rel = "noopener noreferrer", "Portal HTML"),
      " · ",
      tags$a(href = "https://github.com/professorhidelbrando/crimes_am", target = "_blank", rel = "noopener noreferrer", "GitHub")
    )
  ),

  # 1. INICIO (Hub de Acesso Rapido + KPIs Vivos + Metodologia Recolhivel)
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
      div(class = "subtitulo-meta", textOutput("ultima_atualizacao", inline = TRUE))
    ),

    # KPIs ao vivo da base
    uiOutput("home_kpis"),

    # Hub de Navegacao Rapida (1 clique para qualquer modulo)
    div(
      class = "quick-nav-grid mb-3",
      actionLink(
        "go_monitor",
        class = "quick-nav-card",
        div(class = "quick-nav-icon qn-navy", icon("chart-line")),
        div(
          class = "quick-nav-body",
          div(class = "quick-nav-title", "Monitor Dinâmico"),
          div(class = "quick-nav-desc", "Filtros combinados, tendência temporal, curva acumulada, Zonas de Manaus, interior e evidências.")
        ),
        div(class = "quick-nav-arrow", icon("chevron-right"))
      ),
      actionLink(
        "go_anual",
        class = "quick-nav-card",
        div(class = "quick-nav-icon qn-teal", icon("calendar-alt")),
        div(
          class = "quick-nav-body",
          div(class = "quick-nav-title", "Evolução na Década (Ano a Ano)"),
          div(class = "quick-nav-desc", "Série 2015–2026 com coortes balanceadas, marcos de entrada dos portais, YoY, CAGR e Mann-Kendall.")
        ),
        div(class = "quick-nav-arrow", icon("chevron-right"))
      ),
      actionLink(
        "go_textual",
        class = "quick-nav-card",
        div(class = "quick-nav-icon qn-amber", icon("align-left")),
        div(
          class = "quick-nav-body",
          div(class = "quick-nav-title", "Análise Textual (Quali-Quanti)"),
          div(class = "quick-nav-desc", "Bigramas de modus operandi, TF-IDF por portal/categoria, enquadramento temático e busca KWIC.")
        ),
        div(class = "quick-nav-arrow", icon("chevron-right"))
      ),
      actionLink(
        "go_auditoria",
        class = "quick-nav-card",
        div(class = "quick-nav-icon qn-crimson", icon("clipboard-check")),
        div(
          class = "quick-nav-body",
          div(class = "quick-nav-title", "Auditoria & Relatórios"),
          div(class = "quick-nav-desc", "Validação de integridade Q01–Q10, comparação com APIs oficiais, índice de letalidade e anomalias.")
        ),
        div(class = "quick-nav-arrow", icon("chevron-right"))
      )
    ),

    # Documentacao e Citacao em Acordeao Limpo (sem poluir a tela inicial)
    bslib::accordion(
      id = "acc_inicio",
      open = FALSE,
      bslib::accordion_panel(
        title = "Sobre o Projeto, Portais Monitorados e Metodologia (v1.9.0)",
        icon = icon("book-open"),
        uiOutput("apresentacao_md")
      ),
      bslib::accordion_panel(
        title = "Como Citar este Observatório (ABNT & BibTeX)",
        icon = icon("quote-right"),
        fluidRow(
          column(
            width = 6,
            tags$strong("ABNT:"),
            tags$pre(
              id = "cite_abnt_shiny",
              class = "p-2 bg-light border rounded small mt-1",
              style = "white-space: pre-wrap;",
              "RODRIGUES, Hidelbrando Ferreira; NUPEC; LAMAPP. Monitor de Crimes Violentos — Amazonas (v1.9.0). Itacoatiara: Universidade Federal do Amazonas (UFAM/ICET), 2026. Disponível em: https://professorhidelbrando.github.io/crimes_am/."
            ),
            tags$button(
              type = "button",
              class = "btn btn-outline-secondary btn-sm",
              onclick = "navigator.clipboard.writeText(document.getElementById('cite_abnt_shiny').innerText); this.innerText='Copiado!'; setTimeout(() => this.innerText='Copiar ABNT', 1800);",
              "Copiar ABNT"
            )
          ),
          column(
            width = 6,
            tags$strong("BibTeX:"),
            tags$pre(
              id = "cite_bib_shiny",
              class = "p-2 bg-light border rounded small mt-1",
              style = "white-space: pre-wrap;",
              "@misc{rodrigues2026crimesam,\n  author = {Rodrigues, Hidelbrando Ferreira and NuPeC and LAMAPP},\n  title  = {Monitor de Crimes Violentos -- Amazonas (v1.9.0)},\n  year   = {2026},\n  publisher = {UFAM / ICET},\n  url    = {https://professorhidelbrando.github.io/crimes_am/}\n}"
            ),
            tags$button(
              type = "button",
              class = "btn btn-outline-secondary btn-sm",
              onclick = "navigator.clipboard.writeText(document.getElementById('cite_bib_shiny').innerText); this.innerText='Copiado!'; setTimeout(() => this.innerText='Copiar BibTeX', 1800);",
              "Copiar BibTeX"
            )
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

  # Atalhos do Hub Inicial (navegacao em 1 clique)
  observeEvent(input$go_monitor,   { bslib::nav_select("tabs_main", "tab_monitor",   session = session) })
  observeEvent(input$go_anual,     { bslib::nav_select("tabs_main", "tab_anual",     session = session) })
  observeEvent(input$go_textual,   { bslib::nav_select("tabs_main", "tab_textual",   session = session) })
  observeEvent(input$go_auditoria, { bslib::nav_select("tabs_main", "tab_auditoria", session = session) })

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
    rmd <- "ArtigoWebSrapingSegurancapublica.Rmd"

    if (!file.exists(rmd)) {
      return(HTML("<p><strong>Artigo indisponível:</strong> arquivo ArtigoWebSrapingSegurancapublica.Rmd não encontrado.</p>"))
    }

    render_artigo_fallback_md <- function(rmd_path) {
      linhas <- tryCatch(
        readLines(rmd_path, warn = FALSE, encoding = "UTF-8"),
        error = function(e) character()
      )
      if (length(linhas) == 0) {
        return(HTML("<p><strong>Artigo indisponível:</strong> falha ao ler o arquivo .Rmd.</p>"))
      }

      if (trimws(linhas[1]) == "---") {
        pos <- which(trimws(linhas[-1]) == "---")[1]
        if (!is.na(pos)) {
          linhas <- linhas[-seq_len(pos + 1)]
        }
      }

      out <- character()
      in_chunk <- FALSE
      for (ln in linhas) {
        if (!in_chunk && grepl("^```\\{r", ln)) {
          in_chunk <- TRUE
          next
        }
        if (in_chunk && grepl("^```\\s*$", ln)) {
          in_chunk <- FALSE
          next
        }
        if (in_chunk) next
        out <- c(out, ln)
      }

      tmp_md <- file.path(tempdir(), "ArtigoWebSrapingSegurancapublica_fallback.md")
      tryCatch(writeLines(out, tmp_md, useBytes = TRUE), error = function(e) invisible(NULL))
      if (!file.exists(tmp_md)) {
        return(HTML("<p><strong>Artigo indisponível:</strong> falha ao gerar versão Markdown.</p>"))
      }
      includeMarkdown(tmp_md)
    }

    if (!requireNamespace("rmarkdown", quietly = TRUE) || !isTRUE(rmarkdown::pandoc_available())) {
      return(render_artigo_fallback_md(rmd))
    }

    out_dir <- tempdir()
    out_file <- file.path(out_dir, "ArtigoWebSrapingSegurancapublica.html")

    precisa_render <- !file.exists(out_file) ||
      isTRUE(file.info(out_file)$mtime < file.info(rmd)$mtime)

    if (isTRUE(precisa_render)) {
      tryCatch(
        rmarkdown::render(
          input = rmd,
          output_file = basename(out_file),
          output_dir = out_dir,
          quiet = TRUE,
          envir = new.env(parent = globalenv())
        ),
        error = function(e) {
          warning("Falha ao renderizar ArtigoWebSrapingSegurancapublica.Rmd: ", e$message)
        }
      )
    }

    if (!file.exists(out_file)) {
      return(render_artigo_fallback_md(rmd))
    }

    htmltools::includeHTML(out_file)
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
