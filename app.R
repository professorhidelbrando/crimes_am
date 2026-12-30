############################################################
# APP SHINY - Monitor de Crimes Violentos (Amazonas)
# Versao 1.8.1 - Arquitetura modular bslib 5 (Editorial, Evolucao Anual, Territorio & Auditoria)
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
  title = tags$span(icon("shield-alt"), " Monitor de Crimes Violentos - AM"),
  id = "tabs_main",
  fillable = FALSE,
  theme = bslib::bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#1B365D",
    secondary = "#0F766E"
  ),
  header = tags$head(
    tags$link(rel = "stylesheet", href = "style.css")
  ),

  bslib::nav_panel(
    title = "Apresentação",
    icon = icon("info-circle"),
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
            "Monitor de Crimes Violentos - Amazonas"
          ),
          div(
            class = "titulo-projeto-logos titulo-projeto-logos-right",
            tags$img(src = "Logo_UFAM.png", class = "logo-parceiro", alt = "UFAM"),
            tags$img(src = "Logomarca ICET sem fundo PNG P.png", class = "logo-parceiro", alt = "ICET")
          )
        )
      ),
      div(class = "subtitulo-projeto", "NUPEC / LAMAPP — UFAM / ICET"),
      div(class = "subtitulo-meta", textOutput("ultima_atualizacao", inline = TRUE))
    ),
    bslib::card(
      bslib::card_body(
        uiOutput("apresentacao_md")
      )
    ),
    div(
      class = "panel-grid info-grid",
      div(
        class = "blue-panel",
        h5("Contexto institucional"),
        p("Este monitor agrega o Laboratório LAMAPP e o Núcleo NuPeC para colocar ciência de dados aplicada e pesquisa operacional a serviço da segurança pública no Amazonas."),
        p("UFAM e ICET dão musculatura acadêmica e extensão, ampliando a interlocução com políticas públicas e órgãos governamentais."),
        p("A governança do pipeline repousa em transparência, indicadores reprodutíveis e escalabilidade para acompanhar dinâmicas territoriais críticas.")
      ),
      div(
        class = "blue-panel",
        h5("Abordagem metodológica (v1.3.0)"),
        p("1. Coleta & Padronização: scraping multiportal assíncrono (A Crítica, D24AM, Em Tempo e G1 Amazonas) com extração segura de datas ISO-8601, leitura tolerante a tipos e deduplicação configurável por janela temporal."),
        p("2. Classificação & Governança HITL: regras heurísticas refinadas e modelos NLP, combinados com persistência automática de validações manuais (validacoes_manuais_aplicadas.csv) para preservar auditorias humanas a cada reprocessamento."),
        p("3. Análise Quanti-Quali & Storytelling: indicadores de tendência (média móvel, deltas e letalidade) integrados à mineração textual qualitativa (bigramas, TF-IDF por portal/categoria, enquadramento temático Meio × Espaço × Mídia e concordância KWIC).")
      )
    ),
    bslib::card(
      class = "mt-3",
      bslib::card_header(tags$span(icon("quote-right"), " Como Citar este Observatório (ABNT & BibTeX)")),
      bslib::card_body(
        fluidRow(
          column(
            width = 6,
            tags$strong("ABNT:"),
            tags$pre(
              id = "cite_abnt_shiny",
              class = "p-2 bg-light border rounded small mt-1",
              style = "white-space: pre-wrap;",
              "RODRIGUES, Hidelbrando Ferreira; NUPEC; LAMAPP. Monitor de Crimes Violentos — Amazonas (v1.8.1). Itacoatiara: Universidade Federal do Amazonas (UFAM/ICET), 2026. Disponível em: https://professorhidelbrando.github.io/crimes_am/."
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
              "@misc{rodrigues2026crimesam,\n  author = {Rodrigues, Hidelbrando Ferreira and NuPeC and LAMAPP},\n  title  = {Monitor de Crimes Violentos -- Amazonas (v1.8.1)},\n  year   = {2026},\n  publisher = {UFAM / ICET},\n  url    = {https://professorhidelbrando.github.io/crimes_am/}\n}"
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

  bslib::nav_panel(
    title = "Monitor Dinâmico",
    icon = icon("chart-line"),
    mod_dashboard_ui("dashboard")
  ),

  bslib::nav_panel(
    title = "Evolução Anual",
    icon = icon("calendar-alt"),
    mod_evolucao_anual_ui("evolucao_anual")
  ),

  bslib::nav_panel(
    title = "Análise Textual",
    icon = icon("align-left"),
    mod_analise_textual_ui("textual")
  ),

  bslib::nav_panel(
    title = "Relatórios & Auditoria",
    icon = icon("file-alt"),
    mod_relatorios_ui("relatorios")
  ),

  bslib::nav_menu(
    title = "Operação",
    icon = icon("tools"),
    bslib::nav_panel(
      title = "Controle da Coleta",
      icon = icon("database"),
      mod_controle_coleta_ui("coleta")
    )
  ),

  bslib::nav_menu(
    title = "Projeto",
    icon = icon("book-open"),
    bslib::nav_panel(
      title = "Artigo em elaboração",
      icon = icon("file-alt"),
      bslib::card(
        bslib::card_body(uiOutput("artigo_ui"))
      )
    ),
    bslib::nav_panel(
      title = "Equipe e Parcerias",
      icon = icon("users"),
      mod_equipes_e_parcerias_ui("equipes")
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
