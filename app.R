############################################################
# APP SHINY - Monitor de Crimes Violentos (Amazonas)
# Versao 0.0.9 - Arquitetura modular  
############################################################
library(shiny)
source("global.R")
source("R/mod_dashboard.R")
source("R/mod_relatorios.R") 
source("R/mod_controle_coleta.R")
source("R/mod_equipes_e_parcerias.R")

ui <- fluidPage(
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#667eea",
    secondary = "#764ba2"
  ),

  tags$head(
    tags$link(rel = "stylesheet", href = "style.css")
  ),

  navbarPage(
    title = span(icon("shield-alt"), "Monitor de Crimes Violentos - AM"),
    id = "tabs_main",

    tabPanel(
      title = tagList(icon("info-circle"), "Apresentação"),
      fluidRow(
        column(
          width = 12,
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
            div(
              class = "subtitulo-projeto",
              "NUPEC / LAMAPP"
            ),
            div(
              class = "subtitulo-meta",
              textOutput("ultima_atualizacao", inline = TRUE)
            )
          )
        )
      ),
      fluidRow(
        column(
          width = 12,
          div(
            class = "card-panel",
            uiOutput("apresentacao_md")
          )
        )
      ),
      fluidRow(
        column(
          width = 12,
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
              h5("Abordagem metodológica"),
              p("Coletamos portais policiais autorizados com scraping automatizado, aplicamos filtros heurísticos e testamos modelos de classificação para destacar padrões relevantes."),
              p("Auditorias de qualidade e validações humanas fecham o ciclo, enquanto logs e metadados alimentam o artigo em elaboração e os relatórios de escuta."),
              p("Esse arranjo reforça a reprodutibilidade, aproxima pesquisa e extensão e sustenta a base empírica para a tomada de decisão pública.")
            )
          )
        )
      )
    ),

    tabPanel(
      title = tagList(icon("tachometer-alt"), "Monitor Dinâmico"),
      mod_dashboard_ui("dashboard")
    ),

    tabPanel(
      title = tagList(icon("file-alt"), "Relatórios & Auditoria"),
      mod_relatorios_ui("relatorios")
    ),

    tabPanel(
      title = tagList(icon("tools"), "Controle da Coleta"),
      mod_controle_coleta_ui("coleta")
    ),

    tabPanel(
      title = tagList(icon("file-alt"), "Artigo em elaboração"),
      fluidRow(
        column(
          width = 12,
          div(
            class = "card-panel",
            uiOutput("artigo_ui")
          )
        )
      )
    ),

    tabPanel(
      title = tagList(icon("users"), "Equipe e Parcerias"),
      mod_equipes_e_parcerias_ui("equipes")
    )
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
      return(paste0("Ultima atualizacao dos dados: ", format(mtime, "%d/%m/%Y %H:%M")))
    }
    "Base de dados ainda nao carregada"
  })

  output$apresentacao_md <- renderUI({
    carregar_apresentacao()
  })

  output$artigo_ui <- renderUI({
    rmd <- "ArtigoWebSrapingSegurancapublica.Rmd"

    if (!file.exists(rmd)) {
      return(HTML("<p><strong>Artigo indisponivel:</strong> arquivo ArtigoWebSrapingSegurancapublica.Rmd nao encontrado.</p>"))
    }

    render_artigo_fallback_md <- function(rmd_path) {
      linhas <- tryCatch(
        readLines(rmd_path, warn = FALSE, encoding = "UTF-8"),
        error = function(e) character()
      )
      if (length(linhas) == 0) {
        return(HTML("<p><strong>Artigo indisponivel:</strong> falha ao ler o arquivo .Rmd.</p>"))
      }

      # Remove YAML header
      if (trimws(linhas[1]) == "---") {
        pos <- which(trimws(linhas[-1]) == "---")[1]
        if (!is.na(pos)) {
          linhas <- linhas[-seq_len(pos + 1)]
        }
      }

      # Remove knitr chunks (```{r ...} ... ```)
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
        return(HTML("<p><strong>Artigo indisponivel:</strong> falha ao gerar versao Markdown.</p>"))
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
  mod_relatorios_server("relatorios", dados_est)
  mod_controle_coleta_server("coleta", dados_enr, dados_est)
  mod_equipes_e_parcerias_server("equipes")
}

shinyApp(ui, server)
