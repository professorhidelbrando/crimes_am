############################################################
# global.R
# Configuracoes globais e funcoes auxiliares do app Shiny
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(ggplot2)
  library(DT)
  library(readr)
  library(lubridate)
  library(stringr)
  library(fs)
  library(plotly)
  library(reactable)
})

try(Sys.setlocale("LC_CTYPE", "pt_BR.UTF-8"), silent = TRUE)
options(stringsAsFactors = FALSE)

############################################################
# Caminhos
############################################################

if (file.exists("R/paths.R")) source("R/paths.R")
if (exists("crimes_am_set_paths")) crimes_am_set_paths()
if (file.exists("R/classification_utils.R")) source("R/classification_utils.R")
if (file.exists("R/storage_db.R")) source("R/storage_db.R")
if (file.exists("R/auditoria_dados.R")) source("R/auditoria_dados.R")
if (file.exists("R/analise_anual.R")) source("R/analise_anual.R")

DIR_PIPELINE  <- "scripts"
DIR_PROCESSED <- if (exists("DIR_PROCESSED")) DIR_PROCESSED else file.path("data", "processed")
DIR_OUTPUTS   <- if (exists("DIR_OUTPUTS")) DIR_OUTPUTS else "outputs"

############################################################
# Controle de acesso ao botao "Nova Coleta"
############################################################

pipeline_keys_env <- Sys.getenv("CRIMES_AM_PIPELINE_KEYS", "")
ADMIN_PIPELINE_KEYS <- if (nzchar(pipeline_keys_env)) {
  trimws(unlist(strsplit(pipeline_keys_env, ",")))
} else {
  character()
}
PIPELINE_AUTH_ENABLED <- length(ADMIN_PIPELINE_KEYS) > 0

############################################################
# Helpers de caminho e carregamento
############################################################

localizar_arquivo <- function(pasta, nome) {
  pastas <- unique(na.omit(as.character(pasta)))
  pastas <- c(pastas, file.path("data", "processed"), "outputs")
  for (p in unique(pastas)) {
    caminho <- file.path(p, nome)
    if (file.exists(caminho)) return(caminho)
  }
  if (file.exists(nome)) return(nome)
  NULL
}

# Reutiliza heuristicas centrais de R/classification_utils.R quando disponiveis
extrair_genero_app <- function(texto) {
  if (exists("extrair_genero", mode = "function")) {
    return(extrair_genero(texto))
  }
  if (is.na(texto)) return("indefinido")
  texto <- tolower(texto)
  if (str_detect(texto, "\\b(mulher|esposa|namorada|menina|senhora|mae|filha)\\b")) return("feminino")
  if (str_detect(texto, "\\b(homem|marido|namorado|rapaz|menino|senhor|pai|filho)\\b")) return("masculino")
  "indefinido"
}

classificar_faixa_app <- function(texto) {
  if (exists("extrair_idade", mode = "function") && exists("classificar_faixa_etaria", mode = "function")) {
    return(classificar_faixa_etaria(extrair_idade(texto)))
  }
  if (is.na(texto)) return("idade não informada")
  match <- str_extract(texto, "\\b\\d{1,2}(?=\\s?anos)\\b")
  if (is.na(match)) return("idade não informada")
  idade <- as.integer(match)
  if (idade <= 11) return("0-11 (criança)")
  if (idade <= 17) return("12-17 (adolescente)")
  if (idade <= 29) return("18-29 (jovem)")
  if (idade <= 59) return("30-59 (adulto)")
  "60+ (idoso)"
}

carregar_principal <- function() {
  arquivo <- localizar_arquivo(DIR_PROCESSED, "crimes_classificados.csv")
  if (is.null(arquivo)) return(NULL)

  tryCatch({
    df <- if (exists("carregar_base_classificada", mode = "function")) {
      carregar_base_classificada(dirname(arquivo))
    } else {
      read_csv(arquivo, show_col_types = FALSE) %>%
        mutate(data_publicacao = as.Date(data_publicacao))
    }
    if (is.null(df)) return(NULL)

    if (!"tipo_principal" %in% names(df)) df$tipo_principal <- "Outros"
    if (!"gravidade" %in% names(df)) df$gravidade <- "indefinida"
    if (!"crime_violento" %in% names(df)) df$crime_violento <- FALSE
    if (!"categoria" %in% names(df)) df$categoria <- "Geral"

    if (!"genero_vitima" %in% names(df)) df$genero_vitima <- vapply(df$titulo, extrair_genero_app, character(1))
    if (!"faixa_etaria" %in% names(df))  df$faixa_etaria  <- vapply(df$titulo, classificar_faixa_app, character(1))

    df$data_pub <- df$data_publicacao
    df
  }, error = function(e) {
    warning("Falha ao carregar crimes_classificados.csv: ", e$message)
    NULL
  })
}

carregar_estaticos <- function() {
  lista <- list()
  f_anom <- localizar_arquivo(DIR_OUTPUTS, "04_anomalias_classificacao.csv")
  if (!is.null(f_anom)) lista$anomalias <- read_csv(f_anom, show_col_types = FALSE)

  f_ind <- localizar_arquivo(DIR_OUTPUTS, "04_indice_letal_mensal.csv")
  if (!is.null(f_ind)) lista$mensal <- read_csv(f_ind, show_col_types = FALSE)

  f_res <- localizar_arquivo(DIR_OUTPUTS, "04_resumo_geral.csv")
  if (!is.null(f_res)) lista$resumo <- read_csv(f_res, show_col_types = FALSE)

  lista
}

carregar_apresentacao <- function() {
  arquivo <- "APRESENTACAO.md"
  if (!file.exists(arquivo)) {
    return(HTML("<p>Arquivo de apresentacao nao encontrado.</p>"))
  }

  tryCatch({
    if (requireNamespace("markdown", quietly = TRUE)) {
      return(shiny::includeMarkdown(arquivo))
    }
    if (requireNamespace("commonmark", quietly = TRUE)) {
      txt <- paste(readLines(arquivo, encoding = "UTF-8", warn = FALSE), collapse = "\n")
      return(HTML(commonmark::markdown_html(txt)))
    }
    txt <- paste(readLines(arquivo, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    tags$pre(txt)
  }, error = function(e) {
    tags$p(sprintf("Erro ao carregar apresentacao: %s", e$message))
  })
}
