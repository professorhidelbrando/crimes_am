############################################################
# rodar_atualizacao_diaria.R
# Pipeline incremental diario (GitHub Actions ou execucao local)
# 1. Coleta paralela por checkpoint (data_inicio = "auto")
# 2. Mescla segura com base historica (preserva historico mesmo sem data/raw/)
# 3. Classificacao vetorizada + territorio + dedup cross-portal
# 4. Regeneracao do portal estatico docs/index.html
############################################################

options(stringsAsFactors = FALSE)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
})

message("=== [1/3] Coleta incremental paralela por checkpoint ===")
source("scripts/01_scraping.R")
df_coleta <- tryCatch(
  rodar_scraping(data_inicio = "auto", data_fim = Sys.Date()),
  error = function(e) {
    warning("Falha parcial na coleta incremental: ", conditionMessage(e))
    tibble()
  }
)
message(sprintf("Registros obtidos nesta coleta: %d", nrow(df_coleta)))

message("=== [2/3] Mescla com historico, classificacao, territorio e dedup cross-portal ===")
source("scripts/02_parse.R")
source("scripts/03_cleaning.R")

cols_base <- c("portal", "data_publicacao", "data_publicacao_faltante", "data_coleta", "titulo", "url")
arq_hist <- file.path("data", "processed", "crimes_classificados.csv")

df_hist <- if (file.exists(arq_hist)) {
  readr::read_csv(arq_hist, col_select = dplyr::any_of(cols_base), show_col_types = FALSE) %>%
    mutate(
      data_publicacao = as.character(data_publicacao),
      data_coleta     = if ("data_coleta" %in% names(.)) as.character(data_coleta) else format(Sys.Date(), "%Y-%m-%d"),
      data_publicacao_faltante = if ("data_publicacao_faltante" %in% names(.)) as.logical(data_publicacao_faltante) else is.na(data_publicacao)
    )
} else {
  tibble()
}

df_novos <- tryCatch(
  parse_raw_files(),
  error = function(e) {
    message("Sem novos arquivos em data/raw/: ", conditionMessage(e))
    tibble()
  }
)

if (nrow(df_novos) > 0) {
  df_novos <- df_novos %>%
    select(dplyr::any_of(cols_base)) %>%
    mutate(
      data_publicacao = as.character(data_publicacao),
      data_coleta     = if ("data_coleta" %in% names(.)) as.character(data_coleta) else format(Sys.Date(), "%Y-%m-%d"),
      data_publicacao_faltante = if ("data_publicacao_faltante" %in% names(.)) as.logical(data_publicacao_faltante) else is.na(data_publicacao)
    )
}

df_merged <- bind_rows(df_novos, df_hist) %>%
  filter(!is.na(url), nzchar(trimws(url)), !is.na(titulo), nzchar(trimws(titulo))) %>%
  distinct(url, .keep_all = TRUE)

if (nrow(df_merged) == 0) {
  stop("Nenhum registro disponivel apos mescla historica + coleta.")
}

df_final <- clean_and_enrich_data(df_merged)
message(sprintf("Base consolidada: %d registros | %d crimes violentos | %d eventos unicos estimados",
                nrow(df_final),
                sum(df_final$crime_violento, na.rm = TRUE),
                sum(!df_final$possivel_duplicata_cross_portal, na.rm = TRUE)))

message("=== [3/3] Regenerando portal estatico docs/index.html ===")
source("scripts/gerar_site_html.R")
message("=== Atualizacao diaria concluida com sucesso ===")
