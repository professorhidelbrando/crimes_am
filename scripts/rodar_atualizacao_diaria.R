############################################################
# rodar_atualizacao_diaria.R
# Pipeline incremental diario (GitHub Actions ou execucao local)
# 1. Coleta paralela por checkpoint (data_inicio = "auto")
# 2. Padronizacao + classificacao vetorizada + territorio + dedup cross-portal
# 3. Regeneracao do portal estatico docs/index.html
############################################################

options(stringsAsFactors = FALSE)

message("=== [1/3] Coleta incremental paralela por checkpoint ===")
source("scripts/01_scraping.R")
df_coleta <- tryCatch(
  rodar_scraping(data_inicio = "auto", data_fim = Sys.Date()),
  error = function(e) {
    warning("Falha parcial na coleta incremental: ", conditionMessage(e))
    tibble::tibble()
  }
)
message(sprintf("Registros obtidos nesta coleta: %d", nrow(df_coleta)))

message("=== [2/3] Parse, classificacao, territorio e deduplicacao cross-portal ===")
source("scripts/02_parse.R")
source("scripts/03_cleaning.R")
df_parsed <- parse_raw_files()
df_final  <- clean_and_enrich_data(df_parsed)
message(sprintf("Base consolidada: %d registros | %d crimes violentos | %d eventos unicos estimados",
                nrow(df_final),
                sum(df_final$crime_violento, na.rm = TRUE),
                sum(!df_final$possivel_duplicata_cross_portal, na.rm = TRUE)))

message("=== [3/3] Regenerando portal estatico docs/index.html ===")
source("scripts/gerar_site_html.R")
message("=== Atualizacao diaria concluida com sucesso ===")
