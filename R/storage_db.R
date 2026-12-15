############################################################
# storage_db.R
# Camada de persistencia SQLite com fallback transparente CSV
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
})

sqlite_disponivel <- function() {
  requireNamespace("DBI", quietly = TRUE) &&
    requireNamespace("RSQLite", quietly = TRUE)
}

usar_sqlite_habilitado <- function() {
  val <- tolower(Sys.getenv("CRIMES_AM_USE_SQLITE", unset = "true"))
  val %in% c("1", "true", "t", "yes", "y")
}

caminho_db_sqlite <- function(dir_processed = file.path("data", "processed")) {
  file.path(dir_processed, "crimes_am.sqlite")
}

#' Salva a base classificada em CSV e, se DBI+RSQLite estiverem disponiveis,
#' sincroniza tambem no banco SQLite com indices otimizados.
salvar_base_classificada <- function(df, dir_processed = file.path("data", "processed")) {
  if (!dir.exists(dir_processed)) {
    dir.create(dir_processed, recursive = TRUE, showWarnings = FALSE)
  }

  arq_csv <- file.path(dir_processed, "crimes_classificados.csv")
  readr::write_csv(df, arq_csv)

  if (sqlite_disponivel() && usar_sqlite_habilitado()) {
    db_path <- caminho_db_sqlite(dir_processed)
    tryCatch({
      con <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      df_db <- df
      if ("data_publicacao" %in% names(df_db)) {
        df_db$data_publicacao <- as.character(df_db$data_publicacao)
      }

      DBI::dbWriteTable(con, "crimes_classificados", df_db, overwrite = TRUE)
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_crimes_portal_data ON crimes_classificados (portal, data_publicacao)")
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_crimes_url ON crimes_classificados (url)")
      message("Base sincronizada em SQLite: ", db_path)
    }, error = function(e) {
      warning("Falha ao sincronizar SQLite (mantido CSV): ", e$message)
    })
  }

  invisible(arq_csv)
}

#' Carrega a base classificada (prefere SQLite quando disponivel e atualizado,
#' com fallback automatico para crimes_classificados.csv).
carregar_base_classificada <- function(dir_processed = file.path("data", "processed")) {
  db_path <- caminho_db_sqlite(dir_processed)
  csv_path <- file.path(dir_processed, "crimes_classificados.csv")

  if (sqlite_disponivel() && usar_sqlite_habilitado() && file.exists(db_path)) {
    db_mais_recente <- !file.exists(csv_path) ||
      isTRUE(file.info(db_path)$mtime >= file.info(csv_path)$mtime)

    if (db_mais_recente) {
      df_db <- tryCatch({
        con <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        if (!DBI::dbExistsTable(con, "crimes_classificados")) return(NULL)
        out <- DBI::dbReadTable(con, "crimes_classificados")
        if ("data_publicacao" %in% names(out)) {
          out$data_publicacao <- as.Date(out$data_publicacao)
        }
        if ("crime_violento" %in% names(out)) {
          out$crime_violento <- as.logical(out$crime_violento)
        }
        tibble::as_tibble(out)
      }, error = function(e) {
        warning("Falha ao ler SQLite, usando fallback CSV: ", e$message)
        NULL
      })

      if (!is.null(df_db)) return(df_db)
    }
  }

  if (!file.exists(csv_path)) return(NULL)
  readr::read_csv(csv_path, show_col_types = FALSE) %>%
    mutate(data_publicacao = as.Date(data_publicacao))
}
