############################################################
# validacao_overrides.R
# Persistencia e reaplicacao de validacoes manuais no pipeline
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
})

ARQUIVO_VALIDACOES_MANUAIS <- "validacoes_manuais_aplicadas.csv"

caminho_validacoes_manuais <- function(dir_processed = file.path("data", "processed")) {
  file.path(dir_processed, ARQUIVO_VALIDACOES_MANUAIS)
}

#' Salvar ou atualizar registro persistente de validacoes manuais
#'
#' @param df_validacoes Data frame com colunas url, titulo e correcoes
#' @param dir_processed Diretorio de dados processados
#' @return Caminho do arquivo salvo (invisivel)
salvar_validacoes_manuais <- function(df_validacoes, dir_processed = file.path("data", "processed")) {
  if (is.null(df_validacoes) || !is.data.frame(df_validacoes) || nrow(df_validacoes) == 0) {
    return(invisible(NULL))
  }

  if (!all(c("url", "titulo") %in% names(df_validacoes))) {
    stop("df_validacoes precisa conter as colunas 'url' e 'titulo'.")
  }

  if (!dir.exists(dir_processed)) {
    dir.create(dir_processed, recursive = TRUE, showWarnings = FALSE)
  }

  novos <- tibble(
    url = as.character(df_validacoes$url),
    titulo = as.character(df_validacoes$titulo),
    categoria_corrigida = if ("categoria_corrigida" %in% names(df_validacoes)) as.character(df_validacoes$categoria_corrigida) else NA_character_,
    tipo_corrigido = if ("tipo_corrigido" %in% names(df_validacoes)) as.character(df_validacoes$tipo_corrigido) else NA_character_,
    gravidade_corrigida = if ("gravidade_corrigida" %in% names(df_validacoes)) as.character(df_validacoes$gravidade_corrigida) else NA_character_,
    fonte_classificacao = if ("fonte_classificacao" %in% names(df_validacoes)) as.character(df_validacoes$fonte_classificacao) else "manual",
    validado_em = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  ) %>%
    mutate(
      categoria_corrigida = ifelse(is.na(categoria_corrigida) | !nzchar(trimws(categoria_corrigida)), NA_character_, trimws(categoria_corrigida)),
      tipo_corrigido = ifelse(is.na(tipo_corrigido) | !nzchar(trimws(tipo_corrigido)), NA_character_, trimws(tipo_corrigido)),
      gravidade_corrigida = ifelse(is.na(gravidade_corrigida) | !nzchar(trimws(gravidade_corrigida)), NA_character_, trimws(gravidade_corrigida)),
      fonte_classificacao = ifelse(is.na(fonte_classificacao) | !nzchar(trimws(fonte_classificacao)), "manual", trimws(fonte_classificacao))
    ) %>%
    filter(!is.na(url), !is.na(titulo))

  arq <- caminho_validacoes_manuais(dir_processed)
  if (file.exists(arq)) {
    antigos <- readr::read_csv(
      arq,
      col_types = readr::cols(.default = readr::col_character()),
      show_col_types = FALSE
    )
    combinado <- bind_rows(novos, antigos) %>%
      distinct(url, titulo, .keep_all = TRUE)
  } else {
    combinado <- novos %>%
      distinct(url, titulo, .keep_all = TRUE)
  }

  readr::write_csv(combinado, arq)
  invisible(arq)
}

#' Reaplicar validacoes manuais salvas sobre uma base classificada
#'
#' @param df Data frame classificado (com url, titulo, categoria, tipo_principal, gravidade)
#' @param dir_processed Diretorio de dados processados
#' @return Data frame com validacoes manuais reaplicadas
aplicar_validacoes_salvas <- function(df, dir_processed = file.path("data", "processed")) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(df)
  }

  if (!"fonte_classificacao" %in% names(df)) {
    df$fonte_classificacao <- "automatico"
  }

  arq <- caminho_validacoes_manuais(dir_processed)
  if (!file.exists(arq) || !all(c("url", "titulo") %in% names(df))) {
    return(df)
  }

  overrides <- tryCatch(
    readr::read_csv(
      arq,
      col_types = readr::cols(.default = readr::col_character()),
      show_col_types = FALSE
    ),
    error = function(e) {
      warning("Falha ao ler validacoes manuais salvas: ", e$message)
      NULL
    }
  )

  if (is.null(overrides) || nrow(overrides) == 0 || !all(c("url", "titulo") %in% names(overrides))) {
    return(df)
  }

  overrides <- overrides %>%
    distinct(url, titulo, .keep_all = TRUE) %>%
    transmute(
      url = as.character(url),
      titulo = as.character(titulo),
      .cat_ov = if ("categoria_corrigida" %in% names(.)) categoria_corrigida else NA_character_,
      .tipo_ov = if ("tipo_corrigido" %in% names(.)) tipo_corrigido else NA_character_,
      .grav_ov = if ("gravidade_corrigida" %in% names(.)) gravidade_corrigida else NA_character_,
      .fonte_ov = if ("fonte_classificacao" %in% names(.)) fonte_classificacao else "manual"
    )

  df_out <- df %>%
    left_join(overrides, by = c("url", "titulo")) %>%
    mutate(
      .tem_override = !is.na(.cat_ov) | !is.na(.tipo_ov) | !is.na(.grav_ov),
      categoria = dplyr::coalesce(.cat_ov, categoria),
      tipo_principal = dplyr::coalesce(.tipo_ov, tipo_principal),
      gravidade = dplyr::coalesce(.grav_ov, gravidade),
      fonte_classificacao = ifelse(.tem_override, dplyr::coalesce(.fonte_ov, "manual"), fonte_classificacao),
      crime_violento = if ("crime_violento" %in% names(.)) {
        ifelse(.tem_override, categoria != "Outros", crime_violento)
      } else {
        categoria != "Outros"
      }
    ) %>%
    select(-.cat_ov, -.tipo_ov, -.grav_ov, -.fonte_ov, -.tem_override)

  df_out
}
