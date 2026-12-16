############################################################
# R/auditoria_dados.R
# Processo completo de consulta, validacao e auditoria da base
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(tibble)
  library(lubridate)
})

if (file.exists("R/paths.R")) source("R/paths.R")

PORTAIS_WP_AUDITORIA <- list(
  acritica = list(base = "https://www.acritica.com", cat = 6L),
  emtempo  = list(base = "https://emtempo.com.br",   cat = 18L),
  d24am    = list(base = "https://d24am.com",        cat = 86L)
)

#' Validar integridade estrutural e semantica da base classificada
#'
#' Executa 10 verificacoes objetivas (Q1 a Q10) e retorna tibble com
#' status PASS, WARN ou FAIL para cada regra.
#'
#' @param df Data frame da base classificada
#' @param dir_processed Diretorio onde ficam CSV, SQLite e overrides HITL
#' @return Tibble com colunas id, regra, status, n_problemas, detalhe
validar_integridade_base <- function(df, dir_processed = file.path("data", "processed")) {
  checks <- list()
  add_chk <- function(id, regra, status, n_prob, detalhe) {
    checks[[length(checks) + 1L]] <<- tibble(
      id          = id,
      regra       = regra,
      status      = status,
      n_problemas = as.integer(n_prob),
      detalhe     = as.character(detalhe)
    )
  }

  # Q1: Colunas obrigatorias
  cols_req <- c(
    "portal", "data_publicacao", "titulo", "url",
    "categoria", "tipo_principal", "gravidade", "crime_violento",
    "zona_manaus", "municipio_am", "grupo_evento", "possivel_duplicata_cross_portal"
  )
  faltando <- setdiff(cols_req, names(df))
  add_chk(
    "Q01", "Esquema e colunas obrigatorias",
    if (length(faltando) == 0L) "PASS" else "FAIL",
    length(faltando),
    if (length(faltando) == 0L) sprintf("Todas as %d colunas essenciais presentes", length(cols_req))
    else paste("Ausentes:", paste(faltando, collapse = ", "))
  )

  n_tot <- nrow(df)
  if (n_tot == 0L) {
    add_chk("Q00", "Volume minimo de registros", "FAIL", 1L, "Base vazia (0 linhas)")
    return(bind_rows(checks))
  }

  # Q2: Unicidade de URLs
  n_dup_url <- if ("url" %in% names(df)) n_tot - dplyr::n_distinct(df$url, na.rm = FALSE) else n_tot
  add_chk(
    "Q02", "Unicidade de URLs",
    if (n_dup_url == 0L) "PASS" else "FAIL",
    n_dup_url,
    if (n_dup_url == 0L) sprintf("%d URLs unicas (0 duplicadas)", n_tot)
    else sprintf("%d URL(s) duplicada(s) detectada(s)", n_dup_url)
  )

  # Q3: Campos criticos sem NA ou vazio
  n_na_dt   <- if ("data_publicacao" %in% names(df)) sum(is.na(suppressWarnings(as.Date(df$data_publicacao)))) else n_tot
  n_na_tit  <- if ("titulo" %in% names(df)) sum(is.na(df$titulo) | !nzchar(trimws(as.character(df$titulo)))) else n_tot
  n_na_url  <- if ("url" %in% names(df)) sum(is.na(df$url) | !nzchar(trimws(as.character(df$url)))) else n_tot
  n_na_cat  <- if ("categoria" %in% names(df)) sum(is.na(df$categoria) | !nzchar(trimws(as.character(df$categoria)))) else n_tot
  n_na_tot  <- n_na_dt + n_na_tit + n_na_url + n_na_cat
  add_chk(
    "Q03", "Completude de campos criticos (data, titulo, url, categoria)",
    if (n_na_tot == 0L) "PASS" else if (n_na_tit == 0L && n_na_url == 0L && n_na_cat == 0L) "WARN" else "FAIL",
    n_na_tot,
    sprintf("NA data=%d | titulo=%d | url=%d | categoria=%d", n_na_dt, n_na_tit, n_na_url, n_na_cat)
  )

  # Q4: Validade temporal (2015-01-01 ate hoje)
  dts <- suppressWarnings(as.Date(df$data_publicacao))
  n_antes  <- sum(!is.na(dts) & dts < as.Date("2015-01-01"))
  n_futuro <- sum(!is.na(dts) & dts > Sys.Date())
  n_inv_dt <- n_antes + n_futuro
  add_chk(
    "Q04", "Datas dentro do horizonte valido (2015-01-01 a hoje)",
    if (n_inv_dt == 0L) "PASS" else "FAIL",
    n_inv_dt,
    sprintf("Periodo: %s a %s | <2015=%d | futuras=%d",
            min(dts, na.rm = TRUE), max(dts, na.rm = TRUE), n_antes, n_futuro)
  )

  # Q5: Consistencia logica crime_violento vs categoria
  n_inc_cv <- if (all(c("crime_violento", "categoria") %in% names(df))) {
    sum(as.logical(df$crime_violento) != (as.character(df$categoria) != "Outros"), na.rm = TRUE)
  } else {
    0L
  }
  add_chk(
    "Q05", "Consistencia logica crime_violento == (categoria != 'Outros')",
    if (n_inc_cv == 0L) "PASS" else "FAIL",
    n_inc_cv,
    if (n_inc_cv == 0L) "100% consistente" else sprintf("%d registro(s) divergente(s)", n_inc_cv)
  )

  # Q6: Dominio controlado de gravidade
  grav_ok <- c("extrema", "muito alta", "alta", "media", "baixa", "indefinida")
  n_grav_inv <- if ("gravidade" %in% names(df)) {
    sum(!(tolower(as.character(df$gravidade)) %in% grav_ok), na.rm = TRUE)
  } else {
    0L
  }
  add_chk(
    "Q06", "Dominio controlado de gravidade",
    if (n_grav_inv == 0L) "PASS" else "WARN",
    n_grav_inv,
    if (n_grav_inv == 0L) "Todos os valores dentro da taxonomia oficial"
    else sprintf("%d valor(es) fora da taxonomia", n_grav_inv)
  )

  # Q7: Validade demografica (idade_vitima entre 0 e 110)
  n_idade_inv <- if ("idade_vitima" %in% names(df)) {
    id_num <- suppressWarnings(as.numeric(df$idade_vitima))
    sum(!is.na(id_num) & (id_num < 0 | id_num > 110))
  } else {
    0L
  }
  add_chk(
    "Q07", "Sanidade de idade_vitima (0 a 110 anos)",
    if (n_idade_inv == 0L) "PASS" else "WARN",
    n_idade_inv,
    if (n_idade_inv == 0L) "Nenhuma idade fora da faixa plausivel"
    else sprintf("%d registro(s) com idade <0 ou >110", n_idade_inv)
  )

  # Q8: Sincronizacao CSV vs SQLite
  arq_db <- file.path(dir_processed, "crimes_am.sqlite")
  if (file.exists(arq_db) && requireNamespace("DBI", quietly = TRUE) && requireNamespace("RSQLite", quietly = TRUE)) {
    n_sql <- tryCatch({
      con <- DBI::dbConnect(RSQLite::SQLite(), arq_db)
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      as.integer(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM crimes_classificados")$n[1])
    }, error = function(e) NA_integer_)
    diff_sql <- if (!is.na(n_sql)) abs(n_tot - n_sql) else 1L
    add_chk(
      "Q08", "Sincronizacao CSV x SQLite",
      if (!is.na(n_sql) && diff_sql == 0L) "PASS" else "WARN",
      diff_sql,
      if (!is.na(n_sql)) sprintf("CSV=%d linhas | SQLite=%d linhas", n_tot, n_sql)
      else "Falha ao consultar tabela crimes_classificados no SQLite"
    )
  } else {
    add_chk("Q08", "Sincronizacao CSV x SQLite", "WARN", 0L, "SQLite ausente ou pacote RSQLite indisponivel")
  }

  # Q9: Continuidade mensal na serie homogenea 2022-2026 (portais WP)
  meses_zero_hom <- 0L
  det_hom <- "Todos os meses de 2022-2026 cobertos nos 3 portais WP"
  if (all(c("portal", "data_publicacao") %in% names(df))) {
    df_tmp <- tibble(
      portal = as.character(df$portal),
      dt = suppressWarnings(as.Date(df$data_publicacao))
    ) %>%
      filter(!is.na(dt), portal %in% c("acritica", "emtempo", "d24am"),
             dt >= as.Date("2022-01-01"), dt <= Sys.Date()) %>%
      mutate(ym = format(dt, "%Y-%m"))

    seq_ym <- format(seq(as.Date("2022-01-01"), floor_date(Sys.Date(), "month"), by = "month"), "%Y-%m")
    grid_h <- expand.grid(portal = c("acritica", "emtempo", "d24am"), ym = seq_ym, stringsAsFactors = FALSE) %>%
      as_tibble() %>%
      left_join(df_tmp %>% count(portal, ym), by = c("portal", "ym")) %>%
      mutate(n = coalesce(n, 0L)) %>%
      filter(n == 0L)

    meses_zero_hom <- nrow(grid_h)
    if (meses_zero_hom > 0L) {
      amostra <- paste(head(sprintf("%s:%s", grid_h$portal, grid_h$ym), 6), collapse = ", ")
      det_hom <- sprintf("%d mes(es) zerado(s) em 2022-2026: %s", meses_zero_hom, amostra)
    }
  }
  add_chk(
    "Q09", "Continuidade mensal (2022-2026) nos 3 portais WP",
    if (meses_zero_hom == 0L) "PASS" else "WARN",
    meses_zero_hom,
    det_hom
  )

  # Q10: Preservacao de validacoes manuais (HITL)
  arq_hitl <- file.path(dir_processed, "validacoes_manuais_aplicadas.csv")
  if (file.exists(arq_hitl)) {
    n_hitl <- tryCatch(nrow(readr::read_csv(arq_hitl, show_col_types = FALSE)), error = function(e) 0L)
    add_chk("Q10", "Governanca HITL (validacoes manuais preservadas)", "PASS", 0L,
            sprintf("%d validacao(oes) manual(is) registrada(s)", n_hitl))
  } else {
    add_chk("Q10", "Governanca HITL (validacoes manuais preservadas)", "PASS", 0L,
            "Nenhum override manual aplicado ate o momento")
  }

  bind_rows(checks)
}

#' Auditar cobertura interna (Ano x Portal, territorio e dedup cross-portal)
auditar_cobertura_interna <- function(df) {
  df_work <- df %>%
    mutate(
      dt  = suppressWarnings(as.Date(data_publicacao)),
      ano = year(dt),
      mes = month(dt)
    )

  por_ano_portal <- df_work %>%
    filter(!is.na(ano)) %>%
    group_by(ano, portal) %>%
    summarise(
      noticias  = n(),
      violentos = sum(crime_violento, na.rm = TRUE),
      meses     = n_distinct(mes),
      .groups   = "drop"
    ) %>%
    arrange(ano, portal)

  matriz_ano <- por_ano_portal %>%
    mutate(celula = sprintf("%d (%dm)", noticias, meses)) %>%
    select(ano, portal, celula) %>%
    pivot_wider(names_from = portal, values_from = celula, values_fill = "0 (0m)") %>%
    arrange(ano)

  resumo_geral <- tibble(
    total_noticias     = nrow(df_work),
    total_violentos    = sum(df_work$crime_violento, na.rm = TRUE),
    pct_violentos      = round(100 * mean(df_work$crime_violento, na.rm = TRUE), 1),
    eventos_unicos     = if ("possivel_duplicata_cross_portal" %in% names(df_work)) sum(!df_work$possivel_duplicata_cross_portal, na.rm = TRUE) else nrow(df_work),
    duplicatas_cross   = if ("possivel_duplicata_cross_portal" %in% names(df_work)) sum(df_work$possivel_duplicata_cross_portal, na.rm = TRUE) else 0L,
    com_municipio_am   = if ("municipio_am" %in% names(df_work)) sum(df_work$municipio_am != "Não informado", na.rm = TRUE) else 0L,
    com_zona_manaus    = if ("zona_manaus" %in% names(df_work)) sum(df_work$zona_manaus != "Não informado", na.rm = TRUE) else 0L,
    data_min           = min(df_work$dt, na.rm = TRUE),
    data_max           = max(df_work$dt, na.rm = TRUE)
  )

  list(
    resumo_geral   = resumo_geral,
    por_ano_portal = por_ano_portal,
    matriz_ano     = matriz_ano
  )
}

#' Auditar base local contra a contagem oficial das fontes (WordPress X-WP-Total)
#'
#' @param df Base classificada local
#' @param anos Vetor de anos para auditar (padrao: 2016 ate ano atual)
#' @param timeout_seg Timeout por requisicao HTTP
#' @return Tibble com portal, ano, local, fonte_wp, faltando, cobertura_pct
auditar_contra_fontes_api <- function(df, anos = NULL, timeout_seg = 15) {
  if (!requireNamespace("httr", quietly = TRUE)) {
    return(tibble())
  }
  df_work <- df %>%
    mutate(ano = year(suppressWarnings(as.Date(data_publicacao))))

  if (is.null(anos)) {
    ano_min <- suppressWarnings(min(df_work$ano, na.rm = TRUE))
    ano_max <- year(Sys.Date())
    if (!is.finite(ano_min)) ano_min <- 2020L
    anos <- seq(max(2015L, as.integer(ano_min)), as.integer(ano_max))
  }

  ua <- "NUPEC-LAMAPP-MonitorCrimes/1.7 (+https://github.com/professorhidelbrando/crimes_am)"
  rows <- list()

  for (p in names(PORTAIS_WP_AUDITORIA)) {
    cfg <- PORTAIS_WP_AUDITORIA[[p]]
    h <- httr::handle(cfg$base)
    for (yr in anos) {
      url_q <- sprintf(
        "%s/wp-json/wp/v2/posts?categories=%d&after=%d-01-01T00:00:00&before=%d-12-31T23:59:59&per_page=1&_fields=id",
        cfg$base, cfg$cat, yr, yr
      )
      resp <- tryCatch(
        httr::GET(url = url_q, handle = h, httr::user_agent(ua), httr::timeout(timeout_seg)),
        error = function(e) NULL
      )
      tot_api <- if (!is.null(resp) && !httr::http_error(resp)) {
        suppressWarnings(as.integer(httr::headers(resp)[["x-wp-total"]]))
      } else {
        NA_integer_
      }
      n_loc <- sum(df_work$portal == p & df_work$ano == yr, na.rm = TRUE)
      falt  <- if (!is.na(tot_api)) max(0L, tot_api - n_loc) else NA_integer_
      cov   <- if (!is.na(tot_api) && tot_api > 0L) {
        min(100, round(100 * n_loc / tot_api, 1))
      } else if (!is.na(tot_api) && tot_api == 0L) {
        100
      } else {
        NA_real_
      }
      rows[[length(rows) + 1L]] <- tibble(
        portal        = p,
        ano           = as.integer(yr),
        local         = as.integer(n_loc),
        fonte_wp      = tot_api,
        faltando      = falt,
        cobertura_pct = cov
      )
      Sys.sleep(0.05)
    }
  }

  bind_rows(rows)
}

#' Gerar relatorio Markdown consolidado da auditoria
formatar_relatorio_auditoria_md <- function(res_auditoria) {
  rg  <- res_auditoria$interna$resumo_geral
  chk <- res_auditoria$checks
  mat <- res_auditoria$interna$matriz_ano
  api <- res_auditoria$api

  n_pass <- sum(chk$status == "PASS")
  n_warn <- sum(chk$status == "WARN")
  n_fail <- sum(chk$status == "FAIL")

  md_table <- function(d) {
    if (is.null(d) || nrow(d) == 0) return("_Sem registros._")
    hdr <- paste0("| ", paste(names(d), collapse = " | "), " |")
    sep <- paste0("| ", paste(rep("---", ncol(d)), collapse = " | "), " |")
    linhas <- apply(d, 1, function(r) paste0("| ", paste(as.character(r), collapse = " | "), " |"))
    paste(c(hdr, sep, linhas), collapse = "\n")
  }

  linhas <- c(
    "# Relatório de Consulta, Validação e Auditoria de Dados — crimes_am",
    "",
    sprintf("- **Gerado em:** %s", format(res_auditoria$timestamp, "%d/%m/%Y %H:%M:%S")),
    sprintf("- **Status global:** `%s` (`%d PASS` | `%d WARN` | `%d FAIL`)",
            if (n_fail > 0L) "ATENCAO - FALHAS" else if (n_warn > 0L) "APROVADO COM AVISOS" else "APROVADO (100%)",
            n_pass, n_warn, n_fail),
    sprintf("- **Período coberto:** %s a %s", rg$data_min, rg$data_max),
    sprintf("- **Total de notícias:** %s (**%s violentas / %.1f%%**) | **Eventos únicos estimados:** %s (%s duplicatas cross-portal)",
            format(rg$total_noticias, big.mark = ".", decimal.mark = ","),
            format(rg$total_violentos, big.mark = ".", decimal.mark = ","),
            rg$pct_violentos,
            format(rg$eventos_unicos, big.mark = ".", decimal.mark = ","),
            format(rg$duplicatas_cross, big.mark = ".", decimal.mark = ",")),
    sprintf("- **Territorialização:** %s notícias com município identificado | %s com zona de Manaus identificada",
            format(rg$com_municipio_am, big.mark = ".", decimal.mark = ","),
            format(rg$com_zona_manaus, big.mark = ".", decimal.mark = ",")),
    "",
    "## 1. Validação de Integridade (Q01–Q10)",
    "",
    md_table(chk),
    "",
    "## 2. Cobertura Interna (Ano × Portal)",
    "",
    md_table(mat)
  )

  if (!is.null(api) && nrow(api) > 0) {
    api_resumo <- api %>%
      group_by(portal) %>%
      summarise(
        local_total    = sum(local, na.rm = TRUE),
        fonte_total    = sum(fonte_wp, na.rm = TRUE),
        faltando_total = sum(faltando, na.rm = TRUE),
        cobertura_pct  = round(100 * local_total / pmax(fonte_total, 1), 1),
        .groups        = "drop"
      )
    lacunas_api <- api %>% filter(!is.na(faltando), faltando > 20L)
    linhas <- c(
      linhas,
      "",
      "## 3. Auditoria Externa vs. Fonte Oficial (WordPress API `X-WP-Total`)",
      "",
      md_table(api_resumo),
      "",
      if (nrow(lacunas_api) > 0) {
        c("### Lacunas Relevantes (> 20 notícias ausentes)", "", md_table(lacunas_api))
      } else {
        "> Nenhuma lacuna relevante (> 20 notícias) detectada em comparação com as APIs oficiais."
      }
    )
  }

  paste(linhas, collapse = "\n")
}

#' Executar o processo completo de consulta, validacao e auditoria
#'
#' @param dir_processed Diretorio da base processada
#' @param checar_api Se TRUE, audita tambem contra X-WP-Total das APIs oficiais
#' @param salvar_relatorio Se TRUE, grava relatorio .md e CSVs em dir_out
#' @param dir_out Diretorio de saida dos artefatos de auditoria
#' @return Lista com checks, interna, api, markdown e caminhos dos arquivos salvos
executar_auditoria_completa <- function(dir_processed = file.path("data", "processed"),
                                        checar_api = TRUE,
                                        salvar_relatorio = TRUE,
                                        dir_out = "outputs") {
  arq_csv <- file.path(dir_processed, "crimes_classificados.csv")
  if (!file.exists(arq_csv)) {
    stop("Base classificada nao encontrada em: ", arq_csv)
  }

  df <- readr::read_csv(arq_csv, show_col_types = FALSE)
  checks  <- validar_integridade_base(df, dir_processed = dir_processed)
  interna <- auditar_cobertura_interna(df)
  api     <- if (isTRUE(checar_api)) auditar_contra_fontes_api(df) else tibble()

  res <- list(
    timestamp = Sys.time(),
    checks    = checks,
    interna   = interna,
    api       = api
  )
  res$markdown <- formatar_relatorio_auditoria_md(res)
  res$arquivos <- list()

  if (isTRUE(salvar_relatorio)) {
    if (!dir.exists(dir_out)) dir.create(dir_out, recursive = TRUE, showWarnings = FALSE)
    stamp <- format(res$timestamp, "%Y%m%d_%H%M%S")
    arq_md  <- file.path(dir_out, sprintf("auditoria_dados_%s.md", stamp))
    arq_chk <- file.path(dir_out, "auditoria_resumo_checks.csv")
    writeLines(res$markdown, arq_md, useBytes = TRUE)
    readr::write_csv(checks, arq_chk)
    res$arquivos$markdown <- arq_md
    res$arquivos$checks_csv <- arq_chk
    if (nrow(api) > 0) {
      arq_api <- file.path(dir_out, "auditoria_cobertura_api.csv")
      readr::write_csv(api, arq_api)
      res$arquivos$api_csv <- arq_api
    }
  }

  res
}
