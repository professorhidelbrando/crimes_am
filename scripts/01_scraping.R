############################################################
# 01_scraping.R
# Coleta de not¡cias policiais/violentas - NUPEC / LAMAPP
# Estrutura preparada para m£ltiplos portais
############################################################

suppressPackageStartupMessages({
  library(httr)
  library(rvest)
  library(xml2)
  library(dplyr)
  library(readr)
  library(lubridate)
  library(stringr)
  library(tibble)
  library(purrr)
})

options(stringsAsFactors = FALSE)

if (file.exists("R/paths.R")) source("R/paths.R")
if (exists("crimes_am_set_paths")) crimes_am_set_paths()

UA_NUPEC  <- "NUPEC-LAMAPP-MonitorCrimes/1.1 (+https://github.com/professorhidelbrando/crimes_am)"
GET_CACHE <- new.env(parent = emptyenv())
if (!exists("DIR_RAW", inherits = TRUE))  DIR_RAW  <- file.path("data", "raw")
if (!exists("DIR_LOGS", inherits = TRUE)) DIR_LOGS <- "logs"
LOG_TEXTO <- file.path(DIR_LOGS, "scraping.log")

if (!dir.exists(DIR_RAW)) dir.create(DIR_RAW, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(DIR_LOGS)) dir.create(DIR_LOGS, recursive = TRUE, showWarnings = FALSE)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

get_max_paginas <- function(config, default_max) {
  cfg_val <- config$max_paginas
  env_val <- suppressWarnings(as.integer(Sys.getenv("CRIMES_AM_MAX_PAGINAS", "")))
  max_paginas <- cfg_val %||% env_val %||% default_max
  if (is.na(max_paginas) || max_paginas <= 0) max_paginas <- default_max
  max_paginas
}

get_bool_env <- function(name, default = FALSE) {
  val <- tolower(Sys.getenv(name, ""))
  if (val %in% c("1", "true", "t", "yes", "y")) return(TRUE)
  if (val %in% c("0", "false", "f", "no", "n")) return(FALSE)
  default
}

get_incluir_sem_data <- function(config, default = TRUE) {
  if (!is.null(config$incluir_sem_data)) return(isTRUE(config$incluir_sem_data))
  get_bool_env("CRIMES_AM_INCLUIR_SEM_DATA", default)
}

parse_retry_after <- function(value) {
  if (is.null(value) || is.na(value)) return(NA_real_)
  value <- trimws(value)
  if (grepl("^[0-9]+$", value)) return(as.numeric(value))
  parsed <- suppressWarnings(lubridate::parse_date_time(
    value,
    orders = c("a, d b Y H:M:S z", "a, d b Y H:M:S", "Y-m-d H:M:S z", "Y-m-d H:M:S")
  ))
  if (is.na(parsed)) return(NA_real_)
  wait <- as.numeric(difftime(parsed, Sys.time(), units = "secs"))
  if (wait < 0) wait <- 0
  wait
}

ROBOTS_MISSING_WARNED <- FALSE

respeita_robots <- function(url, ua = UA_NUPEC) {
  if (!get_bool_env("CRIMES_AM_RESPEITAR_ROBOTS", TRUE)) return(TRUE)
  if (!requireNamespace("robotstxt", quietly = TRUE)) {
    if (!isTRUE(ROBOTS_MISSING_WARNED)) {
      ROBOTS_MISSING_WARNED <<- TRUE
      log_event("WARN", "[ROBOTS]", "Pacote robotstxt nao instalado; seguindo sem checagem.")
    }
    return(TRUE)
  }
  ok <- tryCatch(
    robotstxt::paths_allowed(url, user_agent = ua),
    error = function(e) {
      log_event("WARN", "[ROBOTS]", "Falha ao consultar robots.txt:", e$message)
      TRUE
    }
  )
  if (!isTRUE(ok)) {
    log_event("WARN", "[ROBOTS]", "Acesso bloqueado por robots.txt:", url)
  }
  isTRUE(ok)
}

log_event <- function(level = "INFO", ...) {
  msg <- paste(...)
  linha <- sprintf("[%s][%s] %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), level, msg)
  message(linha)
  tryCatch(cat(linha, file = LOG_TEXTO, append = TRUE, sep = "\n"), error = function(e) invisible(NULL))
}

log_http <- function(url, status, etapa = "LISTAGEM") {
  log_event(
    "INFO",
    "[HTTP]",
    sprintf("etapa=%s status=%s url=%s", etapa, status, url)
  )
}

fazer_get_seguro_v2 <- function(
  url,
  max_retries  = 3,
  backoff_base = 2,
  timeout_seg  = 30,
  ua           = UA_NUPEC,
  usar_cache   = TRUE
) {
  cache_key <- paste0(ua, "::", url)
  if (usar_cache && exists(cache_key, envir = GET_CACHE, inherits = FALSE)) {
    return(get(cache_key, envir = GET_CACHE))
  }

  if (!respeita_robots(url, ua)) {
    return(NULL)
  }

  tentativa <- 1
  repeat {
    Sys.sleep(runif(1, 0.8, 2.5))

    resp <- tryCatch(
      httr::GET(
        url,
        httr::user_agent(ua),
        httr::timeout(timeout_seg),
        httr::add_headers(
          `Accept` = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
          `Accept-Language` = "pt-BR,pt;q=0.9,en;q=0.8",
          `Cache-Control` = "no-cache",
          `Pragma` = "no-cache"
        )
      ),
      error = function(e) {
        log_event("ERROR", "[GET_V2]", url, "->", e$message)
        NULL
      }
    )

    if (is.null(resp)) {
      if (tentativa >= max_retries) return(NULL)
    } else {
      status <- httr::status_code(resp)
      if (!httr::http_error(resp)) {
        if (usar_cache) assign(cache_key, resp, envir = GET_CACHE)
        return(resp)
      }

      if (status %in% c(429, 500:599) && tentativa < max_retries) {
        retry_after <- parse_retry_after(httr::headers(resp)[["retry-after"]])
        wait <- if (!is.na(retry_after)) retry_after else backoff_base ^ tentativa + runif(1, 0, 1)
        log_event(
          "WARN",
          "[GET_V2]",
          "status", status,
          "retry em", round(wait, 1), "s para", url
        )
        Sys.sleep(wait)
      } else {
        log_event("ERROR", "[GET_V2]", "status", status, "abortando para", url)
        return(NULL)
      }
    }

    tentativa <- tentativa + 1
  }
}

fazer_get_seguro <- function(url) {
  fazer_get_seguro_v2(url, max_retries = 2, backoff_base = 2, timeout_seg = 30)
}

coletores <- new.env(parent = emptyenv())

registrar_coletor <- function(nome, func) {
  assign(nome, func, envir = coletores)
}

listar_coletores <- function() ls(envir = coletores)

obter_coletor <- function(nome) {
  if (!exists(nome, envir = coletores)) return(NULL)
  get(nome, envir = coletores)
}

normalizar <- function(x) {
  if (is.null(x)) return("")
  x |> stringr::str_squish()
}

get_domain <- function(url) {
  m <- regmatches(url, regexpr("^https?://[^/]+", url))
  if (length(m) == 0) return("")
  m
}

coletar_datas_json <- function(obj) {
  out <- character()
  if (is.list(obj)) {
    if (!is.null(obj$datePublished)) out <- c(out, obj$datePublished)
    if (!is.null(obj$dateCreated)) out <- c(out, obj$dateCreated)
    if (!is.null(obj$dateModified)) out <- c(out, obj$dateModified)
    for (item in obj) {
      out <- c(out, coletar_datas_json(item))
    }
  }
  out
}

parse_iso_date_safe <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_Date_)
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(trimws(x))]
  if (length(x) == 0) return(NA_Date_)

  # 1. Extracao direta de ISO-8601 (YYYY-MM-DD, inclusive seguido de 'T')
  iso <- stringr::str_extract(x, "\\d{4}-\\d{2}-\\d{2}")
  iso <- iso[!is.na(iso)]
  if (length(iso) > 0) {
    d <- suppressWarnings(as.Date(iso[1]))
    if (!is.na(d)) return(d)
  }

  # 2. Fallback seguro com lubridate (sem token 'T' duplicado)
  parsed <- tryCatch(
    suppressWarnings(lubridate::parse_date_time(
      x,
      orders = c("Ymd HMS", "Ymd HM", "Ymd", "dmY HMS", "dmY HM", "dmY"),
      tz = "UTC"
    )),
    error = function(e) as.POSIXct(NA)
  )
  parsed <- parsed[!is.na(parsed)]
  if (length(parsed) == 0) return(NA_Date_)
  as.Date(parsed[1])
}

extrair_data_jsonld <- function(doc) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) return(NA_Date_)
  nodes <- rvest::html_elements(doc, "script[type='application/ld+json']")
  if (length(nodes) == 0) return(NA_Date_)
  datas <- character()
  for (node in nodes) {
    txt <- rvest::html_text(node, trim = TRUE)
    if (!nzchar(txt)) next
    json <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(json)) next
    datas <- c(datas, coletar_datas_json(json))
  }
  parse_iso_date_safe(datas)
}

extrair_data_publicacao <- function(doc) {
  d <- extrair_data_jsonld(doc)
  if (!is.na(d)) return(d)

  meta_nodes <- rvest::html_elements(
    doc,
    "meta[property='article:published_time'], meta[name='pubdate'], meta[name='publish-date']"
  )
  if (length(meta_nodes) > 0) {
    dt_attr <- rvest::html_attr(meta_nodes, "content")[1]
    if (!is.na(dt_attr) && dt_attr != "") {
      d <- parse_iso_date_safe(dt_attr)
      if (!is.na(d)) return(d)
    }
  }

  time_nodes <- rvest::html_elements(doc, "time")
  if (length(time_nodes) > 0) {
    dt_attr <- rvest::html_attr(time_nodes, "datetime")[1]
    if (!is.na(dt_attr) && dt_attr != "") {
      d <- parse_iso_date_safe(dt_attr)
      if (!is.na(d)) return(d)
    }
    txt_time <- rvest::html_text(time_nodes[1], trim = TRUE)
    if (!is.na(txt_time) && txt_time != "") {
      d <- parse_iso_date_safe(txt_time)
      if (!is.na(d)) return(d)
    }
  }

  cand_nodes <- rvest::html_elements(
    doc,
    "time, .date, .post-date, .entry-date, .updated, [class*='data'], [class*='date'], [id*='data'], [id*='date']"
  )
  if (length(cand_nodes) > 0) {
    txt <- paste(rvest::html_text(cand_nodes, trim = TRUE), collapse = " ")
    padrao <- stringr::str_extract(txt, "\\b(\\d{1,2}/\\d{1,2}/\\d{4})\\b")
    if (!is.na(padrao)) {
      d <- suppressWarnings(lubridate::dmy(padrao))
      if (!is.na(d)) return(d)
    }
  }

  txt <- rvest::html_text(doc)
  padrao <- stringr::str_match(
    txt,
    "(?i)(publicado em|publicada em|publicado|publicada|atualizado em|atualizada em|atualizado|atualizada).{0,40}?(\\d{1,2}/\\d{1,2}/\\d{4})"
  )
  if (!is.na(padrao[3])) {
    d <- suppressWarnings(lubridate::dmy(padrao[3]))
    if (!is.na(d)) return(d)
  }

  NA_Date_
}

eh_crime_violento <- function(titulo) {
  txt <- tolower(titulo)
  grepl(paste(
    "homicid", "assassin", "morto", "morte", "latrocin",
    "feminicid", "estupro", "estuprad", "abuso sexual",
    "sequestro", "carcere privado", "espancad", "esfaquead",
    "tiroteio", "balead", "roubo", "assalto", "arma de fogo",
    "chacina", "massacre", "corpo encontrado", "execuca", "executad",
    sep = "|"
  ), txt)
}

############################################################
# Coletor A Cr¡tica
############################################################

coletar_acritica <- function(data_inicio, data_fim, config = list()) {
  base_url <- "https://www.acritica.com/policia"
  max_paginas <- config$max_paginas %||% 20

  noticias_acumuladas <- list()
  pagina_atual <- 1
  continuar_buscando <- TRUE
  dominio <- get_domain(base_url)

  log_event("INFO", sprintf("--- Iniciando busca em '%s' ---", base_url))

  while (continuar_buscando && pagina_atual <= max_paginas) {
    url_listagem <- paste0(base_url, "?page=", pagina_atual)
    log_event("DEBUG", sprintf(">> Processando p gina %d...", pagina_atual))

    resp <- fazer_get_seguro(url_listagem)
    if (is.null(resp)) {
      log_event("ERROR", "[ACRITICA] Falha ao acessar listagem. Parando.")
      break
    }

    pagina_html <- httr::content(resp, as = "text", encoding = "UTF-8")
    doc <- xml2::read_html(pagina_html)

    links_nodes <- rvest::html_elements(doc, "h3 a")
    if (length(links_nodes) == 0) {
      log_event("INFO", sprintf("Nenhum link encontrado na pagina %d. Fim da paginacao.", pagina_atual))
      break
    }

    df_links <- tibble(
      texto = rvest::html_text(links_nodes, trim = TRUE),
      href  = rvest::html_attr(links_nodes, "href")
    ) %>%
      filter(!is.na(href), href != "") %>%
      distinct(href, .keep_all = TRUE)

    log_event("INFO", sprintf("Encontrados %d links na listagem.", nrow(df_links)))

    n_antigos_na_pagina <- 0
    n_processados_pagina <- 0

    for (i in seq_len(nrow(df_links))) {
      link <- df_links$href[i]
      tit  <- df_links$texto[i]

      if (nchar(tit) < 15) next

      if (!grepl("^https?://", link)) {
        if (startsWith(link, "/")) {
          link <- paste0(dominio, link)
        } else {
          next
        }
      }

      resp_art <- fazer_get_seguro(link)
      if (is.null(resp_art)) next

      pag_art <- tryCatch(httr::content(resp_art, as = "text", encoding = "UTF-8"), error = function(e) "")
      if (pag_art == "") next

      doc_art  <- xml2::read_html(pag_art)
      data_pub <- extrair_data_publicacao(doc_art)

      n_processados_pagina <- n_processados_pagina + 1

      if (is.na(data_pub)) next
      if (data_pub > data_fim) next

      if (data_pub < data_inicio) {
        n_antigos_na_pagina <- n_antigos_na_pagina + 1
        next
      }

      noticias_acumuladas[[length(noticias_acumuladas) + 1]] <- tibble(
        portal          = "acritica",
        data_publicacao = format(data_pub, "%Y-%m-%d"),
        titulo          = normalizar(tit),
        url             = link
      )

      log_event("DEBUG", sprintf("[GUARDADO] %s - %s...", data_pub, substring(tit, 1, 60)))
    }

    if (n_processados_pagina > 0 && n_antigos_na_pagina == n_processados_pagina) {
      log_event("INFO", sprintf("Todos os itens da p gina %d sÆo anteriores a %s. Parando.", pagina_atual, data_inicio))
      continuar_buscando <- FALSE
    }

    pagina_atual <- pagina_atual + 1
  }

  if (length(noticias_acumuladas) == 0) {
    log_event("WARN", "[ACRITICA] Nenhuma not¡cia encontrada no intervalo.")
    return(tibble())
  }

  bind_rows(noticias_acumuladas) %>%
    mutate(crime_violento = eh_crime_violento(titulo))
}

registrar_coletor("acritica", coletar_acritica)

# Versao robusta (parada antecipada) do coletor A Critica
coletar_acritica_novo <- function(data_inicio, data_fim, config = list()) {
  base_url <- "https://www.acritica.com/policia"
  max_paginas <- config$max_paginas %||% 20

  noticias_acumuladas <- list()
  dominio <- get_domain(base_url)

  log_event("INFO", sprintf("--- Iniciando busca em '%s' ---", base_url))

  for (pagina_atual in seq_len(max_paginas)) {
    url_listagem <- if (pagina_atual == 1) {
      base_url
    } else {
      sprintf("%s/pagina/%d/", sub("/$", "", base_url), pagina_atual)
    }
    log_event("DEBUG", sprintf(">> Processando pagina %d...", pagina_atual))

    resp <- fazer_get_seguro(url_listagem)
    if (is.null(resp)) {
      log_event("ERROR", "[ACRITICA] Falha ao acessar listagem. Parando.")
      break
    }

    pagina_html <- httr::content(resp, as = "text", encoding = "UTF-8")
    doc <- xml2::read_html(pagina_html)

    links_nodes <- rvest::html_elements(doc, "h2 a, h3 a, article a, a[href*='/policia/']")
    if (length(links_nodes) == 0) {
      log_event("INFO", sprintf("Nenhum link encontrado na pagina %d. Fim da paginacao.", pagina_atual))
      break
    }

    df_links <- tibble(
      texto = rvest::html_text(links_nodes, trim = TRUE),
      href  = rvest::html_attr(links_nodes, "href")
    ) %>%
      filter(
        !is.na(href),
        href != "",
        grepl("/policia/[^/]+", href),
        !grepl("/policia/pagina/", href)
      ) %>%
      distinct(href, .keep_all = TRUE)

    if (nrow(df_links) == 0) {
      log_event("INFO", sprintf("Nenhum link de noticia valido encontrado na pagina %d. Fim da paginacao.", pagina_atual))
      break
    }

    log_event("INFO", sprintf("Encontrados %d links na listagem.", nrow(df_links)))

    n_antigos_na_pagina <- 0
    n_processados_pagina <- 0
    links_novos <- 0

    for (i in seq_len(nrow(df_links))) {
      link <- df_links$href[i]
      tit  <- df_links$texto[i]

      if (nchar(tit) < 15) next

      if (!grepl("^https?://", link)) {
        if (startsWith(link, "/")) {
          link <- paste0(dominio, link)
        } else {
          next
        }
      }

      resp_art <- fazer_get_seguro(link)
      if (is.null(resp_art)) next

      pag_art <- tryCatch(httr::content(resp_art, as = "text", encoding = "UTF-8"), error = function(e) "")
      if (pag_art == "") next

      doc_art  <- xml2::read_html(pag_art)
      data_pub <- extrair_data_publicacao(doc_art)

      n_processados_pagina <- n_processados_pagina + 1

      if (is.na(data_pub)) next
      if (data_pub > data_fim) next

      if (data_pub < data_inicio) {
        n_antigos_na_pagina <- n_antigos_na_pagina + 1
        next
      }

      noticias_acumuladas[[length(noticias_acumuladas) + 1]] <- tibble(
        portal          = "acritica",
        data_publicacao = format(data_pub, "%Y-%m-%d"),
        titulo          = normalizar(tit),
        url             = link
      )

      log_event("DEBUG", sprintf("[GUARDADO] %s - %s...", data_pub, substring(tit, 1, 60)))
      links_novos <- links_novos + 1
    }

    if (n_processados_pagina > 0 && n_antigos_na_pagina == n_processados_pagina) {
      log_event("INFO", sprintf("Todos os itens da pagina %d sao anteriores a %s. Parando.", pagina_atual, data_inicio))
      break
    }

    if (links_novos == 0) {
      log_event("INFO", sprintf("Nenhuma noticia nova na pagina %d (fora do intervalo). Parando.", pagina_atual))
      break
    }
  }

  if (length(noticias_acumuladas) == 0) {
    log_event("WARN", "[ACRITICA] Nenhuma noticia encontrada no intervalo.")
    return(tibble())
  }

  bind_rows(noticias_acumuladas) %>%
    mutate(crime_violento = eh_crime_violento(titulo))
}

# Registrar novo coletor como padrao
registrar_coletor("acritica", coletar_acritica_novo)

# Coletor A Critica - override com parada antecipada limpa
coletar_acritica_final <- function(data_inicio, data_fim, config = list()) {
  base_url <- "https://www.acritica.com/policia"
  max_paginas <- get_max_paginas(config, 20)
  incluir_sem_data <- get_incluir_sem_data(config, TRUE)

  noticias_acumuladas <- list()
  dominio <- get_domain(base_url)

  log_event("INFO", sprintf("--- Iniciando busca (final) em '%s' ---", base_url))

  for (pagina_atual in seq_len(max_paginas)) {
    url_listagem <- if (pagina_atual == 1) {
      base_url
    } else {
      sprintf("%s/pagina/%d/", sub("/$", "", base_url), pagina_atual)
    }
    log_event("DEBUG", sprintf(">> Processando pagina %d...", pagina_atual))

    resp <- fazer_get_seguro(url_listagem)
    if (is.null(resp)) {
      log_event("ERROR", "[ACRITICA] Falha ao acessar listagem. Parando.")
      break
    }

    pagina_html <- httr::content(resp, as = "text", encoding = "UTF-8")
    doc <- xml2::read_html(pagina_html)

    links_nodes <- rvest::html_elements(doc, "h2 a, h3 a, article a, a[href*='/policia/']")
    if (length(links_nodes) == 0) {
      log_event("INFO", sprintf("Nenhum link encontrado na pagina %d. Fim da paginacao.", pagina_atual))
      break
    }

    df_links <- tibble(
      texto = rvest::html_text(links_nodes, trim = TRUE),
      href  = rvest::html_attr(links_nodes, "href")
    ) %>%
      filter(
        !is.na(href),
        href != "",
        grepl("/policia/[^/]+", href),
        !grepl("/policia/pagina/", href)
      ) %>%
      distinct(href, .keep_all = TRUE)

    if (nrow(df_links) == 0) {
      log_event("INFO", sprintf("Nenhum link de noticia valido encontrado na pagina %d. Fim da paginacao.", pagina_atual))
      break
    }

    log_event("INFO", sprintf("Encontrados %d links na listagem.", nrow(df_links)))

    n_processados_pagina <- 0
    n_com_data <- 0
    n_no_intervalo <- 0
    n_depois_fim <- 0
    n_antes_inicio <- 0
    n_sem_data <- 0

    for (i in seq_len(nrow(df_links))) {
      link <- df_links$href[i]
      tit  <- df_links$texto[i]

      if (nchar(tit) < 15) next

      if (!grepl("^https?://", link)) {
        if (startsWith(link, "/")) {
          link <- paste0(dominio, link)
        } else {
          next
        }
      }

      resp_art <- fazer_get_seguro(link)
      if (is.null(resp_art)) next

      pag_art <- tryCatch(httr::content(resp_art, as = "text", encoding = "UTF-8"), error = function(e) "")
      if (pag_art == "") next

      doc_art  <- xml2::read_html(pag_art)
      data_pub <- extrair_data_publicacao(doc_art)
      n_processados_pagina <- n_processados_pagina + 1

      if (is.na(data_pub)) {
        n_sem_data <- n_sem_data + 1
        if (incluir_sem_data) {
          noticias_acumuladas[[length(noticias_acumuladas) + 1]] <- tibble(
            portal                  = "acritica",
            data_publicacao         = NA_character_,
            data_publicacao_faltante = TRUE,
            titulo                  = normalizar(tit),
            url                     = link
          )
        }
        next
      }

      n_com_data <- n_com_data + 1

      if (data_pub > data_fim) {
        n_depois_fim <- n_depois_fim + 1
        next
      }

      if (data_pub < data_inicio) {
        n_antes_inicio <- n_antes_inicio + 1
        next
      }

      noticias_acumuladas[[length(noticias_acumuladas) + 1]] <- tibble(
        portal          = "acritica",
        data_publicacao = format(data_pub, "%Y-%m-%d"),
        data_publicacao_faltante = FALSE,
        titulo          = normalizar(tit),
        url             = link
      )

      log_event("DEBUG", sprintf("[GUARDADO] %s - %s...", data_pub, substring(tit, 1, 60)))
      n_no_intervalo <- n_no_intervalo + 1
    }

    if (n_processados_pagina > 0) {
      log_event(
        "INFO",
        sprintf(
          "[ACRITICA] pagina=%d no_intervalo=%d depois_fim=%d antes_inicio=%d sem_data=%d",
          pagina_atual, n_no_intervalo, n_depois_fim, n_antes_inicio, n_sem_data
        )
      )
    }

    if (n_com_data > 0 && n_antes_inicio == n_com_data) {
      log_event("INFO", sprintf("[ACRITICA] Pagina %d esta toda anterior a %s. Parando.", pagina_atual, data_inicio))
      break
    }

    if (n_com_data > 0 && n_no_intervalo == 0 && n_depois_fim > 0 && n_antes_inicio == 0) {
      next
    }

    if (n_com_data > 0 && n_no_intervalo == 0 && n_depois_fim == 0 && n_antes_inicio > 0) {
      log_event("INFO", sprintf("[ACRITICA] Ja passou do intervalo na pagina %d. Parando.", pagina_atual))
      break
    }
  }

  if (length(noticias_acumuladas) == 0) {
    log_event("WARN", "[ACRITICA] Nenhuma noticia encontrada no intervalo.")
    return(tibble())
  }

  bind_rows(noticias_acumuladas) %>%
    mutate(crime_violento = eh_crime_violento(titulo))
}

# Override definitivo
registrar_coletor("acritica", coletar_acritica_final)

############################################################
# Coletor Em Tempo
############################################################

coletar_emtempo <- function(data_inicio, data_fim, config = list()) {
  base_url    <- "https://emtempo.com.br/category/policia/"
  max_paginas <- get_max_paginas(config, 20)
  incluir_sem_data <- get_incluir_sem_data(config, TRUE)

  noticias <- list()
  pagina_atual <- 1
  dominio <- get_domain(base_url)

  log_event("INFO", sprintf("--- Iniciando busca em '%s' ---", base_url))

  while (pagina_atual <= max_paginas) {
    url_listagem <- if (pagina_atual == 1) {
      base_url
    } else {
      sprintf("%spage/%d/", base_url, pagina_atual)
    }
    log_event("DEBUG", sprintf(">> Processando pagina %d...", pagina_atual))

    resp <- fazer_get_seguro_v2(url_listagem)
    if (is.null(resp)) {
      log_event("ERROR", "[EMTEMPO] Falha ao acessar listagem. Parando.")
      break
    }

    pagina_html <- tryCatch(
      httr::content(resp, as = "text", encoding = "UTF-8"),
      error = function(e) ""
    )
    doc <- tryCatch(xml2::read_html(pagina_html), error = function(e) NULL)
    if (is.null(doc)) {
      log_event("ERROR", "[EMTEMPO] Falha ao ler HTML da listagem.")
      break
    }

    links_nodes <- rvest::html_elements(doc, "h2 a[href*='/policia/'], h5 a[href*='/policia/']")
    if (length(links_nodes) == 0) {
      log_event("INFO", sprintf("Nenhum link encontrado na pagina %d. Fim da paginacao.", pagina_atual))
      break
    }

    df_links <- tibble(
      titulo = rvest::html_text(links_nodes, trim = TRUE),
      href   = rvest::html_attr(links_nodes, "href")
    ) %>%
      filter(!is.na(href), href != "") %>%
      distinct(href, .keep_all = TRUE)

    log_event("INFO", sprintf("Encontrados %d links na listagem.", nrow(df_links)))

    n_antigos <- 0
    n_depois_fim <- 0
    n_sem_data <- 0
    n_processados <- 0
    links_novos <- 0
    n_com_data <- 0

    for (i in seq_len(nrow(df_links))) {
      link <- df_links$href[i]
      tit  <- df_links$titulo[i]

      if (nchar(tit) < 10) next

      if (!grepl("^https?://", link)) {
        if (startsWith(link, "/")) {
          link <- paste0(dominio, link)
        } else {
          next
        }
      }

      resp_art <- fazer_get_seguro_v2(link)
      if (is.null(resp_art)) next

      pag_art <- tryCatch(httr::content(resp_art, as = "text", encoding = "UTF-8"), error = function(e) "")
      if (pag_art == "") next

      doc_art  <- xml2::read_html(pag_art)
      data_pub <- extrair_data_publicacao(doc_art)

      n_processados <- n_processados + 1

      if (is.na(data_pub)) {
        n_sem_data <- n_sem_data + 1
        if (incluir_sem_data) {
          noticias[[length(noticias) + 1]] <- tibble(
            portal                  = "emtempo",
            data_publicacao         = NA_character_,
            data_publicacao_faltante = TRUE,
            titulo                  = normalizar(tit),
            url                     = link
          )
        }
        next
      }
      n_com_data <- n_com_data + 1
      if (data_pub > data_fim) {
        n_depois_fim <- n_depois_fim + 1
        next
      }

      if (data_pub < data_inicio) {
        n_antigos <- n_antigos + 1
        next
      }

      noticias[[length(noticias) + 1]] <- tibble(
        portal          = "emtempo",
        data_publicacao = format(data_pub, "%Y-%m-%d"),
        data_publicacao_faltante = FALSE,
        titulo          = normalizar(tit),
        url             = link
      )

      log_event("DEBUG", sprintf("[GUARDADO] %s - %s...", data_pub, substring(tit, 1, 60)))
      links_novos <- links_novos + 1
    }

    if (n_com_data > 0 && n_antigos == n_com_data) {
      log_event("INFO", sprintf("Itens da pagina %d sao anteriores a %s. Parando.", pagina_atual, data_inicio))
      break
    }

    if (n_processados > 0) {
      log_event(
        "INFO",
        sprintf(
          "[EMTEMPO] pagina=%d no_intervalo=%d depois_fim=%d antes_inicio=%d sem_data=%d",
          pagina_atual, links_novos, n_depois_fim, n_antigos, n_sem_data
        )
      )
    }

    if (links_novos == 0 && n_com_data > 0 && n_depois_fim > 0 && n_antigos == 0) {
      pagina_atual <- pagina_atual + 1
      next
    }

    if (links_novos == 0 && n_com_data > 0 && n_depois_fim == 0 && n_antigos > 0) {
      log_event("INFO", sprintf("[EMTEMPO] Ja passou do intervalo na pagina %d. Parando.", pagina_atual))
      break
    }

    pagina_atual <- pagina_atual + 1
  }

  if (length(noticias) == 0) {
    log_event("WARN", "[EMTEMPO] Nenhuma noticia encontrada no intervalo.")
    return(tibble())
  }

  bind_rows(noticias) %>%
    mutate(crime_violento = eh_crime_violento(titulo))
}

registrar_coletor("emtempo", coletar_emtempo)

############################################################
# Coletor G1 Amazonas
############################################################

parse_pubdate_g1 <- function(txt) {
  if (is.null(txt) || length(txt) == 0) return(NA_Date_)
  parsed <- suppressWarnings(suppressMessages(
    lubridate::parse_date_time(
      txt,
      orders = c("a, d b Y H:M:S z", "d b Y H:M:S z", "Y-m-d H:M:S"),
      tz = "UTC"
    )
  ))
  as.Date(parsed)
}

coletar_g1_amazonas <- function(data_inicio, data_fim, config = list()) {
  feed_url <- config$feed_url %||% "https://g1.globo.com/rss/g1/am/amazonas/"
  incluir_sem_data <- get_incluir_sem_data(config, TRUE)

  log_event("INFO", sprintf("--- Iniciando busca em '%s' ---", feed_url))

  resp <- fazer_get_seguro_v2(feed_url)
  if (is.null(resp)) {
    log_event("WARN", "[G1_AM] Falha ao baixar feed RSS.")
    return(tibble())
  }

  feed_xml <- tryCatch(
    httr::content(resp, as = "text", encoding = "UTF-8"),
    error = function(e) ""
  )
  doc <- tryCatch(xml2::read_xml(feed_xml), error = function(e) NULL)
  if (is.null(doc)) {
    log_event("ERROR", "[G1_AM] Falha ao parsear XML do feed.")
    return(tibble())
  }

  itens <- xml2::xml_find_all(doc, ".//item")
  if (length(itens) == 0) {
    log_event("WARN", "[G1_AM] Feed sem itens.")
    return(tibble())
  }

  noticias <- purrr::map_dfr(seq_along(itens), function(i) {
    item <- itens[[i]]
    titulo <- xml2::xml_text(xml2::xml_find_first(item, "title"))
    link   <- xml2::xml_text(xml2::xml_find_first(item, "link"))
    pub    <- xml2::xml_text(xml2::xml_find_first(item, "pubDate"))
    data_pub <- parse_pubdate_g1(pub)

    tibble(
      portal          = "g1_amazonas",
      data_publicacao = data_pub,
      titulo          = normalizar(titulo),
      url             = link
    )
  }) %>%
    mutate(
      data_publicacao = as.Date(data_publicacao),
      url = dplyr::if_else(
        !is.na(url) & startsWith(url, "//"),
        paste0("https:", url),
        url
      )
    ) %>%
    filter(grepl("g1\\.globo\\.com/am/amazonas", url)) %>%
    distinct(url, .keep_all = TRUE)

  if (incluir_sem_data) {
    noticias <- noticias %>%
      filter(is.na(data_publicacao) |
               (data_publicacao >= data_inicio & data_publicacao <= data_fim))
  } else {
    noticias <- noticias %>%
      filter(!is.na(data_publicacao),
             data_publicacao >= data_inicio,
             data_publicacao <= data_fim)
  }

  if (nrow(noticias) == 0) {
    log_event("WARN", "[G1_AM] Feed nao trouxe noticias no intervalo.")
    return(tibble())
  }

  log_event("INFO", sprintf("[G1_AM] %d noticias no intervalo.", nrow(noticias)))

  noticias %>%
    mutate(
      data_publicacao_faltante = is.na(data_publicacao),
      data_publicacao = dplyr::if_else(
        is.na(data_publicacao),
        NA_character_,
        format(data_publicacao, "%Y-%m-%d")
      ),
      crime_violento  = eh_crime_violento(titulo)
    )
}

registrar_coletor("g1_amazonas", coletar_g1_amazonas)

############################################################
# Helpers e coletor D24AM
############################################################

parse_pubdate_d24 <- function(txt) {
  if (is.null(txt) || length(txt) == 0) return(NA_Date_)
  parsed <- suppressWarnings(suppressMessages(
    lubridate::parse_date_time(
      txt,
      orders = c("a, d b Y H:M:S z", "d b Y H:M:S z", "Y-m-d H:M:S"),
      tz = "America/Manaus"
    )
  ))
  as.Date(parsed)
}

converter_data_ptbr <- function(txt) {
  if (is.null(txt) || length(txt) == 0) return(NA_Date_)
  txt_ascii <- suppressWarnings(iconv(txt, from = "", to = "ASCII//TRANSLIT"))
  txt_limpo <- tolower(stringr::str_trim(ifelse(is.na(txt_ascii), txt, txt_ascii)))
  meses <- c(
    janeiro = 1, fevereiro = 2, marco = 3,
    abril = 4, maio = 5, junho = 6, julho = 7,
    agosto = 8, setembro = 9, outubro = 10,
    novembro = 11, dezembro = 12
  )
  padrao_extenso <- "(\\d{1,2})\\s+de\\s+(janeiro|fevereiro|marco|abril|maio|junho|julho|agosto|setembro|outubro|novembro|dezembro)\\s+de\\s+(\\d{4})"
  m <- stringr::str_match(txt_limpo, padrao_extenso)
  if (!all(is.na(m))) {
    dia <- as.integer(m[2])
    nome_mes <- m[3]
    mes <- meses[[nome_mes]]
    ano <- as.integer(m[4])
    if (!is.na(dia) && !is.na(mes) && !is.na(ano)) {
      return(as.Date(sprintf("%04d-%02d-%02d", ano, mes, dia)))
    }
  }
  num <- stringr::str_match(txt_limpo, "(\\d{1,2})/(\\d{1,2})/(\\d{4})")
  if (!all(is.na(num))) {
    dia <- as.integer(num[2])
    mes <- as.integer(num[3])
    ano <- as.integer(num[4])
    if (!is.na(dia) && !is.na(mes) && !is.na(ano)) {
      return(as.Date(sprintf("%04d-%02d-%02d", ano, mes, dia)))
    }
  }
  NA_Date_
}

extrair_data_publicacao_d24 <- function(doc) {
  d <- extrair_data_publicacao(doc)
  if (!is.na(d)) return(d)
  node <- rvest::html_element(doc, ".td-post-date time, time.entry-date")
  if (!inherits(node, "xml_node")) node <- rvest::html_element(doc, ".single__meta time, .single__meta span")
  if (!inherits(node, "xml_node")) return(NA_Date_)
  texto <- rvest::html_text(node, trim = TRUE)
  converter_data_ptbr(texto)
}

coletar_d24am_feed <- function(data_inicio, data_fim, feed_urls, incluir_sem_data = TRUE) {
  feed_doc <- NULL
  feed_usado <- NULL

  for (fu in feed_urls) {
    resp <- fazer_get_seguro_v2(fu)
    if (is.null(resp)) next

    pagina_xml <- tryCatch(
      httr::content(resp, as = "text", encoding = "UTF-8"),
      error = function(e) ""
    )
    doc <- tryCatch(xml2::read_xml(pagina_xml), error = function(e) NULL)
    if (!is.null(doc)) {
      feed_doc <- doc
      feed_usado <- fu
      break
    }
  }

  if (is.null(feed_doc)) {
    log_event("WARN", "[D24AM] Feed RSS indisponivel.")
    return(tibble())
  }

  itens <- xml2::xml_find_all(feed_doc, ".//item")
  if (length(itens) == 0) {
    log_event("WARN", "[D24AM] Feed sem itens: ", feed_usado)
    return(tibble())
  }

  noticias <- purrr::map_dfr(seq_along(itens), function(i) {
    item <- itens[[i]]
    titulo <- xml2::xml_text(xml2::xml_find_first(item, "title"))
    link   <- xml2::xml_text(xml2::xml_find_first(item, "link"))
    pub    <- xml2::xml_text(xml2::xml_find_first(item, "pubDate"))
    data_pub <- parse_pubdate_d24(pub)
    tibble(
      portal          = "d24am",
      data_publicacao = as.Date(data_pub),
      titulo          = normalizar(titulo),
      url             = link
    )
  })

  noticias <- noticias %>%
    distinct(url, .keep_all = TRUE)

  if (incluir_sem_data) {
    noticias <- noticias %>%
      filter(is.na(data_publicacao) |
               (data_publicacao >= data_inicio & data_publicacao <= data_fim))
  } else {
    noticias <- noticias %>%
      filter(!is.na(data_publicacao),
             data_publicacao >= data_inicio,
             data_publicacao <= data_fim)
  }

  if (nrow(noticias) == 0) {
    log_event("WARN", "[D24AM] Feed nao trouxe noticias no intervalo (", feed_usado, ").")
    return(tibble())
  }

  log_event("INFO", sprintf("[D24AM][FEED] %d noticias obtidas (%s).", nrow(noticias), feed_usado))
  noticias %>%
    mutate(
      data_publicacao_faltante = is.na(data_publicacao),
      data_publicacao = dplyr::if_else(
        is.na(data_publicacao),
        NA_character_,
        format(data_publicacao, "%Y-%m-%d")
      ),
      crime_violento = eh_crime_violento(titulo)
    )
}

coletar_d24am_listagem <- function(data_inicio, data_fim, config = list()) {
  base_url    <- "https://d24am.com/policia/"
  max_paginas <- get_max_paginas(config, 20)
  incluir_sem_data <- get_incluir_sem_data(config, TRUE)

  noticias <- list()
  pagina_atual <- 1
  dominio <- get_domain(base_url)

  log_event("INFO", sprintf("--- Iniciando busca em '%s' ---", base_url))

  while (pagina_atual <= max_paginas) {
    url_listagem <- if (pagina_atual == 1) {
      base_url
    } else {
      sprintf("%spage/%d/", base_url, pagina_atual)
    }

    log_event("DEBUG", sprintf("[D24AM] Processando pagina %d ...", pagina_atual))
    resp <- fazer_get_seguro_v2(url_listagem)
    if (is.null(resp)) {
      log_event("ERROR", "[D24AM] Falha ao acessar listagem. Parando.")
      break
    }

    pagina_html <- tryCatch(
      httr::content(resp, as = "text", encoding = "UTF-8"),
      error = function(e) ""
    )
    doc <- tryCatch(xml2::read_html(pagina_html), error = function(e) NULL)
    if (is.null(doc)) {
      log_event("ERROR", "[D24AM] Falha ao ler HTML da listagem.")
      break
    }

    links_nodes <- rvest::html_elements(
      doc,
      "article h2 a, article h3 a, article .entry-title a, .td-module-thumb > a, .td-block-span6 a"
    )
    if (length(links_nodes) == 0) {
      links_nodes <- rvest::html_elements(doc, "a[href*='d24am.com']")
    }
    if (length(links_nodes) == 0) {
      log_event("INFO", sprintf("[D24AM] Nenhum link encontrado na pagina %d. Encerrando.", pagina_atual))
      break
    }

    df_links <- tibble(
      titulo = rvest::html_text(links_nodes, trim = TRUE),
      href   = rvest::html_attr(links_nodes, "href")
    ) %>%
      filter(!is.na(href), href != "", nchar(titulo) > 5) %>%
      mutate(
        href = dplyr::if_else(startsWith(href, "/"), paste0(dominio, href), href)
      ) %>%
      filter(grepl("d24am\\.com", href), grepl("/policia", href)) %>%
      distinct(href, .keep_all = TRUE)

    n_processados <- 0
    n_antigos <- 0
    n_depois_fim <- 0
    n_sem_data <- 0
    links_novos <- 0
    n_com_data <- 0

    for (i in seq_len(nrow(df_links))) {
      link <- df_links$href[i]
      tit  <- df_links$titulo[i]

      if (!grepl("^https?://", link)) next
      resp_art <- fazer_get_seguro_v2(link)
      if (is.null(resp_art)) next

      pag_art <- tryCatch(httr::content(resp_art, as = "text", encoding = "UTF-8"), error = function(e) "")
      if (pag_art == "") next

      doc_art <- tryCatch(xml2::read_html(pag_art), error = function(e) NULL)
      if (is.null(doc_art)) next

      data_pub <- extrair_data_publicacao_d24(doc_art)
      n_processados <- n_processados + 1

      if (is.na(data_pub)) {
        n_sem_data <- n_sem_data + 1
        if (incluir_sem_data) {
          noticias[[length(noticias) + 1]] <- tibble(
            portal                  = "d24am",
            data_publicacao         = NA_character_,
            data_publicacao_faltante = TRUE,
            titulo                  = normalizar(tit),
            url                     = link
          )
        }
        next
      }
      n_com_data <- n_com_data + 1
      if (data_pub > data_fim) {
        n_depois_fim <- n_depois_fim + 1
        next
      }
      if (data_pub < data_inicio) {
        n_antigos <- n_antigos + 1
        next
      }

      noticias[[length(noticias) + 1]] <- tibble(
        portal          = "d24am",
        data_publicacao = format(data_pub, "%Y-%m-%d"),
        data_publicacao_faltante = FALSE,
        titulo          = normalizar(tit),
        url             = link
      )
      log_event("DEBUG", sprintf("[D24AM][GUARDADO] %s - %s...", data_pub, substring(tit, 1, 60)))
      links_novos <- links_novos + 1
    }

    if (n_com_data > 0 && n_antigos == n_com_data) {
      log_event("INFO", sprintf("[D24AM] Artigos da pagina %d sao anteriores a %s. Parando.", pagina_atual, data_inicio))
      break
    }

    if (n_processados > 0) {
      log_event(
        "INFO",
        sprintf(
          "[D24AM] pagina=%d no_intervalo=%d depois_fim=%d antes_inicio=%d sem_data=%d",
          pagina_atual, links_novos, n_depois_fim, n_antigos, n_sem_data
        )
      )
    }

    if (links_novos == 0 && n_com_data > 0 && n_depois_fim > 0 && n_antigos == 0) {
      pagina_atual <- pagina_atual + 1
      next
    }

    if (links_novos == 0 && n_com_data > 0 && n_depois_fim == 0 && n_antigos > 0) {
      log_event("INFO", sprintf("[D24AM] Ja passou do intervalo na pagina %d. Parando.", pagina_atual))
      break
    }

    pagina_atual <- pagina_atual + 1
  }

  if (length(noticias) == 0) {
    log_event("WARN", "[D24AM] Nenhuma noticia encontrada no intervalo.")
    return(tibble())
  }

  bind_rows(noticias) %>%
    mutate(crime_violento = eh_crime_violento(titulo))
}

coletar_d24am <- function(data_inicio, data_fim, config = list()) {
  feed_urls <- config$feed_urls %||% c(
    "https://d24am.com/policia/feed/",
    "https://d24am.com/category/policia/feed/"
  )
  incluir_sem_data <- get_incluir_sem_data(config, TRUE)
  noticias <- coletar_d24am_feed(data_inicio, data_fim, feed_urls, incluir_sem_data)
  if (nrow(noticias) > 0) return(noticias)

  log_event("WARN", "[D24AM] Tentando fallback via listagem HTML.")
  coletar_d24am_listagem(data_inicio, data_fim, config)
}

registrar_coletor("d24am", coletar_d24am)

############################################################
# Coletor via WordPress REST API (historico rapido por data)
# Suporta coleta exata em qualquer intervalo (ex.: 2025/2026)
############################################################

decodificar_html_texto <- function(x) {
  if (is.null(x) || length(x) == 0) return(character())
  out <- as.character(x)
  out[is.na(out)] <- ""
  # Fast-path: so aciona parser xml2 para strings que realmente contem entidades (&) ou tags (<)
  idx <- which(nzchar(out) & grepl("[&<]", out, perl = TRUE))
  if (length(idx) > 0L) {
    out[idx] <- vapply(out[idx], function(txt) {
      tryCatch(
        xml2::xml_text(xml2::read_html(paste0("<p>", txt, "</p>"))),
        error = function(e) txt
      )
    }, character(1), USE.NAMES = FALSE)
  }
  normalizar(out)
}

coletar_wordpress_api <- function(
  portal,
  base_url,
  cat_id,
  data_inicio,
  data_fim,
  config = list()
) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    log_event("WARN", sprintf("[%s][WP-API] Pacote jsonlite ausente.", toupper(portal)))
    return(tibble())
  }

  base_url <- sub("/$", "", base_url)
  after_iso  <- paste0(format(as.Date(data_inicio), "%Y-%m-%d"), "T00:00:00")
  before_iso <- paste0(format(as.Date(data_fim), "%Y-%m-%d"), "T23:59:59")
  max_paginas <- get_max_paginas(config, 50)
  max_retries <- config$max_retries %||% 3L
  pausa_pag   <- config$pausa_paginas %||% 0.15

  # Reaproveitamento de conexao TCP/TLS (HTTP Keep-Alive) entre paginas do mesmo portal
  h <- httr::handle(base_url)

  acumulado <- list()
  pagina <- 1L
  total_paginas <- 1L

  log_event("INFO", sprintf("[%s][WP-API] Buscando categoria=%s de %s a %s",
                            toupper(portal), cat_id, after_iso, before_iso))

  while (pagina <= total_paginas && pagina <= max_paginas) {
    url_api <- sprintf(
      "%s/wp-json/wp/v2/posts?categories=%s&after=%s&before=%s&per_page=100&page=%d&_fields=date,link,title",
      base_url, cat_id, after_iso, before_iso, pagina
    )

    resp <- NULL
    for (tentativa in seq_len(max_retries)) {
      resp <- tryCatch(
        httr::GET(
          url    = url_api,
          handle = h,
          httr::user_agent(UA_NUPEC),
          httr::timeout(25),
          httr::add_headers(
            `Accept`          = "application/json",
            `Accept-Encoding` = "gzip, deflate"
          )
        ),
        error = function(e) {
          log_event("WARN", sprintf("[%s][WP-API] Erro na pagina %d (tentativa %d/%d): %s",
                                    toupper(portal), pagina, tentativa, max_retries, e$message))
          NULL
        }
      )

      if (!is.null(resp) && !httr::http_error(resp)) break

      status <- if (!is.null(resp)) httr::status_code(resp) else NA_integer_
      # Erros 4xx (exceto 429) nao devem ser repetidos (ex.: fim de paginacao 400)
      if (!is.na(status) && status >= 400L && status < 500L && status != 429L) {
        log_event("WARN", sprintf("[%s][WP-API] HTTP %d na pagina %d.", toupper(portal), status, pagina))
        break
      }

      if (tentativa < max_retries) {
        retry_after <- if (!is.null(resp)) parse_retry_after(httr::headers(resp)[["retry-after"]]) else NA_real_
        wait <- if (!is.na(retry_after)) retry_after else (1.5 ^ tentativa) + stats::runif(1, 0, 0.5)
        log_event("WARN", sprintf("[%s][WP-API] Retry pagina %d em %.1fs (HTTP %s).",
                                  toupper(portal), pagina, wait, ifelse(is.na(status), "ERR", as.character(status))))
        Sys.sleep(wait)
      }
    }

    if (is.null(resp) || httr::http_error(resp)) break

    if (pagina == 1L) {
      hdr_pages <- suppressWarnings(as.integer(httr::headers(resp)[["x-wp-totalpages"]]))
      hdr_total <- suppressWarnings(as.integer(httr::headers(resp)[["x-wp-total"]]))
      if (!is.na(hdr_pages) && hdr_pages > 0) total_paginas <- hdr_pages
      log_event("INFO", sprintf("[%s][WP-API] Total estimado: %s noticias em %d pagina(s).",
                                toupper(portal), ifelse(is.na(hdr_total), "?", hdr_total), total_paginas))
    }

    txt_json <- httr::content(resp, as = "text", encoding = "UTF-8")
    itens <- tryCatch(jsonlite::fromJSON(txt_json, flatten = TRUE), error = function(e) NULL)
    if (is.null(itens) || !is.data.frame(itens) || nrow(itens) == 0) break

    tit_col <- if ("title.rendered" %in% names(itens)) itens$title.rendered else rep("", nrow(itens))
    df_pag <- tibble(
      portal                   = portal,
      data_publicacao          = substr(as.character(itens$date), 1, 10),
      data_publicacao_faltante = FALSE,
      data_coleta              = format(Sys.Date(), "%Y-%m-%d"),
      titulo                   = decodificar_html_texto(tit_col),
      url                      = as.character(itens$link)
    ) %>%
      filter(!is.na(url), nzchar(url), nzchar(titulo))

    acumulado[[length(acumulado) + 1L]] <- df_pag
    log_event("INFO", sprintf("[%s][WP-API] Pagina %d/%d -> %d registros.",
                              toupper(portal), pagina, min(total_paginas, max_paginas), nrow(df_pag)))

    pagina <- pagina + 1L
    if (pagina <= total_paginas && pagina <= max_paginas && pausa_pag > 0) Sys.sleep(pausa_pag)
  }

  if (length(acumulado) == 0) return(tibble())

  bind_rows(acumulado) %>%
    distinct(url, .keep_all = TRUE) %>%
    mutate(crime_violento = eh_crime_violento(titulo))
}

coletar_acritica_api_first <- function(data_inicio, data_fim, config = list()) {
  res <- coletar_wordpress_api("acritica", "https://www.acritica.com", 6, data_inicio, data_fim, config)
  if (nrow(res) > 0) return(res)
  log_event("WARN", "[ACRITICA] WP-API sem resultados; tentando fallback HTML.")
  coletar_acritica_final(data_inicio, data_fim, config)
}

coletar_emtempo_api_first <- function(data_inicio, data_fim, config = list()) {
  res <- coletar_wordpress_api("emtempo", "https://emtempo.com.br", 18, data_inicio, data_fim, config)
  if (nrow(res) > 0) return(res)
  log_event("WARN", "[EMTEMPO] WP-API sem resultados; tentando fallback HTML.")
  coletar_emtempo(data_inicio, data_fim, config)
}

coletar_d24am_api_first <- function(data_inicio, data_fim, config = list()) {
  res <- coletar_wordpress_api("d24am", "https://d24am.com", 86, data_inicio, data_fim, config)
  if (nrow(res) > 0) return(res)
  log_event("WARN", "[D24AM] WP-API sem resultados; tentando fallback RSS/HTML.")
  coletar_d24am(data_inicio, data_fim, config)
}

registrar_coletor("acritica", coletar_acritica_api_first)
registrar_coletor("emtempo",  coletar_emtempo_api_first)
registrar_coletor("d24am",    coletar_d24am_api_first)



############################################################
# Fun‡Æo principal
############################################################

PORTAIS_PADRAO_PARALELO <- c("acritica", "emtempo", "d24am", "g1_amazonas")

obter_checkpoint_portais <- function(portais,
                                     data_fim = Sys.Date(),
                                     fallback_dias = 3L,
                                     sobreposicao_dias = 1L,
                                     dir_processed = NULL) {
  data_fim <- as.Date(data_fim)
  if (is.null(dir_processed)) {
    dir_processed <- if (exists("DIR_PROCESSED", inherits = TRUE)) DIR_PROCESSED else file.path("data", "processed")
  }
  arq_base <- file.path(dir_processed, "crimes_classificados.csv")
  padrao_ini <- data_fim - as.integer(fallback_dias)
  out <- stats::setNames(rep(padrao_ini, length(portais)), portais)

  if (!file.exists(arq_base)) {
    log_event("INFO", sprintf("[CHECKPOINT] Base consolidada ausente; usando janela padrao (%s a %s).",
                              padrao_ini, data_fim))
    return(out)
  }

  df_meta <- tryCatch(
    readr::read_csv(
      arq_base,
      col_select = dplyr::any_of(c("portal", "data_publicacao")),
      show_col_types = FALSE
    ),
    error = function(e) NULL
  )
  if (is.null(df_meta) || !all(c("portal", "data_publicacao") %in% names(df_meta))) {
    return(out)
  }

  df_meta$data_pub <- suppressWarnings(as.Date(df_meta$data_publicacao))
  df_meta <- df_meta[!is.na(df_meta$data_pub) & df_meta$data_pub <= data_fim, , drop = FALSE]

  for (p in portais) {
    datas_p <- df_meta$data_pub[df_meta$portal == p]
    if (length(datas_p) > 0L) {
      ult <- max(datas_p, na.rm = TRUE)
      ini_p <- min(data_fim, ult - as.integer(sobreposicao_dias))
      out[[p]] <- ini_p
      log_event("INFO", sprintf("[CHECKPOINT] %s: retomando de %s (ultima data na base: %s).",
                                p, format(ini_p, "%Y-%m-%d"), format(ult, "%Y-%m-%d")))
    } else {
      log_event("INFO", sprintf("[CHECKPOINT] %s: sem historico na base; usando %s.",
                                p, format(padrao_ini, "%Y-%m-%d")))
    }
  }
  out
}

registrar_log_coleta_csv <- function(portal, data_inicio, data_fim, df) {
  if (!is.data.frame(df) || nrow(df) == 0) return(invisible(NULL))
  log_entry <- tibble(
    timestamp   = Sys.time(),
    data_inicio = data_inicio,
    data_fim    = data_fim,
    portal      = portal,
    n_noticias  = nrow(df),
    n_violentos = sum(df$crime_violento, na.rm = TRUE)
  )
  log_path <- file.path(DIR_LOGS, "scraping_log.csv")
  tryCatch(
    readr::write_csv(log_entry, log_path, append = file.exists(log_path)),
    error = function(e) log_event("WARN", sprintf("Falha ao registrar scraping_log.csv: %s", e$message))
  )
}

calcular_subintervalos_faltantes <- function(portal,
                                             data_inicio,
                                             data_fim,
                                             dir_raw = NULL,
                                             dir_processed = NULL,
                                             sempre_recoletar_ultimos_dias = 1L) {
  data_inicio <- as.Date(data_inicio)
  data_fim    <- as.Date(data_fim)
  if (is.na(data_inicio) || is.na(data_fim) || data_inicio > data_fim) {
    return(tibble(inicio = as.Date(character()), fim = as.Date(character())))
  }

  if (is.null(dir_raw)) {
    dir_raw <- if (exists("DIR_RAW", inherits = TRUE)) DIR_RAW else file.path("data", "raw")
  }
  if (is.null(dir_processed)) {
    dir_processed <- if (exists("DIR_PROCESSED", inherits = TRUE)) DIR_PROCESSED else file.path("data", "processed")
  }

  dias_req <- seq(data_inicio, data_fim, by = "day")
  coberto  <- rep(FALSE, length(dias_req))

  # 1. Verifica intervalos ja concluidos em data/raw/ para este portal
  if (dir.exists(dir_raw)) {
    padrao_arq <- sprintf("^noticias_raw_%s_(\\d{8})_(\\d{8})\\.csv$", portal)
    arqs <- list.files(dir_raw, pattern = padrao_arq, full.names = TRUE)
    for (arq in arqs) {
      sz <- suppressWarnings(file.info(arq)$size)
      if (is.na(sz) || sz <= 100) next
      m <- stringr::str_match(basename(arq), padrao_arq)
      if (is.na(m[1, 1])) next
      d1_f <- suppressWarnings(as.Date(m[1, 2], format = "%Y%m%d"))
      d2_f <- suppressWarnings(as.Date(m[1, 3], format = "%Y%m%d"))
      if (!is.na(d1_f) && !is.na(d2_f) && d1_f <= d2_f) {
        coberto[dias_req >= d1_f & dias_req <= d2_f] <- TRUE
      }
    }
  }

  # 2. Complementa com dias ja presentes na base consolidada (caso data/raw/ tenha sido limpo)
  arq_base <- file.path(dir_processed, "crimes_classificados.csv")
  if (!all(coberto) && file.exists(arq_base)) {
    df_meta <- tryCatch(
      readr::read_csv(
        arq_base,
        col_select = dplyr::any_of(c("portal", "data_publicacao")),
        show_col_types = FALSE
      ),
      error = function(e) NULL
    )
    if (!is.null(df_meta) && all(c("portal", "data_publicacao") %in% names(df_meta))) {
      datas_p <- unique(stats::na.omit(suppressWarnings(as.Date(df_meta$data_publicacao[df_meta$portal == portal]))))
      if (length(datas_p) > 0L) {
        coberto[dias_req %in% datas_p] <- TRUE
      }
    }
  }

  # 3. Nunca pula dias muito recentes (hoje / ontem), que ainda recebem noticias novas
  if (!is.null(sempre_recoletar_ultimos_dias) && sempre_recoletar_ultimos_dias >= 0L) {
    corte_recente <- Sys.Date() - as.integer(sempre_recoletar_ultimos_dias)
    coberto[dias_req >= corte_recente] <- FALSE
  }

  dias_falt <- dias_req[!coberto]
  if (length(dias_falt) == 0L) {
    return(tibble(inicio = as.Date(character()), fim = as.Date(character())))
  }

  grupos <- cumsum(c(1L, diff(dias_falt) > 1L))
  tibble(dia = dias_falt, grp = grupos) %>%
    group_by(grp) %>%
    summarise(inicio = min(dia), fim = max(dia), .groups = "drop") %>%
    select(inicio, fim)
}

executar_coleta_portal <- function(portal,
                                   data_inicio,
                                   data_fim,
                                   registrar_log_csv = TRUE,
                                   pular_ja_coletados = FALSE) {
  coletor <- obter_coletor(portal)
  if (is.null(coletor)) {
    log_event("WARN", sprintf("Coletor '%s' nao encontrado, ignorando.", portal))
    return(tibble())
  }

  intervalos <- if (isTRUE(pular_ja_coletados)) {
    sub_ints <- calcular_subintervalos_faltantes(portal, data_inicio, data_fim, dir_raw = DIR_RAW)
    if (nrow(sub_ints) == 0L) {
      log_event("INFO", sprintf("[SKIP] [%s] Periodo %s a %s ja concluido anteriormente (nenhuma requisicao necessaria).",
                                portal, format(data_inicio, "%d/%m/%Y"), format(data_fim, "%d/%m/%Y")))
      return(tibble())
    }
    if (!(nrow(sub_ints) == 1L && sub_ints$inicio[1] == data_inicio && sub_ints$fim[1] == data_fim)) {
      resumo_sub <- paste(sprintf("%s a %s", format(sub_ints$inicio, "%d/%m/%Y"), format(sub_ints$fim, "%d/%m/%Y")), collapse = "; ")
      log_event("INFO", sprintf("[DELTA] [%s] Recortando coleta para %d sub-intervalo(s) faltante(s): %s",
                                portal, nrow(sub_ints), resumo_sub))
    }
    sub_ints
  } else {
    tibble(inicio = as.Date(data_inicio), fim = as.Date(data_fim))
  }

  coletados <- list()
  for (k in seq_len(nrow(intervalos))) {
    dt_i <- intervalos$inicio[k]
    dt_f <- intervalos$fim[k]

    log_event("INFO", sprintf("Iniciando scraping para %s (%s a %s)", portal,
                              format(dt_i, "%d/%m/%Y"),
                              format(dt_f, "%d/%m/%Y")))

    df <- tryCatch(
      coletor(dt_i, dt_f),
      error = function(e) {
        log_event("ERROR", sprintf("[%s] Falha na coleta: %s", portal, conditionMessage(e)))
        tibble()
      }
    )
    if (!is.data.frame(df) || nrow(df) == 0) next

    nome_arquivo <- sprintf("noticias_raw_%s_%s_%s.csv",
                            portal,
                            format(dt_i, "%Y%m%d"),
                            format(dt_f, "%Y%m%d"))
    caminho <- file.path(DIR_RAW, nome_arquivo)
    ok_salvo <- tryCatch({
      readr::write_csv(df, caminho)
      TRUE
    }, error = function(e) {
      log_event("ERROR", sprintf("[%s] Falha ao salvar CSV em %s: %s", portal, caminho, e$message))
      FALSE
    })
    if (ok_salvo) log_event("INFO", sprintf("[%s] Arquivo salvo em: %s", portal, caminho))

    if (isTRUE(registrar_log_csv)) {
      registrar_log_coleta_csv(portal, dt_i, dt_f, df)
    }
    coletados[[length(coletados) + 1L]] <- df
  }

  if (length(coletados) == 0L) return(tibble())
  dplyr::bind_rows(coletados)
}

rodar_scraping <- function(data_inicio = Sys.Date(),
                           data_fim    = Sys.Date(),
                           portais     = listar_coletores(),
                           paralelo    = get_bool_env("CRIMES_AM_PARALELO", TRUE),
                           pular_ja_coletados = get_bool_env("CRIMES_AM_PULAR_CONCLUIDOS", TRUE)) {

  data_fim <- as.Date(data_fim)
  if (length(portais) == 0) stop("Nenhum coletor registrado.")

  modo_auto <- is.character(data_inicio) && length(data_inicio) == 1L &&
    tolower(trimws(data_inicio)) == "auto"

  datas_inicio_por_portal <- if (modo_auto) {
    obter_checkpoint_portais(portais = portais, data_fim = data_fim)
  } else {
    stats::setNames(rep(as.Date(data_inicio), length(portais)), portais)
  }

  # No modo auto o checkpoint ja define o delta exato; nos demais respeita pular_ja_coletados
  pular_efetivo <- isTRUE(pular_ja_coletados) && !modo_auto

  usar_paralelo <- isTRUE(paralelo) &&
    length(portais) > 1L &&
    all(portais %in% PORTAIS_PADRAO_PARALELO) &&
    requireNamespace("callr", quietly = TRUE) &&
    file.exists("scripts/01_scraping.R")

  if (usar_paralelo) {
    log_event("INFO", sprintf("[PARALELO] Disparando %d portais simultaneamente: %s",
                              length(portais), paste(portais, collapse = ", ")))
    wd_atual <- getwd()
    libs_atuais <- .libPaths()

    workers <- stats::setNames(vector("list", length(portais)), portais)
    for (p in portais) {
      dt_ini_p <- datas_inicio_por_portal[[p]]
      workers[[p]] <- tryCatch(
        callr::r_bg(
          func = function(portal_name, dt_ini, dt_fim, dir_raw_override, dir_logs_override, pular_flag) {
            source("scripts/01_scraping.R", local = FALSE)
            if (!is.null(dir_raw_override) && nzchar(dir_raw_override)) {
              DIR_RAW <<- dir_raw_override
              if (!dir.exists(DIR_RAW)) dir.create(DIR_RAW, recursive = TRUE, showWarnings = FALSE)
            }
            if (!is.null(dir_logs_override) && nzchar(dir_logs_override)) {
              DIR_LOGS <<- dir_logs_override
              LOG_TEXTO <<- file.path(DIR_LOGS, "scraping.log")
              if (!dir.exists(DIR_LOGS)) dir.create(DIR_LOGS, recursive = TRUE, showWarnings = FALSE)
            }
            executar_coleta_portal(
              portal_name, dt_ini, dt_fim,
              registrar_log_csv = FALSE,
              pular_ja_coletados = pular_flag
            )
          },
          args = list(
            portal_name = p,
            dt_ini = dt_ini_p,
            dt_fim = data_fim,
            dir_raw_override = DIR_RAW,
            dir_logs_override = DIR_LOGS,
            pular_flag = pular_efetivo
          ),
          wd = wd_atual,
          libpath = libs_atuais,
          user_profile = FALSE,
          system_profile = FALSE,
          cmdargs = c("--no-save", "--no-restore", "--no-init-file"),
          supervise = TRUE
        ),
        error = function(e) {
          log_event("WARN", sprintf("[PARALELO] Falha ao iniciar worker para %s (%s); executando sequencialmente.",
                                    p, e$message))
          NULL
        }
      )
    }

    resultados <- lapply(portais, function(p) {
      dt_ini_p <- datas_inicio_por_portal[[p]]
      proc <- workers[[p]]
      if (is.null(proc)) {
        return(executar_coleta_portal(p, dt_ini_p, data_fim, registrar_log_csv = TRUE, pular_ja_coletados = pular_efetivo))
      }
      proc$wait()
      res <- tryCatch(
        proc$get_result(),
        error = function(e) {
          log_event("ERROR", sprintf("[PARALELO][%s] Worker falhou: %s", p, conditionMessage(e)))
          tibble()
        }
      )
      if (is.data.frame(res) && nrow(res) > 0) {
        registrar_log_coleta_csv(p, dt_ini_p, data_fim, res)
      }
      res
    })

    return(dplyr::bind_rows(resultados))
  }

  resultados <- purrr::map(portais, function(portal) {
    executar_coleta_portal(
      portal, datas_inicio_por_portal[[portal]], data_fim,
      registrar_log_csv = TRUE,
      pular_ja_coletados = pular_efetivo
    )
  })

  dplyr::bind_rows(resultados)
}
