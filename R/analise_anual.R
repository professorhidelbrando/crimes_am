############################################################
# R/analise_anual.R
# Analise longitudinal ano a ano (2015-2026), coortes balanceadas,
# marcos de entrada dos portais, YoY, CAGR e Mann-Kendall / Sen
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(lubridate)
})

COORTES_ANUAIS <- list(
  todos = list(
    id        = "todos",
    label     = "Todos os portais (série completa 2015–2026)",
    portais   = NULL,
    ano_min   = 2016L,
    descricao = "Inclui todos os portais disponíveis; considere os marcos de entrada de cada portal ao interpretar degraus absolutos."
  ),
  longa_2017 = list(
    id        = "longa_2017",
    label     = "Coorte Longa Balanceada (2017–2026 · A Crítica + D24AM)",
    portais   = c("acritica", "d24am"),
    ano_min   = 2017L,
    descricao = "Painel balanceado de 10 anos com os 2 portais presentes em toda a década (elimina viés de entrada do Em Tempo e G1)."
  ),
  multiportal_2022 = list(
    id        = "multiportal_2022",
    label     = "Coorte Multiportal Balanceada (2022–2026 · 3 Portais WP)",
    portais   = c("acritica", "d24am", "emtempo"),
    ano_min   = 2022L,
    descricao = "Painel balanceado de 5 anos com os 3 principais portais policiais locais (A Crítica, D24AM e Em Tempo)."
  )
)

PORTAL_ROTULOS <- c(
  acritica    = "A Crítica",
  d24am       = "D24AM",
  emtempo     = "Em Tempo",
  g1_amazonas = "G1 Amazonas"
)

rotulo_portal <- function(p) {
  ifelse(p %in% names(PORTAL_ROTULOS), unname(PORTAL_ROTULOS[p]), as.character(p))
}

#' Calcula dinamicamente os marcos de entrada de cada portal na base
#'
#' Identifica a primeira data registrada e o primeiro ano de serie continua
#' (>= limiar_continuo noticias no ano) para anotar nos graficos longitudinais.
obter_marcos_entrada_portais <- function(df, limiar_continuo = 50L) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(tibble(
      portal = character(), portal_label = character(),
      primeira_data = as.Date(character()), ano_primeiro_registro = integer(),
      ano_inicio_continuo = integer(), total_noticias = integer(),
      rotulo_marco = character()
    ))
  }

  dt_col <- if ("data_pub" %in% names(df)) df$data_pub else df$data_publicacao
  df_w <- tibble(
    portal = as.character(df$portal),
    dt     = suppressWarnings(as.Date(dt_col))
  ) %>%
    filter(!is.na(portal), nzchar(portal), !is.na(dt)) %>%
    mutate(ano = as.integer(year(dt)))

  if (nrow(df_w) == 0) return(tibble())

  cont_ano <- df_w %>%
    count(portal, ano, name = "n_ano")

  marcos <- df_w %>%
    group_by(portal) %>%
    summarise(
      primeira_data         = min(dt, na.rm = TRUE),
      ano_primeiro_registro = as.integer(min(ano, na.rm = TRUE)),
      total_noticias        = n(),
      .groups               = "drop"
    ) %>%
    left_join(
      cont_ano %>%
        filter(n_ano >= limiar_continuo) %>%
        group_by(portal) %>%
        summarise(ano_inicio_continuo = as.integer(min(ano)), .groups = "drop"),
      by = "portal"
    ) %>%
    mutate(
      ano_inicio_continuo = coalesce(ano_inicio_continuo, ano_primeiro_registro),
      portal_label        = rotulo_portal(portal),
      rotulo_marco        = sprintf("Entrada %s (%s)", portal_label, format(primeira_data, "%m/%Y"))
    ) %>%
    arrange(ano_inicio_continuo, primeira_data)

  marcos
}

#' Filtra a base segundo a coorte balanceada escolhida e opcao de eventos unicos
filtrar_base_coorte <- function(df,
                                coorte = "longa_2017",
                                apenas_violentos = TRUE,
                                eventos_unicos = FALSE) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(tibble())

  dt_col <- if ("data_pub" %in% names(df)) df$data_pub else df$data_publicacao
  out <- df %>%
    mutate(
      .dt_anual = suppressWarnings(as.Date(dt_col)),
      .ano      = as.integer(year(.dt_anual)),
      .mes      = as.integer(month(.dt_anual))
    ) %>%
    filter(!is.na(.dt_anual))

  cfg <- COORTES_ANUAIS[[coorte]] %||% COORTES_ANUAIS$todos
  if (!is.null(cfg$portais)) {
    out <- out %>% filter(portal %in% cfg$portais)
  }
  if (!is.null(cfg$ano_min)) {
    out <- out %>% filter(.ano >= cfg$ano_min)
  }
  if (isTRUE(apenas_violentos) && "crime_violento" %in% names(out)) {
    out <- out %>% filter(crime_violento == TRUE)
  }
  if (isTRUE(eventos_unicos) && "possivel_duplicata_cross_portal" %in% names(out)) {
    out <- out %>% filter(is.na(possivel_duplicata_cross_portal) | !possivel_duplicata_cross_portal)
  }
  out
}

#' Teste nao-parametrico de Mann-Kendall + inclinacao de Sen (Theil-Sen)
#'
#' Implementacao pura em R (zero dependencias externas) para detectar
#' tendencia monotonica em series anuais.
testar_tendencia_mann_kendall <- function(y, x = seq_along(y)) {
  ok <- !is.na(y) & !is.na(x)
  y <- as.numeric(y[ok])
  x <- as.numeric(x[ok])
  n <- length(y)

  if (n < 4L) {
    return(list(
      n = n, tau = NA_real_, p_valor = NA_real_,
      inclinacao_sen = NA_real_, direcao = "Série insuficiente (<4 anos)",
      significativo = FALSE
    ))
  }

  # Estatistica S de Mann-Kendall e inclinacoes de Theil-Sen
  S <- 0
  slopes <- numeric(0)
  for (i in seq_len(n - 1L)) {
    for (j in (i + 1L):n) {
      diff_y <- y[j] - y[i]
      if (diff_y > 0) S <- S + 1 else if (diff_y < 0) S <- S - 1
      if (x[j] != x[i]) slopes <- c(slopes, diff_y / (x[j] - x[i]))
    }
  }

  # Variancia corrigida para empates (ties)
  ties <- table(y)
  tie_corr <- sum(ties * (ties - 1) * (2 * ties + 5))
  var_S <- (n * (n - 1) * (2 * n + 5) - tie_corr) / 18

  Z <- if (var_S <= 0) {
    0
  } else if (S > 0) {
    (S - 1) / sqrt(var_S)
  } else if (S < 0) {
    (S + 1) / sqrt(var_S)
  } else {
    0
  }

  p_val <- 2 * stats::pnorm(-abs(Z))
  tau   <- S / (n * (n - 1) / 2)
  sen   <- if (length(slopes) > 0) stats::median(slopes) else NA_real_

  sig <- !is.na(p_val) && p_val < 0.05
  direcao <- if (!sig) {
    "Estável / sem tendência significativa (p ≥ 0,05)"
  } else if (tau > 0) {
    "Tendência significativa de ALTA (p < 0,05)"
  } else {
    "Tendência significativa de QUEDA (p < 0,05)"
  }

  list(
    n              = n,
    tau            = round(tau, 3),
    p_valor        = round(p_val, 4),
    inclinacao_sen = round(sen, 1),
    direcao        = direcao,
    significativo  = sig
  )
}

#' Calcula evolucao anual completa: volume, letais, letalidade %, YoY % e CAGR
calcular_evolucao_anual <- function(df,
                                    coorte = "longa_2017",
                                    apenas_violentos = TRUE,
                                    eventos_unicos = FALSE) {
  base <- filtrar_base_coorte(df, coorte = coorte, apenas_violentos = apenas_violentos, eventos_unicos = eventos_unicos)
  if (nrow(base) == 0) {
    return(list(tabela = tibble(), cagr_pct = NA_real_, tendencia = testar_tendencia_mann_kendall(numeric(0))))
  }

  tab <- base %>%
    group_by(ano = .ano) %>%
    summarise(
      total          = n(),
      letais         = sum(categoria == "Crime Letal Violento", na.rm = TRUE),
      portais_ativos = n_distinct(portal),
      meses_ativos   = n_distinct(.mes),
      .groups        = "drop"
    ) %>%
    arrange(ano) %>%
    mutate(
      media_mensal    = round(total / pmax(meses_ativos, 1L), 1),
      media_por_portal = round(total / pmax(portais_ativos, 1L), 1),
      letalidade_pct  = round(100 * letais / pmax(total, 1L), 1),
      yoy_pct         = round(100 * (total - lag(total)) / lag(total), 1),
      yoy_letais_pct  = round(100 * (letais - lag(letais)) / lag(letais), 1)
    )

  # CAGR entre primeiro e ultimo ano completo (>= 10 meses)
  comp <- tab %>% filter(meses_ativos >= 10L)
  cagr <- if (nrow(comp) >= 2L && comp$total[1] > 0) {
    n_span <- comp$ano[nrow(comp)] - comp$ano[1]
    if (n_span > 0) round(100 * ((comp$total[nrow(comp)] / comp$total[1]) ^ (1 / n_span) - 1), 1) else NA_real_
  } else {
    NA_real_
  }

  tend <- testar_tendencia_mann_kendall(comp$total, comp$ano)

  list(tabela = tab, cagr_pct = cagr, tendencia = tend)
}

#' Calcula matriz sazonal Ano x Mes (Jan-Dez) para curvas sobrepostas
calcular_sazonalidade_anual <- function(df,
                                        coorte = "longa_2017",
                                        apenas_violentos = TRUE,
                                        eventos_unicos = FALSE) {
  base <- filtrar_base_coorte(df, coorte = coorte, apenas_violentos = apenas_violentos, eventos_unicos = eventos_unicos)
  if (nrow(base) == 0) return(tibble())

  meses_lbl <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")
  base %>%
    count(ano = .ano, mes = .mes, name = "n") %>%
    mutate(mes_lbl = factor(meses_lbl[mes], levels = meses_lbl)) %>%
    arrange(ano, mes)
}

#' Calcula evolucao percentual da composicao de categorias ano a ano
calcular_composicao_anual <- function(df,
                                      coorte = "longa_2017",
                                      eventos_unicos = FALSE) {
  base <- filtrar_base_coorte(df, coorte = coorte, apenas_violentos = TRUE, eventos_unicos = eventos_unicos)
  if (nrow(base) == 0) return(tibble())

  base %>%
    count(ano = .ano, categoria, name = "n") %>%
    group_by(ano) %>%
    mutate(pct = round(100 * n / sum(n), 1)) %>%
    ungroup() %>%
    arrange(ano, desc(n))
}

#' Calcula evolucao territorial ano a ano (Manaus vs Interior do AM)
calcular_territorio_anual <- function(df,
                                      coorte = "longa_2017",
                                      eventos_unicos = FALSE) {
  base <- filtrar_base_coorte(df, coorte = coorte, apenas_violentos = TRUE, eventos_unicos = eventos_unicos)
  if (nrow(base) == 0 || !("municipio_am" %in% names(base))) return(tibble())

  base %>%
    filter(!is.na(municipio_am), municipio_am != "Não informado") %>%
    mutate(
      regiao = ifelse(municipio_am == "Manaus", "Capital (Manaus)", "Interior do Amazonas")
    ) %>%
    count(ano = .ano, regiao, name = "n") %>%
    group_by(ano) %>%
    mutate(pct = round(100 * n / sum(n), 1)) %>%
    ungroup() %>%
    arrange(ano, regiao)
}
