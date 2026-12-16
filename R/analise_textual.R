############################################################
# analise_textual.R
# Funcoes de analise qualitativa e mineracao textual (PT-BR)
# Bigramas, TF-IDF discriminativo, Enquadramento e KWIC
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(tibble)
  library(purrr)
})

STOPWORDS_PT <- c(
  "a", "o", "as", "os", "um", "uma", "uns", "umas",
  "de", "do", "da", "dos", "das", "em", "no", "na", "nos", "nas",
  "por", "pelo", "pela", "pelos", "pelas", "para", "pra", "com", "sem",
  "sob", "sobre", "entre", "ate", "apos", "ante", "contra", "desde",
  "e", "ou", "mas", "porem", "que", "quem", "qual", "quais", "se", "ao", "aos",
  "como", "quando", "onde", "porque", "por que", "mais", "menos", "muito",
  "ja", "ainda", "tambem", "so", "apenas", "nao", "sim", "nem", "foi", "era",
  "ser", "sao", "esta", "estao", "ter", "tem", "tinha", "foram", "sera",
  "ele", "ela", "eles", "elas", "seu", "sua", "seus", "suas", "este", "esta",
  "esse", "essa", "isso", "isto", "aquele", "aquela", "aqui", "ali", "la",
  "dois", "duas", "tres", "quatro", "cinco", "anos", "ano", "dia", "dias",
  "vez", "vezes", "hoje", "ontem", "nesta", "neste", "nessa", "nesse",
  "segunda", "terca", "quarta", "quinta", "sexta", "sabado", "domingo"
)

STOPWORDS_GENERICOS_POLICIAL <- c(
  "manaus", "amazonas", "am", "policia", "policial", "policiais",
  "suspeito", "suspeitos", "homem", "mulher", "video", "veja", "saiba",
  "preso", "presa", "presos", "prende", "prendem", "pc", "pm", "pf"
)

normalizar_texto_qual <- function(x) {
  if (is.null(x) || length(x) == 0) return(character())
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- tolower(x)
  if (requireNamespace("stringi", quietly = TRUE)) {
    x <- stringi::stri_trans_general(x, "Latin-ASCII")
  } else {
    x <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  }
  x <- stringr::str_replace_all(x, "[^a-z0-9\\s]", " ")
  stringr::str_squish(x)
}

tokenizar_titulo <- function(texto_norm, remover_genericos = FALSE) {
  if (!nzchar(texto_norm)) return(character())
  toks <- unlist(strsplit(texto_norm, "\\s+"))
  toks <- toks[nchar(toks) >= 3 & !grepl("^[0-9]+$", toks)]
  sw <- if (isTRUE(remover_genericos)) c(STOPWORDS_PT, STOPWORDS_GENERICOS_POLICIAL) else STOPWORDS_PT
  toks[!toks %in% sw]
}

#' Extrair bigramas mais frequentes dos titulos
#' @export
extrair_bigramas <- function(titulos, top_n = 20, remover_genericos = TRUE) {
  if (is.null(titulos) || length(titulos) == 0) {
    return(tibble(bigrama = character(), n = integer(), pct = numeric()))
  }
  norm <- normalizar_texto_qual(titulos)
  sw <- if (isTRUE(remover_genericos)) c(STOPWORDS_PT, STOPWORDS_GENERICOS_POLICIAL) else STOPWORDS_PT

  pares <- unlist(lapply(norm, function(txt) {
    if (!nzchar(txt)) return(character())
    w <- unlist(strsplit(txt, "\\s+"))
    w <- w[nchar(w) >= 2 & !grepl("^[0-9]+$", w)]
    if (length(w) < 2) return(character())
    w1 <- w[-length(w)]
    w2 <- w[-1]
    keep <- !(w1 %in% sw) & !(w2 %in% sw) & (nchar(w1) >= 3 | nchar(w2) >= 3) & (w1 != w2)
    if (!any(keep)) return(character())
    paste(w1[keep], w2[keep])
  }), use.names = FALSE)

  if (length(pares) == 0) {
    return(tibble(bigrama = character(), n = integer(), pct = numeric()))
  }

  tibble(bigrama = pares) %>%
    count(bigrama, sort = TRUE) %>%
    slice_head(n = top_n) %>%
    mutate(pct = round(100 * n / length(titulos), 1))
}

#' Calcular termos discriminativos (TF-IDF) por grupo (portal ou categoria)
#' @export
calcular_tfidf_grupos <- function(df, col_grupo = "portal", top_n = 6, remover_genericos = TRUE) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(tibble(grupo = character(), termo = character(), n = integer(), tfidf = numeric()))
  }
  if (!all(c("titulo", col_grupo) %in% names(df))) {
    return(tibble(grupo = character(), termo = character(), n = integer(), tfidf = numeric()))
  }

  base <- df %>%
    transmute(
      grupo = as.character(.data[[col_grupo]]),
      titulo_norm = normalizar_texto_qual(titulo)
    ) %>%
    filter(!is.na(grupo), nzchar(grupo), nzchar(titulo_norm))

  if (nrow(base) == 0) {
    return(tibble(grupo = character(), termo = character(), n = integer(), tfidf = numeric()))
  }

  grupos_unicos <- unique(base$grupo)
  n_grupos <- length(grupos_unicos)
  if (n_grupos < 2) {
    return(tibble(grupo = character(), termo = character(), n = integer(), tfidf = numeric()))
  }

  tok_df <- map_dfr(grupos_unicos, function(g) {
    txts <- base$titulo_norm[base$grupo == g]
    toks <- unlist(lapply(txts, tokenizar_titulo, remover_genericos = remover_genericos), use.names = FALSE)
    if (length(toks) == 0) return(tibble())
    tibble(grupo = g, termo = toks) %>%
      count(grupo, termo, name = "n") %>%
      mutate(total_grupo = sum(n))
  })

  if (nrow(tok_df) == 0) {
    return(tibble(grupo = character(), termo = character(), n = integer(), tfidf = numeric()))
  }

  df_doc <- tok_df %>%
    group_by(termo) %>%
    summarise(n_grupos_termo = n_distinct(grupo), .groups = "drop")

  tok_df %>%
    left_join(df_doc, by = "termo") %>%
    filter(n >= 2) %>%
    mutate(
      tf = n / total_grupo,
      idf = log((n_grupos + 1) / (n_grupos_termo + 1)) + 1,
      tfidf = tf * idf
    ) %>%
    group_by(grupo) %>%
    slice_max(order_by = tfidf, n = top_n, with_ties = FALSE) %>%
    ungroup() %>%
    arrange(grupo, desc(tfidf)) %>%
    select(grupo, termo, n, tfidf)
}

#' Codificacao tematica qualitativa de violencia (Meio, Espaco e Enquadramento)
#' @export
classificar_enquadramento_violencia <- function(titulos) {
  norm <- normalizar_texto_qual(titulos)
  orig <- ifelse(is.na(titulos), "", as.character(titulos))

  meio <- dplyr::case_when(
    str_detect(norm, "\\b(tiro|tiros|baleado|baleada|arma de fogo|pistola|revolver|espingarda|fuzil|disparo|disparos)\\b") ~ "Arma de fogo",
    str_detect(norm, "\\b(faca|facada|facadas|esfaqueado|esfaqueada|tercado|tercadada|punhal|arma branca)\\b") ~ "Arma branca",
    str_detect(norm, "\\b(espancado|espancada|espancamento|agredido|agredida|soco|socos|chute|chutes|pauladas|pedradas|enforcado|estrangulada)\\b") ~ "Agressão física / objeto",
    str_detect(norm, "\\b(atropelado|atropelada|carro|moto|motocicleta|veiculo|caminhao|lancha|embarcacao)\\b") ~ "Veículo / embarcação",
    str_detect(norm, "\\b(droga|drogas|maconha|cocaina|skunk|oxi|entorpecente|entorpecentes)\\b") ~ "Entorpecentes",
    TRUE ~ "Não especificado"
  )

  espaco <- dplyr::case_when(
    str_detect(norm, "\\b(rio|solimoes|negro|embarcacao|barco|lancha|flutuante|porto|balsa|igarape|comunidade ribeirinha)\\b") ~ "Rio / embarcação (AM)",
    str_detect(norm, "\\b(casa|residencia|domicilio|apartamento|quarto|quintal|motel|familia|familiar|esposa|marido|companheira)\\b") ~ "Residência / doméstico",
    str_detect(norm, "\\b(presidio|prisao|penitenciaria|cela|detento|detentos|cadeia|unidade prisional)\\b") ~ "Sistema prisional",
    str_detect(norm, "\\b(loja|comercio|mercado|supermercado|posto|bar|restaurante|farmacia|banco|estabelecimento|estaleiro)\\b") ~ "Comércio / serviço",
    str_detect(norm, "\\b(rua|avenida|beco|ramal|estrada|rodovia|praca|parada|onibus|via publica|zona norte|zona leste|zona sul|zona oeste|centro)\\b") ~ "Via pública / zona urbana",
    TRUE ~ "Não especificado"
  )

  enquadramento <- dplyr::case_when(
    str_detect(orig, "VÍDEO|VIDEO|IMAGENS FORTES") |
      str_detect(norm, "\\b(brutal|brutalmente|choca|chocante|covardemente|cruel|horror|barbarie|flagra|flagrado)\\b") ~ "Sensacionalista / visual",
    str_detect(norm, "\\b(prende|prendem|preso|presa|operacao|apreende|apreensao|delegacia|inquerito|investigacao|indiciado|mandado|flagrante|pc am|pm|pf)\\b") ~ "Ação policial / institucional",
    TRUE ~ "Narrativa de ocorrência / vítima"
  )

  tibble(
    meio_instrumento = meio,
    espaco_territorio = espaco,
    enquadramento_midiatico = enquadramento
  )
}

#' Busca KWIC (Key Word In Context) com destaque seguro contra XSS
#' @export
buscar_kwic <- function(df, termo) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(tibble())
  termo_clean <- trimws(if (is.null(termo)) "" else as.character(termo))
  if (!nzchar(termo_clean) || !"titulo" %in% names(df)) return(tibble())

  termo_norm <- normalizar_texto_qual(termo_clean)
  if (!nzchar(termo_norm)) return(tibble())

  hits <- df %>%
    mutate(.tit_norm = normalizar_texto_qual(titulo)) %>%
    filter(stringr::str_detect(.tit_norm, stringr::fixed(termo_norm)))

  if (nrow(hits) == 0) return(tibble())

  # Escapa HTML e aplica <mark> apenas sobre o termo pesquisado (case-insensitive)
  termo_regex <- stringr::str_replace_all(termo_clean, "([\\\\.^$|()*+?\\[\\]{}])", "\\\\\\1")
  tit_esc <- htmltools::htmlEscape(hits$titulo)
  trecho_hl <- stringr::str_replace_all(
    tit_esc,
    stringr::regex(termo_regex, ignore_case = TRUE),
    function(m) paste0("<mark style='background:#FEF08A; color:#0F172A; padding:1px 3px; border-radius:3px;'>", m, "</mark>")
  )

  url_col <- if ("url" %in% names(hits)) hits$url else rep(NA_character_, nrow(hits))
  valido  <- !is.na(url_col) & grepl("^https?://", trimws(as.character(url_col)), ignore.case = TRUE)
  link_html <- ifelse(
    valido,
    sprintf(
      "<a class='news-link' href='%s' target='_blank' rel='noopener noreferrer'>Abrir ↗</a>",
      htmltools::htmlEscape(trimws(as.character(url_col)), attribute = TRUE)
    ),
    "—"
  )

  hits %>%
    transmute(
      Data = if ("data_pub" %in% names(.)) data_pub else data_publicacao,
      Portal = portal,
      Categoria = if ("categoria" %in% names(.)) categoria else "Geral",
      `Manchete (KWIC)` = trecho_hl,
      Fonte = link_html
    ) %>%
    arrange(desc(Data))
}
