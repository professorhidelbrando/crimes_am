############################################################
# Funções utilitárias de classificação e enriquecimento
# Versão vetorizada de alta performance (compatível com testes)
# Compartilhadas entre scripts do pipeline e testes
############################################################

suppressPackageStartupMessages({
  library(stringr)
  library(purrr)
  library(dplyr)
})

`%||%` <- function(x, y) if (is.null(x)) y else x

remover_acentos <- function(texto) {
  if (requireNamespace("stringi", quietly = TRUE)) {
    return(stringi::stri_trans_general(texto, "Latin-ASCII"))
  }
  suppressWarnings(iconv(texto, from = "", to = "ASCII//TRANSLIT"))
}

normalizar_texto <- function(texto) {
  if (is.null(texto) || length(texto) == 0) return(character(0))
  texto <- as.character(texto)
  texto[is.na(texto)] <- ""
  texto <- tolower(texto)
  texto <- remover_acentos(texto)
  stringr::str_trim(texto)
}

extrair_genero_vec <- function(titulos) {
  txt <- normalizar_texto(titulos)
  dplyr::case_when(
    str_detect(txt, "\\b(mulher|menina|garota|moca|idosa|mae|filha|esposa|namorada|companheira)\\b") ~ "feminino",
    str_detect(txt, "\\b(homem|menino|rapaz|garoto|idoso|pai|filho|marido|namorado|companheiro)\\b") ~ "masculino",
    TRUE ~ "indefinido"
  )
}

extrair_genero <- function(titulo) {
  if (is.null(titulo) || length(titulo) == 0) return("indefinido")
  extrair_genero_vec(titulo)[1]
}

extrair_idade_vec <- function(titulos) {
  if (is.null(titulos) || length(titulos) == 0) return(integer(0))
  txt <- str_to_lower(ifelse(is.na(titulos), "", as.character(titulos)))
  m <- str_match(txt, "([0-9]{1,2})\\s*anos")
  suppressWarnings(as.integer(m[, 2]))
}

extrair_idade <- function(titulo) {
  if (is.null(titulo) || length(titulo) == 0) return(NA_integer_)
  extrair_idade_vec(titulo)[1]
}

classificar_faixa_etaria_vec <- function(idades) {
  dplyr::case_when(
    is.na(idades) ~ "idade não informada",
    idades <= 11  ~ "0-11 (criança)",
    idades <= 17  ~ "12-17 (adolescente)",
    idades <= 29  ~ "18-29 (jovem)",
    idades <= 59  ~ "30-59 (adulto)",
    TRUE          ~ "60+ (idoso)"
  )
}

classificar_faixa_etaria <- function(idade) {
  if (is.null(idade) || length(idade) == 0) return("idade não informada")
  classificar_faixa_etaria_vec(idade)[1]
}

#' Classificacao vetorizada de alta performance para um vetor de titulos
classificar_crimes_vec <- function(titulos) {
  n <- length(titulos)
  if (n == 0) {
    return(tibble::tibble(
      categoria = character(),
      tipo_principal = character(),
      tipo_detalhado = character(),
      gravidade = character()
    ))
  }

  orig_low <- tolower(ifelse(is.na(titulos), "", as.character(titulos)))
  txt <- normalizar_texto(titulos)

  # Flags pre-computadas em C (PCRE2 vetorizado)
  is_tent_hom_excl <- str_detect(txt, "tentativa de homicidio|tentou matar|tentou assassinar|tentativa de morte|latrocinio|roubo seguido de morte|roubo seguido morte|roubo com morte")
  is_letal_base    <- str_detect(txt, "homicidio|feminicidio|chacina|massacre|assassin|executado|execucao|morto|morte|matou|matar") & !is_tent_hom_excl
  is_feminicidio   <- is_letal_base & str_detect(txt, "feminicidio|mulher morta|esposa morta|namorada morta|companheira morta")
  is_chacina       <- is_letal_base & !is_feminicidio & str_detect(txt, "chacina|massacre|multiplos mortos|varios mortos")
  is_acerto_letal  <- is_letal_base & !is_feminicidio & !is_chacina & str_detect(txt, "acerto de contas|rixa|pistoleiros")
  is_homicidio     <- is_letal_base & !is_feminicidio & !is_chacina & !is_acerto_letal

  is_tent_hom      <- str_detect(txt, "tentativa de homicidio|tentou matar|tentou assassinar|tentativa de morte|\\b(baleado|baleada|baleados|baleadas|tiroteio)\\b|troca de tiros")

  is_tent_est      <- str_detect(txt, "tentativa de estupro|tentou estuprar")
  is_est_base      <- str_detect(txt, "\\b(estupro|estuprar|estuprada|estuprado|estuprando|estuprador)\\b|violencia sexual") & !is_tent_est
  is_est_vuln      <- is_est_base & str_detect(txt, "\\b(crianca|criancas|menor|menores|adolescente|adolescentes|menina|menino|filha|filho|vulneravel)\\b")
  is_estupro       <- is_est_base & !is_est_vuln
  is_abuso_sex     <- str_detect(txt, "abuso sexual|\\b(abusada|abusado|abusador|abusar|pedofilia)\\b|importunacao sexual|partes intimas|ato libidinoso")

  is_domestica     <- str_detect(txt, "violencia domestica|maria da penha|medida protetiva") |
    (str_detect(txt, "\\b(esposa|marido|companheiro|companheira|namorado|namorada|ex-marido|ex-esposa|ex-companheiro|ex-companheira|ex-namorado|ex-namorada)\\b") &
       str_detect(txt, "agred|bateu|bater|soco|socos|tapas|ameac"))

  is_latrocinio    <- str_detect(txt, "latrocinio|roubo seguido de morte|roubo seguido morte|roubo com morte")
  is_roubo_armado  <- str_detect(txt, "roubo.*arma|assalto armado|roubo com arma|roubo a tiros")
  is_roubo         <- str_detect(txt, "\\b(assalto|assaltos|roubo|roubos|saidinha|arrastao)\\b")

  is_esfaqueamento <- str_detect(txt, "\\b(esfaqueado|esfaqueada|facada|facadas)\\b") | str_detect(orig_low, "\\bfaca\\b")
  is_espancamento  <- str_detect(txt, "\\b(espancado|espancada|espancamento|apedrejado|apedrejada)\\b")
  is_agressao_obj  <- str_detect(txt, "agredido com|atingido com|batido com|objeto contundente")

  is_sequestro     <- str_detect(txt, "\\b(sequestro|sequestrada|sequestrado)\\b|carcere privado")
  is_trafico       <- str_detect(txt, "\\b(trafico|traficante|traficantes|faccao|faccoes|cv|pcc|droga|drogas|maconha|cocaina|skunk|oxi|crack|entorpecente|entorpecentes)\\b|comando vermelho|primeiro comando|boca de fumo")
  is_acerto_ctx    <- str_detect(txt, "acerto de contas|\\brixa\\b|pistoleiros")

  # Codigo de regra prioritaria (ordem identica a versao escalar)
  regra <- dplyr::case_when(
    is_feminicidio   ~ 1L,
    is_chacina       ~ 2L,
    is_acerto_letal  ~ 3L,
    is_homicidio     ~ 4L,
    is_tent_hom      ~ 5L,
    is_est_vuln      ~ 6L,
    is_estupro       ~ 7L,
    is_tent_est      ~ 8L,
    is_abuso_sex     ~ 9L,
    is_domestica     ~ 10L,
    is_latrocinio    ~ 11L,
    is_roubo_armado  ~ 12L,
    is_roubo         ~ 13L,
    is_esfaqueamento ~ 14L,
    is_espancamento  ~ 15L,
    is_agressao_obj  ~ 16L,
    is_sequestro     ~ 17L,
    is_trafico       ~ 18L,
    is_acerto_ctx    ~ 19L,
    TRUE             ~ 20L
  )

  lut_cat <- c(
    "Crime Letal Violento", "Crime Letal Violento", "Violência Letal Contextual",
    "Crime Letal Violento", "Crime Letal Violento", "Violência Sexual",
    "Violência Sexual", "Violência Sexual", "Violência Sexual",
    "Violência Doméstica", "Roubo Violento", "Roubo Violento",
    "Roubo Violento", "Lesão Corporal Grave", "Lesão Corporal Grave",
    "Lesão Corporal Grave", "Privação de Liberdade", "Crime Organizado",
    "Violência Letal Contextual", "Outros"
  )
  lut_tipo <- c(
    "Feminicídio", "Chacina", "Acerto de Contas",
    "Homicídio", "Tentativa de Homicídio", "Estupro de Vulnerável",
    "Estupro", "Tentativa de Estupro", "Abuso Sexual",
    "Agressão Doméstica", "Latrocínio", "Roubo à Mão Armada",
    "Roubo/Assalto", "Esfaqueamento", "Espancamento",
    "Agressão com Objeto", "Sequestro/Cárcere Privado", "Tráfico de Drogas/Facções",
    "Acerto de Contas", "Não classificado com precisão"
  )
  lut_det <- c(
    "Homicídio com contexto doméstico/familiar", "Homicídio múltiplo", "Execução por disputa/vingança",
    "Homicídio consumado", "Homicídio tentado / disparo de arma de fogo", "Estupro de criança/adolescente",
    "Estupro consumado", "Estupro tentado", "Abuso ou importunação sexual",
    "Violência doméstica / descumprimento de medida protetiva", "Roubo seguido de morte", "Roubo com uso de arma de fogo",
    "Roubo/assalto com confronto", "Lesão com instrumento cortante", "Lesão com agressão física grave",
    "Lesão com instrumento contundente", "Privação de liberdade com restrição", "Tráfico / apreensão de drogas ou facção criminosa",
    "Execução por disputa/vingança", "Requer análise manual"
  )
  lut_grav <- c(
    "extrema", "extrema", "extrema",
    "extrema", "muito alta", "extrema",
    "extrema", "muito alta", "muito alta",
    "alta", "extrema", "muito alta",
    "alta", "alta", "alta",
    "alta", "muito alta", "alta",
    "extrema", "indefinida"
  )

  tibble::tibble(
    categoria      = lut_cat[regra],
    tipo_principal = lut_tipo[regra],
    tipo_detalhado = lut_det[regra],
    gravidade      = lut_grav[regra]
  )
}

# Wrapper escalar (100% compativel com testes e chamadas legadas)
classificar_crime_completo <- function(titulo) {
  res <- classificar_crimes_vec(titulo %||% "")
  list(
    categoria      = res$categoria[1],
    tipo_principal = res$tipo_principal[1],
    tipo_detalhado = res$tipo_detalhado[1],
    gravidade      = res$gravidade[1]
  )
}

eh_crime_violento_v2 <- function(titulos) {
  classificar_crimes_vec(titulos)$categoria != "Outros"
}

aplicar_classificacao_completa <- function(df_noticias) {
  cls <- classificar_crimes_vec(df_noticias$titulo)
  df_noticias %>%
    dplyr::mutate(
      categoria      = cls$categoria,
      tipo_principal = cls$tipo_principal,
      tipo_detalhado = cls$tipo_detalhado,
      gravidade      = cls$gravidade
    )
}

# ============================================================
# Enriquecimento territorial (Manaus / Zonas e Interior do AM)
# ============================================================

extrair_zona_manaus_vec <- function(titulos) {
  n <- length(titulos)
  if (n == 0L) return(character(0))
  txt <- normalizar_texto(titulos)
  out <- rep("Não informado", n)
  zonas_def <- c(
    "Zona Norte"   = "\\bzona norte\\b",
    "Zona Leste"   = "\\bzona leste\\b",
    "Zona Sul"     = "\\bzona sul\\b",
    "Zona Oeste"   = "\\bzona oeste\\b",
    "Centro-Sul"   = "\\bcentro[ -]sul\\b",
    "Centro-Oeste" = "\\bcentro[ -]oeste\\b",
    "Centro"       = "\\bcentro de manaus\\b|\\bno centro\\b"
  )
  for (nm in names(zonas_def)) {
    hit <- (out == "Não informado") & grepl(zonas_def[[nm]], txt, perl = TRUE)
    if (any(hit)) out[hit] <- nm
  }
  out
}

extrair_municipio_am_vec <- function(titulos) {
  n <- length(titulos)
  if (n == 0L) return(character(0))
  txt <- normalizar_texto(titulos)
  out <- rep("Não informado", n)

  municipios_def <- c(
    "Manacapuru"               = "\\bmanacapuru\\b",
    "Parintins"                = "\\bparintins\\b",
    "Itacoatiara"              = "\\bitacoatiara\\b",
    "Tefé"                     = "\\btefe\\b",
    "Coari"                    = "\\bcoari\\b",
    "Tabatinga"                = "\\btabatinga\\b",
    "Maués"                    = "\\bmaues\\b",
    "Humaitá"                  = "\\bhumaita\\b",
    "Iranduba"                 = "\\biranduba\\b",
    "Presidente Figueiredo"    = "\\bpresidente figueiredo\\b",
    "Rio Preto da Eva"         = "\\brio preto da eva\\b",
    "Autazes"                  = "\\bautazes\\b",
    "Borba"                    = "\\bborba\\b",
    "Lábrea"                   = "\\blabrea\\b",
    "Boca do Acre"             = "\\bboca do acre\\b",
    "Eirunepé"                 = "\\beirunepe\\b",
    "São Gabriel da Cachoeira" = "\\bsao gabriel da cachoeira\\b",
    "Atalaia do Norte"         = "\\batalaia do norte\\b",
    "Benjamin Constant"        = "\\bbenjamin constant\\b",
    "Careiro"                  = "\\bcareiro\\b",
    "Novo Airão"               = "\\bnovo airao\\b",
    "Manicoré"                 = "\\bmanicore\\b",
    "Barcelos"                 = "\\bbarcelos\\b",
    "Fonte Boa"                = "\\bfonte boa\\b",
    "Carauari"                 = "\\bcarauari\\b",
    "Apuí"                     = "\\bapui\\b",
    "Nova Olinda do Norte"     = "\\bnova olinda do norte\\b"
  )

  for (nm in names(municipios_def)) {
    hit <- (out == "Não informado") & grepl(municipios_def[[nm]], txt, perl = TRUE)
    if (any(hit)) out[hit] <- nm
  }

  hit_manaus <- (out == "Não informado") &
    grepl("\\bmanaus\\b|\\bzona (norte|leste|sul|oeste)\\b|\\bcentro[ -](sul|oeste)\\b", txt, perl = TRUE)
  if (any(hit_manaus)) out[hit_manaus] <- "Manaus"

  hit_int <- (out == "Não informado") &
    grepl("\\binterior do am\\b|\\binterior do amazonas\\b", txt, perl = TRUE)
  if (any(hit_int)) out[hit_int] <- "Interior (não especificado)"

  out
}

# ============================================================
# Deduplicação cross-portal (notícias x ocorrências únicas)
# Agrupa manchetes muito semelhantes de portais distintos em
# janela temporal de +-janela_dias via similaridade de Jaccard.
# ============================================================

identificar_duplicatas_cross_portal <- function(df, janela_dias = 1L, limiar_jaccard = 0.45) {
  n <- nrow(df)
  if (n == 0L) {
    return(df %>% dplyr::mutate(
      grupo_evento = character(0),
      possivel_duplicata_cross_portal = logical(0)
    ))
  }

  stops <- c(
    "para", "pelo", "pela", "pelos", "pelas", "com", "sem", "apos", "ante",
    "sobre", "entre", "contra", "durante", "esta", "este", "esse", "essa",
    "isso", "aqui", "onde", "como", "mais", "menos", "muito", "pode", "sao",
    "foi", "eram", "sera", "tem", "tinha", "foram", "manaus", "amazonas",
    "policia", "civil", "militar", "homem", "mulher", "jovem", "preso", "presa",
    "zona", "norte", "leste", "sul", "oeste", "bairro", "centro", "video",
    "veja", "saiba", "quem", "anos", "apos", "dias", "noite", "manha", "tarde"
  )

  txt_norm <- gsub("[^a-z0-9 ]+", " ", normalizar_texto(df$titulo))
  tokens_list <- lapply(strsplit(txt_norm, "\\s+"), function(w) {
    w <- w[nchar(w) >= 4L & !(w %in% stops)]
    unique(w)
  })

  datas <- suppressWarnings(as.Date(df$data_publicacao))
  portais <- as.character(df$portal)

  # Union-Find (Disjoint Set) simples e rapido
  parent <- seq_len(n)
  find_root <- function(i) {
    while (parent[i] != i) {
      parent[i] <<- parent[parent[i]]
      i <- parent[i]
    }
    i
  }
  union_nodes <- function(i, j) {
    ri <- find_root(i)
    rj <- find_root(j)
    if (ri != rj) {
      if (ri < rj) parent[rj] <<- ri else parent[ri] <<- rj
    }
  }

  # Agrupa indices por data para comparar apenas janela +-janela_dias
  valid_idx <- which(!is.na(datas))
  if (length(valid_idx) > 1L) {
    ord <- valid_idx[order(datas[valid_idx])]
    datas_ord <- as.integer(datas[ord])
    m <- length(ord)

    for (pos_i in seq_len(m - 1L)) {
      i <- ord[pos_i]
      ti <- tokens_list[[i]]
      if (length(ti) < 3L) next
      di <- datas_ord[pos_i]
      pi <- portais[i]

      pos_j <- pos_i + 1L
      while (pos_j <= m && (datas_ord[pos_j] - di) <= janela_dias) {
        j <- ord[pos_j]
        if (!identical(pi, portais[j])) {
          tj <- tokens_list[[j]]
          if (length(tj) >= 3L) {
            inter <- length(intersect(ti, tj))
            if (inter >= 3L) {
              uni <- length(ti) + length(tj) - inter
              if (uni > 0L && (inter / uni) >= limiar_jaccard) {
                union_nodes(i, j)
              }
            }
          }
        }
        pos_j <- pos_j + 1L
      }
    }
  }

  roots <- vapply(seq_len(n), find_root, integer(1))
  cluster_ids <- match(roots, unique(roots))
  grupo_evento <- sprintf("EVT_%05d", cluster_ids)
  duplicata <- duplicated(cluster_ids)

  df %>%
    dplyr::mutate(
      grupo_evento = grupo_evento,
      possivel_duplicata_cross_portal = duplicata
    )
}
