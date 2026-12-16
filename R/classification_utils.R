############################################################
# Funções utilitárias de classificação e enriquecimento
# Compartilhadas entre scripts do pipeline e testes
############################################################

suppressPackageStartupMessages({
  library(stringr)
  library(purrr)
})

`%||%` <- function(x, y) if (is.null(x)) y else x

remover_acentos <- function(texto) {
  if (requireNamespace("stringi", quietly = TRUE)) {
    return(stringi::stri_trans_general(texto, "Latin-ASCII"))
  }
  suppressWarnings(iconv(texto, from = "", to = "ASCII//TRANSLIT"))
}

normalizar_texto <- function(texto) {
  if (is.null(texto)) return("")
  texto <- as.character(texto)
  texto[is.na(texto)] <- ""
  texto <- tolower(texto)
  texto <- remover_acentos(texto)
  stringr::str_trim(texto)
}

extrair_genero <- function(titulo) {
  txt <- normalizar_texto(titulo)
  if (str_detect(txt, "\\b(mulher|menina|garota|moca|idosa|mae|filha|esposa|namorada|companheira)\\b")) return("feminino")
  if (str_detect(txt, "\\b(homem|menino|rapaz|garoto|idoso|pai|filho|marido|namorado|companheiro)\\b")) return("masculino")
  "indefinido"
}

extrair_idade <- function(titulo) {
  txt <- str_to_lower(titulo %||% "")
  m <- str_match(txt, "([0-9]{1,2})\\s*anos")
  if (is.na(m[2])) return(NA_integer_)
  as.integer(m[2])
}

classificar_faixa_etaria <- function(idade) {
  if (is.na(idade)) return("idade não informada")
  if (idade <= 11) return("0-11 (criança)")
  if (idade <= 17) return("12-17 (adolescente)")
  if (idade <= 29) return("18-29 (jovem)")
  if (idade <= 59) return("30-59 (adulto)")
  "60+ (idoso)"
}

classificar_crime_completo <- function(titulo) {
  txt <- normalizar_texto(titulo)

  # ===== CRIMES LETAIS =====
  if (str_detect(txt, "homicidio|feminicidio|chacina|massacre|assassin|executado|execucao|morto|morte|matou|matar") &&
      !str_detect(txt, "tentativa de homicidio|tentou matar|tentou assassinar|tentativa de morte|latrocinio|roubo seguido de morte|roubo seguido morte|roubo com morte")) {
    if (str_detect(txt, "feminicidio|mulher morta|esposa morta|namorada morta|companheira morta")) {
      return(list(
        categoria = "Crime Letal Violento",
        tipo_principal = "Feminicídio",
        tipo_detalhado = "Homicídio com contexto doméstico/familiar",
        gravidade = "extrema"
      ))
    }
    if (str_detect(txt, "chacina|massacre|multiplos mortos|varios mortos")) {
      return(list(
        categoria = "Crime Letal Violento",
        tipo_principal = "Chacina",
        tipo_detalhado = "Homicídio múltiplo",
        gravidade = "extrema"
      ))
    }
    if (str_detect(txt, "acerto de contas|rixa|pistoleiros")) {
      return(list(
        categoria = "Violência Letal Contextual",
        tipo_principal = "Acerto de Contas",
        tipo_detalhado = "Execução por disputa/vingança",
        gravidade = "extrema"
      ))
    }
    return(list(
      categoria = "Crime Letal Violento",
      tipo_principal = "Homicídio",
      tipo_detalhado = "Homicídio consumado",
      gravidade = "extrema"
    ))
  }

  if (str_detect(txt, "tentativa de homicidio|tentou matar|tentou assassinar|tentativa de morte|\\b(baleado|baleada|baleados|baleadas|tiroteio)\\b|troca de tiros")) {
    return(list(
      categoria = "Crime Letal Violento",
      tipo_principal = "Tentativa de Homicídio",
      tipo_detalhado = "Homicídio tentado / disparo de arma de fogo",
      gravidade = "muito alta"
    ))
  }

  # ===== VIOLÊNCIA SEXUAL =====
  if (str_detect(txt, "\\b(estupro|estuprar|estuprada|estuprado|estuprando|estuprador)\\b|violencia sexual") &&
      !str_detect(txt, "tentativa de estupro|tentou estuprar")) {
    if (str_detect(txt, "\\b(crianca|criancas|menor|menores|adolescente|adolescentes|menina|menino|filha|filho|vulneravel)\\b")) {
      return(list(
        categoria = "Violência Sexual",
        tipo_principal = "Estupro de Vulnerável",
        tipo_detalhado = "Estupro de criança/adolescente",
        gravidade = "extrema"
      ))
    }
    return(list(
      categoria = "Violência Sexual",
      tipo_principal = "Estupro",
      tipo_detalhado = "Estupro consumado",
      gravidade = "extrema"
    ))
  }

  if (str_detect(txt, "tentativa de estupro|tentou estuprar")) {
    return(list(
      categoria = "Violência Sexual",
      tipo_principal = "Tentativa de Estupro",
      tipo_detalhado = "Estupro tentado",
      gravidade = "muito alta"
    ))
  }

  if (str_detect(txt, "abuso sexual|\\b(abusada|abusado|abusador|abusar|pedofilia)\\b|importunacao sexual|partes intimas|ato libidinoso")) {
    return(list(
      categoria = "Violência Sexual",
      tipo_principal = "Abuso Sexual",
      tipo_detalhado = "Abuso ou importunação sexual",
      gravidade = "muito alta"
    ))
  }

  # ===== VIOLÊNCIA DOMÉSTICA =====
  if (str_detect(txt, "violencia domestica|maria da penha|medida protetiva") ||
      (str_detect(txt, "\\b(esposa|marido|companheiro|companheira|namorado|namorada|ex-marido|ex-esposa|ex-companheiro|ex-companheira|ex-namorado|ex-namorada)\\b") &&
       str_detect(txt, "agred|bateu|bater|soco|socos|tapas|ameac"))) {
    return(list(
      categoria = "Violência Doméstica",
      tipo_principal = "Agressão Doméstica",
      tipo_detalhado = "Violência doméstica / descumprimento de medida protetiva",
      gravidade = "alta"
    ))
  }

  # ===== ROUBO VIOLENTO =====
  if (str_detect(txt, "latrocinio|roubo seguido de morte|roubo seguido morte|roubo com morte")) {
    return(list(
      categoria = "Roubo Violento",
      tipo_principal = "Latrocínio",
      tipo_detalhado = "Roubo seguido de morte",
      gravidade = "extrema"
    ))
  }

  if (str_detect(txt, "roubo.*arma|assalto armado|roubo com arma|roubo a tiros")) {
    return(list(
      categoria = "Roubo Violento",
      tipo_principal = "Roubo à Mão Armada",
      tipo_detalhado = "Roubo com uso de arma de fogo",
      gravidade = "muito alta"
    ))
  }

  if (str_detect(txt, "\\b(assalto|assaltos|roubo|roubos|saidinha|arrastao)\\b")) {
    return(list(
      categoria = "Roubo Violento",
      tipo_principal = "Roubo/Assalto",
      tipo_detalhado = "Roubo/assalto com confronto",
      gravidade = "alta"
    ))
  }

  # ===== LESÃO CORPORAL GRAVE =====
  if (str_detect(txt, "\\b(esfaqueado|esfaqueada|facada|facadas)\\b") ||
      str_detect(tolower(titulo %||% ""), "\\bfaca\\b")) {
    return(list(
      categoria = "Lesão Corporal Grave",
      tipo_principal = "Esfaqueamento",
      tipo_detalhado = "Lesão com instrumento cortante",
      gravidade = "alta"
    ))
  }

  if (str_detect(txt, "\\b(espancado|espancada|espancamento|apedrejado|apedrejada)\\b")) {
    return(list(
      categoria = "Lesão Corporal Grave",
      tipo_principal = "Espancamento",
      tipo_detalhado = "Lesão com agressão física grave",
      gravidade = "alta"
    ))
  }

  if (str_detect(txt, "agredido com|atingido com|batido com|objeto contundente")) {
    return(list(
      categoria = "Lesão Corporal Grave",
      tipo_principal = "Agressão com Objeto",
      tipo_detalhado = "Lesão com instrumento contundente",
      gravidade = "alta"
    ))
  }

  # ===== OUTRAS FORMAS DE VIOLÊNCIA =====
  if (str_detect(txt, "\\b(sequestro|sequestrada|sequestrado)\\b|carcere privado")) {
    return(list(
      categoria = "Privação de Liberdade",
      tipo_principal = "Sequestro/Cárcere Privado",
      tipo_detalhado = "Privação de liberdade com restrição",
      gravidade = "muito alta"
    ))
  }

  if (str_detect(txt, "\\b(trafico|traficante|traficantes|faccao|faccoes|cv|pcc|droga|drogas|maconha|cocaina|skunk|oxi|crack|entorpecente|entorpecentes)\\b|comando vermelho|primeiro comando|boca de fumo")) {
    return(list(
      categoria = "Crime Organizado",
      tipo_principal = "Tráfico de Drogas/Facções",
      tipo_detalhado = "Tráfico / apreensão de drogas ou facção criminosa",
      gravidade = "alta"
    ))
  }

  if (str_detect(txt, "acerto de contas|\\brixa\\b|pistoleiros")) {
    return(list(
      categoria = "Violência Letal Contextual",
      tipo_principal = "Acerto de Contas",
      tipo_detalhado = "Execução por disputa/vingança",
      gravidade = "extrema"
    ))
  }

  list(
    categoria = "Outros",
    tipo_principal = "Não classificado com precisão",
    tipo_detalhado = "Requer análise manual",
    gravidade = "indefinida"
  )
}

eh_crime_violento_v2 <- function(titulos) {
  purrr::map_lgl(titulos, function(t) {
    res <- classificar_crime_completo(t)
    res$categoria != "Outros"
  })
}

aplicar_classificacao_completa <- function(df_noticias) {
  df_noticias %>%
    mutate(
      classificacao_completa = purrr::map(titulo, classificar_crime_completo),
      categoria      = purrr::map_chr(classificacao_completa, ~.$categoria      %||% "Outros"),
      tipo_principal = purrr::map_chr(classificacao_completa, ~.$tipo_principal %||% "Não classificado"),
      tipo_detalhado = purrr::map_chr(classificacao_completa, ~.$tipo_detalhado %||% "Análise manual necessária"),
      gravidade      = purrr::map_chr(classificacao_completa, ~.$gravidade      %||% "indefinida"),
      classificacao_completa = NULL
    )
}
