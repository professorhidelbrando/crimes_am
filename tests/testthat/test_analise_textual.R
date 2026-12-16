library(testthat)
library(tibble)

test_that("extrair_bigramas identifica expressoes recorrentes", {
  titulos <- c(
    "Homem e morto a tiros na zona leste de Manaus",
    "Jovem baleado a tiros na zona leste",
    "Assalto com arma de fogo na zona norte"
  )
  bg <- extrair_bigramas(titulos, top_n = 10, remover_genericos = TRUE)
  expect_true(nrow(bg) > 0)
  expect_true("zona leste" %in% bg$bigrama)
})

test_that("calcular_tfidf_grupos diferencia vocabulario entre portais", {
  df <- tibble(
    portal = c("d24am", "d24am", "d24am", "g1_amazonas", "g1_amazonas", "g1_amazonas"),
    titulo = c(
      "Faccao executa rival no beco",
      "Faccao disputa trafico no bairro",
      "Faccao ataca grupo rival",
      "Inquerito apura fraude em contrato",
      "Inquerito investiga desvio no municipio",
      "Inquerito policial ouve testemunhas"
    )
  )
  tf <- calcular_tfidf_grupos(df, col_grupo = "portal", top_n = 3, remover_genericos = TRUE)
  expect_true(nrow(tf) > 0)
  expect_true("faccao" %in% tf$termo[tf$grupo == "d24am"])
  expect_true("inquerito" %in% tf$termo[tf$grupo == "g1_amazonas"])
})

test_that("classificar_enquadramento_violencia extrai meio, espaco fluvial e midia", {
  titulos <- c(
    "VIDEO: homem e morto a tiros em embarcacao no Rio Solimoes",
    "PC-AM prende suspeito de agressao com faca dentro de casa"
  )
  enq <- classificar_enquadramento_violencia(titulos)
  expect_equal(enq$meio_instrumento[1], "Arma de fogo")
  expect_equal(enq$espaco_territorio[1], "Rio / embarcação (AM)")
  expect_equal(enq$enquadramento_midiatico[1], "Sensacionalista / visual")

  expect_equal(enq$meio_instrumento[2], "Arma branca")
  expect_equal(enq$espaco_territorio[2], "Residência / doméstico")
  expect_equal(enq$enquadramento_midiatico[2], "Ação policial / institucional")
})

test_that("buscar_kwic destaca termo com seguranca contra XSS", {
  df <- tibble(
    data_pub = as.Date("2026-12-15"),
    portal = "g1_amazonas",
    categoria = "Crime Letal Violento",
    titulo = "Homem <script>x</script> morto a tiros em Manaus",
    url = "https://exemplo.com/noticia"
  )
  res <- buscar_kwic(df, "tiros")
  expect_equal(nrow(res), 1)
  expect_match(res$`Manchete (KWIC)`[1], "<mark")
  expect_false(grepl("<script>", res$`Manchete (KWIC)`[1], fixed = TRUE))
})
