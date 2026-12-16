library(testthat)

test_that("validar_integridade_base aprova base integra e detecta falhas injetadas", {
  source(file.path("..", "..", "R", "auditoria_dados.R"))

  df_ok <- tibble::tibble(
    portal = c("acritica", "d24am"),
    data_publicacao = c("2026-06-10", "2026-06-11"),
    titulo = c("Homem morto a tiros na Zona Leste", "Assalto a mao armada em Manacapuru"),
    url = c("https://acritica.com/1", "https://d24am.com/2"),
    categoria = c("Crime Letal Violento", "Roubo Violento"),
    tipo_principal = c("Homicídio", "Roubo à Mão Armada"),
    gravidade = c("extrema", "muito alta"),
    crime_violento = c(TRUE, TRUE),
    idade_vitima = c(25, 40),
    zona_manaus = c("Zona Leste", "Não informado"),
    municipio_am = c("Manaus", "Manacapuru"),
    grupo_evento = c("EVT_00001", "EVT_00002"),
    possivel_duplicata_cross_portal = c(FALSE, FALSE)
  )

  tmp_dir <- tempfile("aud_ok_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  chk_ok <- validar_integridade_base(df_ok, dir_processed = tmp_dir)
  expect_equal(chk_ok$status[chk_ok$id == "Q01"], "PASS")
  expect_equal(chk_ok$status[chk_ok$id == "Q02"], "PASS")
  expect_equal(chk_ok$status[chk_ok$id == "Q03"], "PASS")
  expect_equal(chk_ok$status[chk_ok$id == "Q04"], "PASS")
  expect_equal(chk_ok$status[chk_ok$id == "Q05"], "PASS")
  expect_equal(chk_ok$status[chk_ok$id == "Q06"], "PASS")
  expect_equal(chk_ok$status[chk_ok$id == "Q07"], "PASS")

  # Injetar falhas: URL duplicada, data futura, crime_violento inconsistente, idade 200
  df_bad <- df_ok
  df_bad$url[2] <- df_bad$url[1]
  df_bad$data_publicacao[2] <- format(Sys.Date() + 30, "%Y-%m-%d")
  df_bad$crime_violento[1] <- FALSE
  df_bad$idade_vitima[1] <- 200

  chk_bad <- validar_integridade_base(df_bad, dir_processed = tmp_dir)
  expect_equal(chk_bad$status[chk_bad$id == "Q02"], "FAIL")
  expect_equal(chk_bad$status[chk_bad$id == "Q04"], "FAIL")
  expect_equal(chk_bad$status[chk_bad$id == "Q05"], "FAIL")
  expect_equal(chk_bad$status[chk_bad$id == "Q07"], "WARN")
})

test_that("auditar_cobertura_interna e formatar_relatorio_auditoria_md produzem relatorio valido", {
  source(file.path("..", "..", "R", "auditoria_dados.R"))

  df_ok <- tibble::tibble(
    portal = c("acritica", "d24am"),
    data_publicacao = c("2025-05-10", "2026-06-11"),
    titulo = c("Homem morto a tiros na Zona Leste", "Assalto em Manacapuru"),
    url = c("https://acritica.com/1", "https://d24am.com/2"),
    categoria = c("Crime Letal Violento", "Roubo Violento"),
    tipo_principal = c("Homicídio", "Roubo à Mão Armada"),
    gravidade = c("extrema", "muito alta"),
    crime_violento = c(TRUE, TRUE),
    zona_manaus = c("Zona Leste", "Não informado"),
    municipio_am = c("Manaus", "Manacapuru"),
    grupo_evento = c("EVT_00001", "EVT_00002"),
    possivel_duplicata_cross_portal = c(FALSE, FALSE)
  )

  interna <- auditar_cobertura_interna(df_ok)
  expect_equal(interna$resumo_geral$total_noticias, 2)
  expect_equal(nrow(interna$matriz_ano), 2)

  md <- formatar_relatorio_auditoria_md(list(
    timestamp = Sys.time(),
    checks = validar_integridade_base(df_ok, dir_processed = tempdir()),
    interna = interna,
    api = tibble::tibble()
  ))
  expect_true(grepl("Validação de Integridade", md))
  expect_true(grepl("Cobertura Interna", md))
})
