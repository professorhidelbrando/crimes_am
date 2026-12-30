library(testthat)

test_that("obter_marcos_entrada_portais detecta primeira data e inicio continuo", {
  source(file.path("..", "..", "R", "analise_anual.R"))

  df <- tibble::tibble(
    portal = c("acritica", rep("acritica", 60), rep("emtempo", 5), rep("emtempo", 60)),
    data_publicacao = c(
      "2015-06-15",
      rep("2016-05-01", 60),
      rep("2021-10-01", 5),
      rep("2022-03-01", 60)
    )
  )

  m <- obter_marcos_entrada_portais(df, limiar_continuo = 50L)
  expect_equal(nrow(m), 2L)
  expect_equal(m$ano_primeiro_registro[m$portal == "acritica"], 2015L)
  expect_equal(m$ano_inicio_continuo[m$portal == "acritica"],   2016L)
  expect_equal(m$ano_primeiro_registro[m$portal == "emtempo"],  2021L)
  expect_equal(m$ano_inicio_continuo[m$portal == "emtempo"],    2022L)
})

test_that("testar_tendencia_mann_kendall identifica alta monotonica com p < 0.05", {
  source(file.path("..", "..", "R", "analise_anual.R"))

  y <- c(100, 120, 140, 165, 190, 220, 260, 300)
  anos <- 2017:2024
  mk <- testar_tendencia_mann_kendall(y, anos)

  expect_equal(mk$tau, 1)
  expect_true(mk$significativo)
  expect_lt(mk$p_valor, 0.05)
  expect_gt(mk$inclinacao_sen, 20)
})

test_that("calcular_evolucao_anual filtra coortes balanceadas e calcula YoY e CAGR", {
  source(file.path("..", "..", "R", "analise_anual.R"))

  df <- tibble::tibble(
    portal = c(rep("acritica", 24), rep("d24am", 24), rep("emtempo", 12)),
    data_publicacao = c(
      sprintf("2022-%02d-10", 1:12),
      sprintf("2023-%02d-10", 1:12),
      sprintf("2022-%02d-15", 1:12),
      sprintf("2023-%02d-15", 1:12),
      sprintf("2023-%02d-20", 1:12)
    ),
    categoria = "Crime Letal Violento",
    crime_violento = TRUE,
    municipio_am = "Manaus",
    possivel_duplicata_cross_portal = FALSE
  )

  ev_longa <- calcular_evolucao_anual(df, coorte = "longa_2017")
  expect_equal(ev_longa$tabela$total, c(24L, 24L))
  expect_equal(ev_longa$tabela$yoy_pct[2], 0)
  expect_equal(ev_longa$cagr_pct, 0)

  ev_todos <- calcular_evolucao_anual(df, coorte = "todos")
  expect_equal(ev_todos$tabela$total, c(24L, 36L))
  expect_equal(ev_todos$tabela$yoy_pct[2], 50)
})
