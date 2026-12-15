library(testthat)
library(dplyr)
library(tibble)

test_that("preparar_calendario_lacunas filtra corretamente pelo argumento portal", {
  df <- tibble(
    portal = c("g1_am", "g1_am", "d24am"),
    data_publicacao = as.Date(c("2025-01-01", "2025-01-02", "2025-01-03"))
  )

  cal_g1 <- preparar_calendario_lacunas(
    dados_processados = df,
    portal = "g1_am",
    data_inicio = as.Date("2025-01-01"),
    data_fim = as.Date("2025-01-03")
  )

  expect_equal(sum(cal_g1$tem_dados), 2)
  expect_false(cal_g1$tem_dados[cal_g1$data == as.Date("2025-01-03")])
})

test_that("verificar_alertas_lacunas filtra corretamente pelo argumento portal", {
  df <- tibble(
    portal = c("g1_am", rep("d24am", 10)),
    data_publicacao = c(as.Date("2025-01-01"), seq(as.Date("2025-01-02"), as.Date("2025-01-11"), by = "day"))
  )

  res_g1 <- verificar_alertas_lacunas(
    dados_processados = df,
    portal = "g1_am",
    data_inicio = as.Date("2025-01-01"),
    data_fim = as.Date("2025-01-11"),
    limite_dias_critico = 7
  )

  expect_equal(res_g1$total_alertas, 1)
  expect_equal(res_g1$alertas$dias_consecutivos[1], 10)
})
