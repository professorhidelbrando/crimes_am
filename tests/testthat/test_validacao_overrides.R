library(testthat)
library(dplyr)
library(tibble)

test_that("salvar_validacoes_manuais e aplicar_validacoes_salvas preservam correcoes", {
  tmp_dir <- tempfile("crimes_am_val_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  df_base <- tibble(
    url = c("https://portal.exemplo/1", "https://portal.exemplo/2"),
    titulo = c("Ocorrencia 1", "Ocorrencia 2"),
    categoria = c("Outros", "Roubo Violento"),
    tipo_principal = c("Não classificado com precisão", "Roubo/Assalto"),
    gravidade = c("indefinida", "alta"),
    crime_violento = c(FALSE, TRUE)
  )

  df_val <- tibble(
    url = "https://portal.exemplo/1",
    titulo = "Ocorrencia 1",
    categoria_corrigida = "Crime Letal Violento",
    tipo_corrigido = "Homicídio",
    gravidade_corrigida = "extrema"
  )

  arq <- salvar_validacoes_manuais(df_val, dir_processed = tmp_dir)
  expect_true(file.exists(arq))

  df_reaplicado <- aplicar_validacoes_salvas(df_base, dir_processed = tmp_dir)

  expect_equal(df_reaplicado$categoria[1], "Crime Letal Violento")
  expect_equal(df_reaplicado$tipo_principal[1], "Homicídio")
  expect_equal(df_reaplicado$gravidade[1], "extrema")
  expect_equal(df_reaplicado$fonte_classificacao[1], "manual")
  expect_true(df_reaplicado$crime_violento[1])

  # Linha sem override permanece intacta
  expect_equal(df_reaplicado$categoria[2], "Roubo Violento")
  expect_equal(df_reaplicado$fonte_classificacao[2], "automatico")
})
