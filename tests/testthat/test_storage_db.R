library(testthat)
library(tibble)

test_that("salvar_base_classificada e carregar_base_classificada funcionam com fallback CSV", {
  tmp_dir <- tempfile("crimes_am_db_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  df <- tibble(
    portal = c("g1_am", "d24am"),
    data_publicacao = as.Date(c("2026-01-10", "2026-01-11")),
    titulo = c("Homem e morto a tiros", "Assalto a mao armada"),
    url = c("https://portal.exemplo/a", "https://portal.exemplo/b"),
    categoria = c("Crime Letal Violento", "Roubo Violento"),
    tipo_principal = c("Homicídio", "Roubo à Mão Armada"),
    gravidade = c("extrema", "muito alta"),
    crime_violento = c(TRUE, TRUE)
  )

  arq_csv <- salvar_base_classificada(df, dir_processed = tmp_dir)
  expect_true(file.exists(arq_csv))

  df_lido <- carregar_base_classificada(dir_processed = tmp_dir)
  expect_equal(nrow(df_lido), 2)
  expect_s3_class(df_lido$data_publicacao, "Date")
  expect_equal(df_lido$portal, df$portal)
  expect_equal(df_lido$crime_violento, df$crime_violento)
})
