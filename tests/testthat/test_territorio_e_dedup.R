library(testthat)

test_that("extrair_zona_manaus_vec e extrair_municipio_am_vec identificam territorio corretamente", {
  titulos <- c(
    "Homem e executado a tiros na Zona Leste de Manaus",
    "Policia prende suspeito de homicidio em Parintins",
    "Corpo encontrado no Centro-Sul de Manaus",
    "Assalto a mao armada assusta moradores de Manacapuru",
    "Ocorrencia policial sem localidade explicita"
  )

  zonas <- extrair_zona_manaus_vec(titulos)
  muns  <- extrair_municipio_am_vec(titulos)

  expect_equal(zonas[1], "Zona Leste")
  expect_equal(zonas[2], "Não informado")
  expect_equal(zonas[3], "Centro-Sul")
  expect_equal(zonas[5], "Não informado")

  expect_equal(muns[1], "Manaus")
  expect_equal(muns[2], "Parintins")
  expect_equal(muns[3], "Manaus")
  expect_equal(muns[4], "Manacapuru")
  expect_equal(muns[5], "Não informado")
})

test_that("identificar_duplicatas_cross_portal agrupa noticias equivalentes de portais distintos", {
  df <- tibble::tibble(
    portal = c("acritica", "emtempo", "d24am", "acritica"),
    data_publicacao = as.Date(c("2026-06-10", "2026-06-10", "2026-06-15", "2026-06-10")),
    titulo = c(
      "Pistoleiros executam comerciante com dez tiros dentro de mercadinho no Jorge Teixeira",
      "Comerciante e executado por pistoleiros com dez tiros em mercadinho no Jorge Teixeira",
      "Operacao apreende meia tonelada de drogas em embarcacao no rio Solimoes em Coari",
      "Pistoleiros executam comerciante com dez tiros dentro de mercadinho no Jorge Teixeira"
    )
  )

  res <- identificar_duplicatas_cross_portal(df, janela_dias = 1L, limiar_jaccard = 0.45)

  expect_true("grupo_evento" %in% names(res))
  expect_true("possivel_duplicata_cross_portal" %in% names(res))
  expect_equal(res$grupo_evento[1], res$grupo_evento[2])
  expect_false(res$possivel_duplicata_cross_portal[1])
  expect_true(res$possivel_duplicata_cross_portal[2])
  expect_false(res$possivel_duplicata_cross_portal[3])
})

test_that("obter_checkpoint_portais calcula retomada com sobreposicao segura", {
  tmp_dir <- tempfile("chk_test_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  readr::write_csv(
    tibble::tibble(
      portal = c("acritica", "acritica", "emtempo"),
      data_publicacao = c("2026-06-05", "2026-06-10", "2026-06-08")
    ),
    file.path(tmp_dir, "crimes_classificados.csv")
  )

  chk <- obter_checkpoint_portais(
    portais = c("acritica", "emtempo", "d24am"),
    data_fim = as.Date("2026-06-12"),
    fallback_dias = 3L,
    sobreposicao_dias = 1L,
    dir_processed = tmp_dir
  )

  expect_equal(unname(chk["acritica"]), as.Date("2026-06-09"))
  expect_equal(unname(chk["emtempo"]),  as.Date("2026-06-07"))
  expect_equal(unname(chk["d24am"]),    as.Date("2026-06-09"))
})
