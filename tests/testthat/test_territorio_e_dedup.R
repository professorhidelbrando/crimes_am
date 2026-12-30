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

test_that("calcular_subintervalos_faltantes pula periodos concluidos e recorta lacunas", {
  tmp_raw  <- tempfile("raw_skip_")
  tmp_proc <- tempfile("proc_skip_")
  dir.create(tmp_raw, recursive = TRUE)
  dir.create(tmp_proc, recursive = TRUE)
  on.exit(unlink(c(tmp_raw, tmp_proc), recursive = TRUE), add = TRUE)

  # Simula arquivo raw valido (> 100 bytes) cobrindo 2024-06-01 a 2024-06-15
  arq_raw <- file.path(tmp_raw, "noticias_raw_acritica_20240601_20240615.csv")
  writeLines(c("portal,data_publicacao,titulo,url", rep("acritica,2024-06-05,Noticia policial teste longo,https://ex.com/1", 4)), arq_raw)

  # 1. Periodo 100% coberto -> retorna 0 sub-intervalos (pula tudo)
  sub1 <- calcular_subintervalos_faltantes(
    "acritica", as.Date("2024-06-01"), as.Date("2024-06-15"),
    dir_raw = tmp_raw, dir_processed = tmp_proc
  )
  expect_equal(nrow(sub1), 0L)

  # 2. Periodo parcialmente coberto (01/06 a 20/06) -> recorta apenas 16/06 a 20/06
  sub2 <- calcular_subintervalos_faltantes(
    "acritica", as.Date("2024-06-01"), as.Date("2024-06-20"),
    dir_raw = tmp_raw, dir_processed = tmp_proc
  )
  expect_equal(nrow(sub2), 1L)
  expect_equal(sub2$inicio[1], as.Date("2024-06-16"))
  expect_equal(sub2$fim[1],    as.Date("2024-06-20"))

  # 3. Portal sem cobertura -> retorna intervalo integral
  sub3 <- calcular_subintervalos_faltantes(
    "d24am", as.Date("2024-06-01"), as.Date("2024-06-10"),
    dir_raw = tmp_raw, dir_processed = tmp_proc
  )
  expect_equal(nrow(sub3), 1L)
  expect_equal(sub3$inicio[1], as.Date("2024-06-01"))
  expect_equal(sub3$fim[1],    as.Date("2024-06-10"))
})
