library(testthat)

test_that("modulos Shiny inicializam sem erros (smoke test)", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  skip_if_not_installed("plotly")
  skip_if_not_installed("reactable")

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  if (!file.exists("global.R") && file.exists(file.path("..", "..", "global.R"))) {
    setwd(file.path("..", ".."))
  }
  skip_if_not(file.exists("global.R"), "global.R nao encontrado")

  source("global.R", local = FALSE)
  source("R/mod_dashboard.R", local = FALSE)
  source("R/mod_analise_textual.R", local = FALSE)
  source("R/mod_relatorios.R", local = FALSE)
  source("R/mod_controle_coleta.R", local = FALSE)
  source("R/mod_equipes_e_parcerias.R", local = FALSE)

  # 1. Construcao das UIs
  expect_silent(invisible(mod_dashboard_ui("dashboard")))
  expect_silent(invisible(mod_analise_textual_ui("textual")))
  expect_silent(invisible(mod_relatorios_ui("relatorios")))
  expect_silent(invisible(mod_controle_coleta_ui("coleta")))
  expect_silent(invisible(mod_equipes_e_parcerias_ui("equipes")))

  # Helpers XSS-safe do Dashboard 2.0
  link_ok <- titulo_link_html("Teste <script>alert(1)</script>", "https://exemplo.com/noticia")
  expect_false(grepl("<script>", link_ok, fixed = TRUE))
  expect_match(link_ok, "https://exemplo\\.com/noticia")
  link_bad <- titulo_link_html("Titulo", "javascript:alert(1)")
  expect_false(grepl("href=", link_bad, fixed = TRUE))

  # 2. Inicializacao dos servers
  df_enr <- shiny::reactiveVal(carregar_principal())
  df_est <- shiny::reactiveVal(carregar_estaticos())

  shiny::testServer(mod_dashboard_server, args = list(dados_enr = df_enr), {
    session$setInputs(
      filtro_data = c(as.Date("2025-01-01"), Sys.Date()),
      filtro_busca = "",
      filtro_violento = TRUE,
      filtro_vida = FALSE,
      filtro_portal = character(0),
      filtro_categoria = "Todas",
      filtro_tipo = "Todos",
      filtro_gravidade = "Todas",
      filtro_genero = "Todos",
      serie_gran = "day",
      serie_mm = TRUE
    )
    session$flushReact()
    expect_true(is.character(output$kpi_total))
    expect_true(is.character(output$kpi_criticos))
  })

  shiny::testServer(mod_analise_textual_server, args = list(dados_enr = df_enr), {
    session$setInputs(
      txt_data = c(as.Date("2025-01-01"), Sys.Date()),
      txt_violento = TRUE,
      txt_portal = "Todos",
      txt_categoria = "Todas",
      txt_remover_genericos = TRUE,
      txt_top_n = 12,
      tfidf_grupo = "portal",
      kwic_termo = "tiros"
    )
    session$flushReact()
    expect_true(is.character(output$takeaway_kwic))
  })

  shiny::testServer(mod_relatorios_server, args = list(dados_est = df_est, dados_enr = df_enr), {
    session$flushReact()
    expect_true(TRUE)
  })

  shiny::testServer(mod_controle_coleta_server, args = list(dados_enr = df_enr, dados_est = df_est), {
    session$flushReact()
    expect_match(output$log_exec, "Aguardando")
  })

  shiny::testServer(mod_equipes_e_parcerias_server, {
    session$flushReact()
    expect_true(TRUE)
  })
})
