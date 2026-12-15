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
  source("R/mod_relatorios.R", local = FALSE)
  source("R/mod_controle_coleta.R", local = FALSE)
  source("R/mod_equipes_e_parcerias.R", local = FALSE)

  # 1. Construcao das UIs
  expect_silent(invisible(mod_dashboard_ui("dashboard")))
  expect_silent(invisible(mod_relatorios_ui("relatorios")))
  expect_silent(invisible(mod_controle_coleta_ui("coleta")))
  expect_silent(invisible(mod_equipes_e_parcerias_ui("equipes")))

  # 2. Inicializacao dos servers
  df_enr <- shiny::reactiveVal(carregar_principal())
  df_est <- shiny::reactiveVal(carregar_estaticos())

  shiny::testServer(mod_dashboard_server, args = list(dados_enr = df_enr), {
    session$setInputs(
      filtro_data = c(as.Date("2025-01-01"), Sys.Date()),
      filtro_portal = "Todos",
      filtro_vida = FALSE,
      filtro_tipo = "Todos",
      filtro_gravidade = "Todas",
      btn_aplicar = 1
    )
    session$flushReact()
    expect_true(is.character(output$kpi_total))
  })

  shiny::testServer(mod_relatorios_server, args = list(dados_est = df_est), {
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
