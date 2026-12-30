############################################################
# mod_coleta_execucao.R
# Submodulo server: Execucao assincrona do scraping, pipeline e logs
# Projeto: crimes_am - NUPEC / LAMAPP
############################################################

executar_coleta_worker <- function(d1, d2, portais_sel, rodar_pipeline, workdir_env = "", pular_ja_coletados = TRUE) {
  if (nzchar(workdir_env)) {
    Sys.setenv(CRIMES_AM_WORKDIR = workdir_env)
  }

  if (file.exists("R/paths.R")) source("R/paths.R")
  if (exists("crimes_am_set_paths")) crimes_am_set_paths()

  source("scripts/01_scraping.R")
  source("scripts/02_parse.R")
  source("scripts/03_cleaning.R")

  portais_exec <- if (is.null(portais_sel)) listar_coletores() else portais_sel
  cat(sprintf(
    "[%s] Iniciando scraping (%s a %s) para: %s\n",
    format(Sys.time(), "%H:%M:%S"),
    format(d1, "%d/%m/%Y"),
    format(d2, "%d/%m/%Y"),
    paste(portais_exec, collapse = ", ")
  ))

  df_raw <- rodar_scraping(
    data_inicio = d1,
    data_fim    = d2,
    portais     = portais_exec,
    pular_ja_coletados = isTRUE(pular_ja_coletados)
  )
  n_raw <- if (is.data.frame(df_raw)) nrow(df_raw) else 0L
  cat(sprintf("[%s] Scraping concluido. Registros brutos: %d\n", format(Sys.time(), "%H:%M:%S"), n_raw))

  if (is.na(n_raw) || n_raw == 0L) {
    return(list(status = "empty", n_raw = 0L, message = "Scraping concluido sem novas noticias."))
  }

  analise_aviso <- NULL
  if (isTRUE(rodar_pipeline)) {
    cat(sprintf("[%s] Executando parse e cleaning...\n", format(Sys.time(), "%H:%M:%S")))
    df_parsed <- parse_raw_files()
    clean_and_enrich_data(df_parsed)

    if (file.exists("scripts/04_analysis.R")) {
      cat(sprintf("[%s] Executando 04_analysis.R...\n", format(Sys.time(), "%H:%M:%S")))
      tryCatch(
        sys.source("scripts/04_analysis.R", envir = new.env(parent = globalenv())),
        error = function(e) {
          analise_aviso <<- conditionMessage(e)
          cat(sprintf("[%s] Aviso em 04_analysis.R: %s\n", format(Sys.time(), "%H:%M:%S"), analise_aviso))
        }
      )
    }
    cat(sprintf("[%s] Pipeline concluido com sucesso.\n", format(Sys.time(), "%H:%M:%S")))
  } else {
    cat(sprintf("[%s] Coleta concluida (pipeline desativado).\n", format(Sys.time(), "%H:%M:%S")))
  }

  list(
    status = "ok",
    n_raw = n_raw,
    rodar_pipeline = isTRUE(rodar_pipeline),
    analise_aviso = analise_aviso
  )
}

register_coleta_execucao_server <- function(
  input,
  output,
  session,
  dados_enr,
  dados_est,
  set_status_details,
  artifact_info,
  atualizar_inventario,
  coleta_timestamp
) {
  log_txt <- reactiveVal("Aguardando execução.")
  output$log_exec <- renderText(log_txt())

  bg_proc <- reactiveVal(NULL)
  bg_meta <- reactiveVal(NULL)
  cancelar <- reactiveVal(FALSE)

  ler_log_bg <- function(path, max_lines = 120) {
    if (is.null(path) || !file.exists(path)) return(NULL)
    linhas <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
    if (length(linhas) == 0) return(NULL)
    if (length(linhas) > max_lines) {
      linhas <- tail(linhas, max_lines)
    }
    paste(linhas, collapse = "\n")
  }

  limpar_bg <- function() {
    meta <- bg_meta()
    if (!is.null(meta) && !is.null(meta$log_file) && file.exists(meta$log_file)) {
      try(unlink(meta$log_file), silent = TRUE)
    }
    bg_proc(NULL)
    bg_meta(NULL)
  }

  session$onSessionEnded(function() {
    proc <- isolate(bg_proc())
    if (!is.null(proc) && isTRUE(tryCatch(proc$is_alive(), error = function(e) FALSE))) {
      try(proc$kill(), silent = TRUE)
    }
  })

  # Polling nao-bloqueante do processo em background
  observe({
    proc <- bg_proc()
    if (is.null(proc)) return()

    meta <- bg_meta()
    conteudo_log <- ler_log_bg(if (!is.null(meta)) meta$log_file else NULL)
    if (!is.null(conteudo_log)) {
      log_txt(conteudo_log)
    }

    vivo <- isTRUE(tryCatch(proc$is_alive(), error = function(e) FALSE))
    if (vivo) {
      invalidateLater(1500, session)
      return()
    }

    # Processo terminou
    if (isTRUE(cancelar())) {
      limpar_bg()
      return()
    }

    res <- tryCatch(
      proc$get_result(),
      error = function(e) list(status = "error", message = conditionMessage(e))
    )

    limpar_bg()

    if (identical(res$status, "error")) {
      msg <- paste("Erro na execução:", res$message)
      log_txt(paste0(log_txt(), "\n", msg))
      showNotification(msg, type = "error")
      set_status_details("error", msg, NULL)
      return()
    }

    if (identical(res$status, "empty")) {
      showNotification("Scraping concluído sem novas notícias. Nada para processar.", type = "warning")
      set_status_details("warning", "Scraping concluído sem novos registros; nenhuma atualização foi feita.", NULL)
      return()
    }

    atualizar_inventario()

    if (isTRUE(res$rodar_pipeline)) {
      dados_enr(carregar_principal())
      dados_est(carregar_estaticos())
      coleta_timestamp(Sys.time())
      artifacts <- artifact_info(ARTIFACT_FILES)
      set_status_details(
        "success",
        sprintf(
          "Coleta concluída em %s; lacunas e cobertura atualizadas.",
          format(coleta_timestamp(), "%d/%m/%Y %H:%M:%S")
        ),
        artifacts
      )
      if (!is.null(res$analise_aviso)) {
        showNotification(paste("Aviso em 04_analysis.R:", res$analise_aviso), type = "warning")
      }
      showNotification("Coleta finalizada e lacunas recalculadas.", type = "message")
    } else {
      set_status_details(
        "warning",
        "Coleta finalizada, mas o pipeline está desativado; lacunas e cobertura não foram recalculadas.",
        NULL
      )
      showNotification("Coleta finalizada, mas pipeline desativado (lacunas não recalculadas).", type = "warning")
    }
  })

  observeEvent(input$btn_cancelar, {
    cancelar(TRUE)
    proc <- bg_proc()
    if (!is.null(proc) && isTRUE(tryCatch(proc$is_alive(), error = function(e) FALSE))) {
      try(proc$kill(), silent = TRUE)
      log_txt(paste0(log_txt(), "\n[CANCELADO] Processo de coleta interrompido imediatamente pelo usuário."))
      showNotification("Coleta interrompida com sucesso.", type = "warning")
      set_status_details("warning", "Coleta interrompida pelo usuário.", NULL)
      limpar_bg()
    } else {
      log_txt("Nenhuma coleta em execução no momento.")
      showNotification("Nenhuma coleta ativa para interromper.", type = "message")
    }
  })

  observeEvent(input$btn_executar, {
    if (exists("PIPELINE_AUTH_ENABLED") && isTRUE(PIPELINE_AUTH_ENABLED)) {
      chave <- trimws(if (is.null(input$pipeline_key)) "" else input$pipeline_key)
      if (!nzchar(chave) || !chave %in% ADMIN_PIPELINE_KEYS) {
        showNotification("Acesso negado: informe uma chave administrativa valida.", type = "error")
        set_status_details("error", "Execucao bloqueada: chave administrativa invalida ou ausente.", NULL)
        return()
      }
    }

    proc_atual <- bg_proc()
    if (!is.null(proc_atual) && isTRUE(tryCatch(proc_atual$is_alive(), error = function(e) FALSE))) {
      showNotification("Já existe uma coleta em andamento. Aguarde ou clique em Interromper.", type = "warning")
      return()
    }

    cancelar(FALSE)
    req(input$range)
    d1 <- as.Date(input$range[1])
    d2 <- as.Date(input$range[2])
    if (is.na(d1) || is.na(d2) || d1 > d2) {
      showNotification("Intervalo de datas inválido.", type = "error")
      return()
    }

    portais_sel <- input$portais
    if (is.null(portais_sel) || length(portais_sel) == 0 || identical(portais_sel, "Todos")) {
      portais_sel <- NULL
    }

    msg_inicio <- sprintf(
      "Coleta em andamento (%s a %s) para portais: %s",
      format(d1, "%d/%m/%Y"),
      format(d2, "%d/%m/%Y"),
      if (is.null(portais_sel)) "Todos" else paste(portais_sel, collapse = ", ")
    )
    log_txt(paste("Iniciando execução...", msg_inicio, sep = "\n"))
    set_status_details("running", msg_inicio, NULL)

    # Caminho preferencial: processo assincrono via callr::r_bg (nao trava Shiny)
    if (requireNamespace("callr", quietly = TRUE)) {
      bg_log <- tempfile("crimes_am_coleta_", fileext = ".log")
      workdir_env <- Sys.getenv("CRIMES_AM_WORKDIR", unset = "")
      rodar_pipe <- isTRUE(input$rodar_pipeline)
      pular_flag <- if (is.null(input$pular_concluidos)) TRUE else isTRUE(input$pular_concluidos)

      proc <- tryCatch(
        callr::r_bg(
          func = executar_coleta_worker,
          args = list(
            d1 = d1,
            d2 = d2,
            portais_sel = portais_sel,
            rodar_pipeline = rodar_pipe,
            workdir_env = workdir_env,
            pular_ja_coletados = pular_flag
          ),
          wd = getwd(),
          libpath = .libPaths(),
          user_profile = FALSE,
          system_profile = FALSE,
          cmdargs = c("--no-save", "--no-restore", "--no-init-file"),
          stdout = bg_log,
          stderr = "2>&1",
          supervise = TRUE
        ),
        error = function(e) {
          showNotification(paste("Erro ao iniciar processo em background:", e$message), type = "error")
          set_status_details("error", paste("Erro ao iniciar coleta:", e$message), NULL)
          NULL
        }
      )

      if (!is.null(proc)) {
        bg_meta(list(log_file = bg_log, started_at = Sys.time()))
        bg_proc(proc)
        showNotification("Coleta iniciada em segundo plano. Acompanhe na aba Log.", type = "message")
      }
      return()
    }

    # Fallback sincrono caso callr nao esteja disponivel
    pular_flag <- if (is.null(input$pular_concluidos)) TRUE else isTRUE(input$pular_concluidos)
    res <- tryCatch(
      executar_coleta_worker(
        d1 = d1,
        d2 = d2,
        portais_sel = portais_sel,
        rodar_pipeline = isTRUE(input$rodar_pipeline),
        workdir_env = Sys.getenv("CRIMES_AM_WORKDIR", unset = ""),
        pular_ja_coletados = pular_flag
      ),
      error = function(e) list(status = "error", message = conditionMessage(e))
    )

    if (identical(res$status, "error")) {
      log_txt(paste("Erro na execução:", res$message))
      showNotification(paste("Erro na execução:", res$message), type = "error")
      set_status_details("error", paste("Erro na execução:", res$message), NULL)
      return()
    }
    if (identical(res$status, "empty")) {
      log_txt("Scraping concluído sem novas notícias.")
      showNotification("Scraping concluído sem novas notícias.", type = "warning")
      set_status_details("warning", "Scraping concluído sem novos registros.", NULL)
      return()
    }

    atualizar_inventario()
    if (isTRUE(res$rodar_pipeline)) {
      dados_enr(carregar_principal())
      dados_est(carregar_estaticos())
      coleta_timestamp(Sys.time())
      set_status_details("success", "Coleta concluída e base atualizada.", artifact_info(ARTIFACT_FILES))
      showNotification("Coleta finalizada e lacunas recalculadas.", type = "message")
    }
  })
}
