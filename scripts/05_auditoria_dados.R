############################################################
# scripts/05_auditoria_dados.R
# CLI para consultar, validar e auditar todos os dados existentes
# Uso:
#   Rscript --vanilla scripts/05_auditoria_dados.R
#   Rscript --vanilla scripts/05_auditoria_dados.R --sem-api
############################################################

args <- commandArgs(trailingOnly = TRUE)
checar_api <- !("--sem-api" %in% args)

source("R/auditoria_dados.R")

cat("============================================================\n")
cat("  AUDITORIA COMPLETA DA BASE - MONITOR DE CRIMES AM\n")
cat("============================================================\n")

res <- executar_auditoria_completa(
  dir_processed    = file.path("data", "processed"),
  checar_api       = checar_api,
  salvar_relatorio = TRUE,
  dir_out          = "outputs"
)

cat("\n--- 1. VALIDACAO DE INTEGRIDADE (Q01-Q10) ---\n")
print(res$checks, n = 20, width = 140)

cat("\n--- 2. COBERTURA INTERNA (ANO x PORTAL) ---\n")
print(res$interna$matriz_ano, n = 20, width = 140)

if (nrow(res$api) > 0) {
  cat("\n--- 3. AUDITORIA EXTERNA vs API OFICIAL (RESUMO) ---\n")
  res_api <- res$api %>%
    dplyr::group_by(portal) %>%
    dplyr::summarise(
      local_total    = sum(local, na.rm = TRUE),
      fonte_total    = sum(fonte_wp, na.rm = TRUE),
      faltando_total = sum(faltando, na.rm = TRUE),
      cobertura_pct  = round(100 * local_total / pmax(fonte_total, 1), 1),
      .groups        = "drop"
    )
  print(res_api, n = 10, width = 120)
}

cat(sprintf("\nRelatorio salvo em: %s\n", res$arquivos$markdown))
cat(sprintf("Checks CSV salvo em: %s\n", res$arquivos$checks_csv))
if (!is.null(res$arquivos$api_csv)) {
  cat(sprintf("Cobertura API CSV salva em: %s\n", res$arquivos$api_csv))
}

n_fail <- sum(res$checks$status == "FAIL")
if (n_fail > 0L) {
  cat(sprintf("\n[FALHA] %d check(s) critico(s) reprovado(s).\n", n_fail))
  quit(status = 1)
} else {
  cat("\n[OK] Auditoria finalizada sem falhas criticas.\n")
}
