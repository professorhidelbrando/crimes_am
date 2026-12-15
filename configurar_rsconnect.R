############################################################
# Configuração Inicial do rsconnect
# Execute este script UMA VEZ para configurar suas credenciais
############################################################

library(rsconnect)

cat("=== CONFIGURAÇÃO DO RSCONNECT ===\n\n")
cat("Configurando conta shinyapps.io...\n\n")

# Configurar conta via variaveis de ambiente (nunca versionar credenciais)
account_name   <- Sys.getenv("RSCONNECT_ACCOUNT", unset = "nupec")
account_token  <- Sys.getenv("RSCONNECT_TOKEN", unset = "")
account_secret <- Sys.getenv("RSCONNECT_SECRET", unset = "")

if (!nzchar(account_token) || !nzchar(account_secret)) {
  stop(
    "Defina as variaveis de ambiente RSCONNECT_TOKEN e RSCONNECT_SECRET antes de executar este script.\n",
    "Exemplo no R:\n",
    "  Sys.setenv(RSCONNECT_TOKEN = '...', RSCONNECT_SECRET = '...')"
  )
}

rsconnect::setAccountInfo(
  name = account_name,
  token = account_token,
  secret = account_secret
)

cat("✓ Conta 'nupec' configurada com sucesso!\n\n")

# Verificar configuração
cat("Verificando configuração...\n")
accounts <- rsconnect::accounts()
print(accounts)

cat("\n✓ Configuração concluída!\n")
cat("Agora você pode usar o script deploy.R para fazer o deploy.\n\n")

