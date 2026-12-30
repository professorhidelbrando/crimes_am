############################################################
# gerar_site_html.R
# Gera portal editorial estatico interativo (docs/index.html)
# para GitHub Pages alimentado por crimes_classificados.csv
# Projeto: crimes_am - NUPEC / LAMAPP / UFAM / ICET
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(lubridate)
  library(stringr)
  library(jsonlite)
  library(htmltools)
})

if (file.exists("R/analise_textual.R")) source("R/analise_textual.R")
if (file.exists("R/analise_anual.R")) source("R/analise_anual.R")

dir.create(file.path("docs", "assets"), recursive = TRUE, showWarnings = FALSE)

# Copiar logos institucionais para docs/assets/
logos <- c(
  "logo_lamapp.jpg",
  "logo_nupec.jpg",
  "Logo_UFAM.png",
  "Logomarca ICET sem fundo PNG P.png",
  "logo_tropa_dos_amigos.png"
)
for (lg in logos) {
  src <- file.path("www", lg)
  if (file.exists(src)) {
    file.copy(src, file.path("docs", "assets", lg), overwrite = TRUE)
  }
}

arq_dados <- file.path("data", "processed", "crimes_classificados.csv")
if (!file.exists(arq_dados)) {
  stop("Arquivo data/processed/crimes_classificados.csv nao encontrado.")
}

df <- read_csv(arq_dados, show_col_types = FALSE) %>%
  mutate(data_publicacao = as.Date(data_publicacao))

viol <- df %>% filter(crime_violento == TRUE)

n_total   <- nrow(df)
n_viol    <- nrow(viol)
n_letais  <- sum(viol$categoria == "Crime Letal Violento", na.rm = TRUE)
pct_letal <- if (n_viol > 0) round(100 * n_letais / n_viol, 1) else 0
n_portais <- n_distinct(df$portal)
dmin      <- format(min(df$data_publicacao, na.rm = TRUE), "%d/%m/%Y")
dmax      <- format(max(df$data_publicacao, na.rm = TRUE), "%d/%m/%Y")
atualizado_em <- format(Sys.time(), "%d/%m/%Y às %H:%M")

# 1. Serie diaria por portal para agregacao dinamica client-side
serie_diaria_portal <- viol %>%
  filter(!is.na(data_publicacao)) %>%
  group_by(data = format(data_publicacao, "%Y-%m-%d"), portal) %>%
  summarise(
    violentos = n(),
    letais = sum(categoria == "Crime Letal Violento", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(data, portal)

serie_mensal <- viol %>%
  filter(!is.na(data_publicacao)) %>%
  mutate(mes = floor_date(data_publicacao, "month")) %>%
  group_by(mes) %>%
  summarise(
    violentos = n(),
    letais = sum(categoria == "Crime Letal Violento", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(mes)

meses_pt <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")
serie_labels <- sprintf("%s/%s", meses_pt[month(serie_mensal$mes)], year(serie_mensal$mes))
pico_mes_idx <- if (nrow(serie_mensal) > 0) which.max(serie_mensal$violentos) else 1
pico_mes_lbl <- if (nrow(serie_mensal) > 0) sprintf("%s (%d ocorrências)", serie_labels[pico_mes_idx], serie_mensal$violentos[pico_mes_idx]) else "—"

# 2. Top 8 tipos de crime
top_tipos <- viol %>%
  group_by(tipo_principal) %>%
  summarise(
    n = n(),
    grav = names(sort(table(gravidade), decreasing = TRUE))[1],
    .groups = "drop"
  ) %>%
  slice_max(n, n = 8, with_ties = FALSE) %>%
  mutate(
    pct = round(100 * n / n_viol, 1),
    cor = case_when(
      tolower(grav) == "extrema"    ~ "#991B1B",
      tolower(grav) == "muito alta" ~ "#C2410C",
      tolower(grav) == "alta"       ~ "#B45309",
      TRUE                          ~ "#1B365D"
    )
  )

# 3. Cobertura por portal
por_portal <- viol %>%
  count(portal, sort = TRUE) %>%
  mutate(pct = round(100 * n / sum(n), 1))

# 4. Analise qualitativa (Bigramas + Enquadramento)
bg_top <- if (exists("extrair_bigramas", mode = "function")) {
  extrair_bigramas(viol$titulo, top_n = 8, remover_genericos = TRUE)
} else {
  tibble(bigrama = character(), n = integer(), pct = numeric())
}

enq <- if (exists("classificar_enquadramento_violencia", mode = "function")) {
  classificar_enquadramento_violencia(viol$titulo)
} else {
  tibble(meio_instrumento = character(), espaco_territorio = character(), enquadramento_midiatico = character())
}

meio_tab <- enq %>%
  filter(meio_instrumento != "Não especificado") %>%
  count(meio_instrumento, sort = TRUE)

n_rio <- sum(enq$espaco_territorio == "Rio / embarcação (AM)", na.rm = TRUE)

# 5. Extracao Territorial (Zonas de Manaus x Municipios do Interior do AM)
tit_norm <- if (exists("normalizar_texto_qual", mode = "function")) {
  normalizar_texto_qual(viol$titulo)
} else {
  tolower(viol$titulo)
}

zonas_def <- c(
  "Zona Norte"   = "\\bzona norte\\b",
  "Zona Leste"   = "\\bzona leste\\b",
  "Zona Sul"     = "\\bzona sul\\b",
  "Zona Oeste"   = "\\bzona oeste\\b",
  "Centro-Sul"   = "\\bcentro sul\\b",
  "Centro-Oeste" = "\\bcentro oeste\\b",
  "Centro"       = "\\bcentro de manaus\\b|\\bno centro\\b"
)
zonas_tab <- tibble(
  zona = names(zonas_def),
  n = vapply(zonas_def, function(pat) sum(str_detect(tit_norm, pat)), integer(1))
) %>%
  filter(n > 0) %>%
  arrange(desc(n))

municipios_def <- c(
  "Manacapuru"             = "\\bmanacapuru\\b",
  "Parintins"              = "\\bparintins\\b",
  "Itacoatiara"            = "\\bitacoatiara\\b",
  "Tefé"                   = "\\btefe\\b",
  "Coari"                  = "\\bcoari\\b",
  "Tabatinga"              = "\\btabatinga\\b",
  "Maués"                  = "\\bmaues\\b",
  "Humaitá"                = "\\bhumaita\\b",
  "Iranduba"               = "\\biranduba\\b",
  "Presidente Figueiredo"  = "\\bpresidente figueiredo\\b",
  "Rio Preto da Eva"       = "\\brio preto da eva\\b",
  "Autazes"                = "\\bautazes\\b",
  "Borba"                  = "\\bborba\\b",
  "Lábrea"                 = "\\blabrea\\b",
  "Boca do Acre"           = "\\bboca do acre\\b",
  "Eirunepé"               = "\\beirunepe\\b",
  "São Gabriel da Cachoeira" = "\\bsao gabriel da cachoeira\\b",
  "Atalaia do Norte"       = "\\batalaia do norte\\b",
  "Benjamin Constant"      = "\\bbenjamin constant\\b",
  "Careiro"                = "\\bcareiro\\b",
  "Novo Airão"             = "\\bnovo airao\\b",
  "Manicoré"               = "\\bmanicore\\b",
  "Barcelos"               = "\\bbarcelos\\b",
  "Fonte Boa"              = "\\bfonte boa\\b",
  "Carauari"               = "\\bcarauari\\b",
  "Apuí"                   = "\\bapui\\b",
  "Nova Olinda do Norte"   = "\\bnova olinda do norte\\b"
)
interior_tab <- tibble(
  municipio = names(municipios_def),
  n = vapply(municipios_def, function(pat) sum(str_detect(tit_norm, pat)), integer(1))
) %>%
  filter(n > 0) %>%
  arrange(desc(n)) %>%
  slice_head(n = 10)

n_manaus_citado <- sum(str_detect(tit_norm, "\\bmanaus\\b|\\bzona (norte|leste|sul|oeste)\\b"))
n_interior_citado <- sum(str_detect(tit_norm, paste(municipios_def, collapse = "|")) | str_detect(tit_norm, "\\binterior do am\\b|\\binterior do amazonas\\b"))

# 6. Ultimas 100 manchetes violentas para tabela interativa de evidencias
recentes <- viol %>%
  filter(!is.na(data_publicacao)) %>%
  arrange(desc(data_publicacao)) %>%
  slice_head(n = 100) %>%
  transmute(
    data      = format(data_publicacao, "%d/%m/%Y"),
    portal    = as.character(portal),
    titulo    = as.character(titulo),
    url       = ifelse(is.na(url), "", as.character(url)),
    categoria = as.character(categoria),
    tipo      = as.character(tipo_principal),
    gravidade = tolower(as.character(gravidade))
  )

# Sintese narrativa automatica
top2_pct <- if (nrow(top_tipos) >= 2) round(sum(top_tipos$pct[1:2]), 1) else top_tipos$pct[1]
sintese_texto <- sprintf(
  "Entre <strong>%s</strong> e <strong>%s</strong>, o monitor consolidou <strong>%s notícias</strong> de %d portais do Amazonas, identificando <strong>%s registros de crimes violentos</strong> — dos quais <strong>%s (%s%%)</strong> correspondem a crimes letais violentos. Os dois tipos predominantes, <strong>%s</strong> (%d) e <strong>%s</strong> (%d), concentram <strong>%s%%</strong> das ocorrências violentas, com pico mensal em <strong>%s</strong>.",
  dmin, dmax,
  format(n_total, big.mark = ".", decimal.mark = ","),
  n_portais,
  format(n_viol, big.mark = ".", decimal.mark = ","),
  format(n_letais, big.mark = ".", decimal.mark = ","),
  format(pct_letal, decimal.mark = ","),
  htmlEscape(top_tipos$tipo_principal[1]), top_tipos$n[1],
  htmlEscape(top_tipos$tipo_principal[min(2, nrow(top_tipos))]), top_tipos$n[min(2, nrow(top_tipos))],
  format(top2_pct, decimal.mark = ","),
  htmlEscape(pico_mes_lbl)
)

# 7. Evolucao Anual na Decada + Marcos de Entrada dos Portais
marcos_entrada <- if (exists("obter_marcos_entrada_portais", mode = "function")) {
  obter_marcos_entrada_portais(df) %>%
    transmute(
      portal        = portal,
      label         = portal_label,
      mes_ano       = format(primeira_data, "%m/%Y"),
      primeira_data = format(primeira_data, "%d/%m/%Y"),
      ano_continuo  = ano_inicio_continuo,
      total         = total_noticias
    )
} else {
  tibble()
}

coortes_js <- if (exists("calcular_evolucao_anual", mode = "function")) {
  lapply(c("longa_2017", "multiportal_2022", "todos"), function(cid) {
    ev <- calcular_evolucao_anual(df, coorte = cid, apenas_violentos = TRUE, eventos_unicos = FALSE)
    list(
      id        = cid,
      label     = COORTES_ANUAIS[[cid]]$label,
      descricao = COORTES_ANUAIS[[cid]]$descricao,
      cagr_pct  = ev$cagr_pct,
      mk_tau    = ev$tendencia$tau,
      mk_p      = ev$tendencia$p_valor,
      mk_sen    = ev$tendencia$inclinacao_sen,
      mk_dir    = ev$tendencia$direcao,
      tabela    = ev$tabela
    )
  }) %>% stats::setNames(c("longa_2017", "multiportal_2022", "todos"))
} else {
  list()
}

# JSON para Chart.js + tabelas/filtros client-side
js_data <- toJSON(list(
  daily         = serie_diaria_portal,
  portais       = sort(unique(serie_diaria_portal$portal)),
  marcos        = marcos_entrada,
  coortes       = coortes_js,
  tipos_labels  = top_tipos$tipo_principal,
  tipos_values  = top_tipos$n,
  tipos_colors  = top_tipos$cor,
  bg_labels     = bg_top$bigrama,
  bg_values     = bg_top$n,
  meio_labels   = meio_tab$meio_instrumento,
  meio_values   = meio_tab$n,
  portal_labels = por_portal$portal,
  portal_values = por_portal$n,
  zonas_labels  = zonas_tab$zona,
  zonas_values  = zonas_tab$n,
  inter_labels  = interior_tab$municipio,
  inter_values  = interior_tab$n,
  recentes      = recentes
), auto_unbox = FALSE)

html_tpl <- r'---(<!DOCTYPE html>
<html lang="pt-BR">
<head>
  <meta charset="UTF-8" />
  <meta name="viewport" content="width=device-width, initial-scale=1.0" />
  <title>Monitor de Crimes Violentos — Amazonas | NuPeC &amp; LAMAPP (UFAM)</title>
  <meta name="description" content="Observatório experimental de monitoramento automatizado, análise quantitativa e qualitativa de notícias sobre crimes violentos no Amazonas (UFAM/ICET/NuPeC/LAMAPP)." />
  <!-- Open Graph / Compartilhamento Social -->
  <meta property="og:type" content="website" />
  <meta property="og:title" content="Monitor de Crimes Violentos — Amazonas (UFAM / NuPeC / LAMAPP)" />
  <meta property="og:description" content="Indicadores interativos, evolução temporal diária/semanal/mensal e análise textual quali-quanti da violência noticiada no Amazonas." />
  <meta property="og:url" content="https://professorhidelbrando.github.io/crimes_am/" />
  <meta property="og:image" content="https://professorhidelbrando.github.io/crimes_am/assets/logo_nupec.jpg" />
  <meta name="twitter:card" content="summary_large_image" />
  <link rel="preconnect" href="https://fonts.googleapis.com" />
  <link rel="preconnect" href="https://fonts.gstatic.com" crossorigin />
  <link href="https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=Merriweather:wght@700&display=swap" rel="stylesheet" />
  <script src="https://cdn.jsdelivr.net/npm/chart.js@4.4.3/dist/chart.umd.min.js"></script>
  <style>
    :root {
      --navy: #1B365D;
      --navy-dark: #132642;
      --teal: #0F766E;
      --crimson: #991B1B;
      --sienna: #C2410C;
      --ochre: #B45309;
      --bg: #F8F9FA;
      --card: #FFFFFF;
      --ctrl-bg: #F1F5F9;
      --border: #E2E8F0;
      --text: #0F172A;
      --muted: #475569;
    }
    [data-theme="dark"] {
      --bg: #0B1220;
      --card: #111C2E;
      --ctrl-bg: #17253B;
      --border: #243550;
      --text: #F1F5F9;
      --muted: #94A3B8;
    }
    * { box-sizing: border-box; }
    body {
      margin: 0;
      font-family: "Inter", system-ui, -apple-system, sans-serif;
      background: var(--bg);
      color: var(--text);
      line-height: 1.6;
      -webkit-font-smoothing: antialiased;
      transition: background 0.2s ease, color 0.2s ease;
    }
    a { color: var(--teal); text-decoration: none; }
    [data-theme="dark"] a { color: #5EEAD4; }
    a:hover { text-decoration: underline; }

    /* Top Nav */
    .topbar {
      background: var(--navy-dark);
      color: #fff;
      border-bottom: 3px solid var(--teal);
      position: sticky;
      top: 0;
      z-index: 50;
    }
    .topbar-inner {
      max-width: 1180px;
      margin: 0 auto;
      padding: 11px 20px;
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 14px;
      flex-wrap: wrap;
    }
    .brand { font-weight: 700; font-size: 0.96rem; color: #fff; }
    .nav-links {
      display: flex;
      gap: 16px;
      align-items: center;
      font-size: 0.86rem;
      flex-wrap: wrap;
    }
    .nav-links a { color: #CBD5E1; font-weight: 500; }
    .nav-links a:hover { color: #fff; text-decoration: none; }
    .btn-nav {
      background: var(--teal);
      color: #fff !important;
      padding: 6px 13px;
      border-radius: 8px;
      font-weight: 600 !important;
    }
    .btn-theme {
      background: rgba(255,255,255,0.12);
      color: #fff;
      border: 1px solid rgba(255,255,255,0.25);
      border-radius: 8px;
      padding: 5px 10px;
      font-size: 0.82rem;
      cursor: pointer;
    }

    /* Hero */
    .hero {
      background: linear-gradient(135deg, var(--navy-dark) 0%, var(--navy) 70%, #234678 100%);
      color: #fff;
      padding: 48px 20px 40px;
    }
    .container { max-width: 1180px; margin: 0 auto; padding: 0 20px; }
    .hero-badge {
      display: inline-block;
      background: rgba(15, 118, 110, 0.28);
      border: 1px solid rgba(94, 234, 212, 0.4);
      color: #99F6E4;
      font-size: 0.75rem;
      font-weight: 600;
      letter-spacing: 0.06em;
      text-transform: uppercase;
      padding: 4px 12px;
      border-radius: 999px;
      margin-bottom: 14px;
    }
    .hero h1 {
      font-family: "Merriweather", Georgia, serif;
      font-size: clamp(1.8rem, 3.2vw, 2.55rem);
      line-height: 1.22;
      margin: 0 0 12px;
      max-width: 820px;
    }
    .hero p.lead {
      font-size: 1.03rem;
      color: #E2E8F0;
      max-width: 760px;
      margin: 0 0 24px;
    }
    .hero-actions { display: flex; gap: 12px; flex-wrap: wrap; margin-bottom: 26px; }
    .btn {
      display: inline-flex;
      align-items: center;
      gap: 8px;
      padding: 11px 19px;
      border-radius: 10px;
      font-weight: 600;
      font-size: 0.92rem;
      transition: transform 0.15s ease;
    }
    .btn:hover { transform: translateY(-1px); text-decoration: none; }
    .btn-primary { background: var(--teal); color: #fff !important; }
    .btn-outline { background: rgba(255,255,255,0.1); color: #fff !important; border: 1px solid rgba(255,255,255,0.3); }
    .hero-logos {
      display: flex;
      align-items: center;
      gap: 14px;
      flex-wrap: wrap;
      padding-top: 16px;
      border-top: 1px solid rgba(255,255,255,0.14);
    }
    .hero-logos img {
      height: 38px;
      background: rgba(255,255,255,0.96);
      padding: 4px 8px;
      border-radius: 8px;
      object-fit: contain;
    }
    .hero-meta { margin-left: auto; font-size: 0.8rem; color: #CBD5E1; }

    /* Sections */
    main { padding: 34px 0 60px; }
    section { margin-bottom: 42px; }
    .section-kicker {
      font-size: 0.74rem;
      font-weight: 700;
      text-transform: uppercase;
      letter-spacing: 0.08em;
      color: var(--teal);
      margin-bottom: 4px;
    }
    [data-theme="dark"] .section-kicker { color: #5EEAD4; }
    h2.section-title {
      font-family: "Merriweather", Georgia, serif;
      font-size: 1.42rem;
      color: var(--navy);
      margin: 0 0 14px;
    }
    [data-theme="dark"] h2.section-title { color: #E2E8F0; }

    /* Executive Brief */
    .story-brief {
      background: var(--card);
      border: 1px solid var(--border);
      border-left: 4px solid var(--teal);
      border-radius: 10px;
      padding: 18px 22px;
      margin-bottom: 22px;
      box-shadow: 0 2px 6px rgba(15,23,42,0.04);
    }
    .story-brief p { margin: 4px 0 0; font-size: 0.97rem; color: var(--text); }

    /* KPI Grid */
    .kpi-grid {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(220px, 1fr));
      gap: 16px;
      margin-bottom: 24px;
    }
    .kpi-card {
      background: var(--card);
      border: 1px solid var(--border);
      border-left: 4px solid var(--navy);
      border-radius: 10px;
      padding: 16px 18px;
      box-shadow: 0 1px 4px rgba(15,23,42,0.04);
    }
    .kpi-card.letal { border-left-color: var(--crimson); }
    .kpi-card.teal  { border-left-color: var(--teal); }
    .kpi-label {
      font-size: 0.73rem;
      font-weight: 600;
      text-transform: uppercase;
      letter-spacing: 0.05em;
      color: var(--muted);
    }
    .kpi-value { font-size: 1.85rem; font-weight: 700; color: var(--text); margin: 4px 0; line-height: 1.15; }
    .kpi-card.letal .kpi-value { color: var(--crimson); }
    [data-theme="dark"] .kpi-card.letal .kpi-value { color: #F87171; }
    .kpi-sub { font-size: 0.8rem; color: var(--muted); }

    /* Chart Cards */
    .grid-2 {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(360px, 1fr));
      gap: 20px;
    }
    .card {
      background: var(--card);
      border: 1px solid var(--border);
      border-radius: 12px;
      padding: 20px 22px;
      box-shadow: 0 2px 8px rgba(15,23,42,0.04);
    }
    .card-head {
      display: flex;
      align-items: flex-start;
      justify-content: space-between;
      gap: 10px;
      margin-bottom: 4px;
    }
    .card h3 { margin: 0; font-size: 1.03rem; color: var(--navy); }
    [data-theme="dark"] .card h3 { color: #E2E8F0; }
    .card .takeaway { font-size: 0.84rem; color: var(--muted); margin: 4px 0 14px; }
    .btn-png {
      background: var(--ctrl-bg);
      color: var(--muted);
      border: 1px solid var(--border);
      border-radius: 7px;
      padding: 4px 9px;
      font-size: 0.74rem;
      font-weight: 600;
      cursor: pointer;
      white-space: nowrap;
    }
    .btn-png:hover { border-color: var(--teal); color: var(--teal); }
    .chart-wrap { position: relative; height: 300px; }
    .chart-wrap-lg { position: relative; height: 360px; }

    /* Controles dinamicos */
    .controls-bar {
      display: flex;
      flex-wrap: wrap;
      gap: 10px;
      align-items: center;
      justify-content: space-between;
      background: var(--ctrl-bg);
      border: 1px solid var(--border);
      border-radius: 10px;
      padding: 10px 14px;
      margin-bottom: 14px;
    }
    .ctrl-group { display: flex; align-items: center; gap: 6px; flex-wrap: wrap; }
    .ctrl-label {
      font-size: 0.73rem;
      font-weight: 700;
      text-transform: uppercase;
      letter-spacing: 0.05em;
      color: var(--muted);
      margin-right: 4px;
    }
    .seg-btn {
      border: 1px solid var(--border);
      background: var(--card);
      color: var(--text);
      padding: 5px 11px;
      border-radius: 7px;
      font-size: 0.8rem;
      font-weight: 600;
      cursor: pointer;
    }
    .seg-btn:hover { border-color: var(--teal); color: var(--teal); }
    .seg-btn.active { background: var(--navy); border-color: var(--navy); color: #fff; }
    .ctrl-select, .ctrl-input {
      border: 1px solid var(--border);
      background: var(--card);
      color: var(--text);
      padding: 6px 10px;
      border-radius: 7px;
      font-size: 0.84rem;
    }
    .ctrl-input { min-width: 240px; flex: 1; }
    .ctrl-check {
      display: inline-flex;
      align-items: center;
      gap: 5px;
      font-size: 0.8rem;
      font-weight: 500;
      color: var(--text);
      cursor: pointer;
    }
    .dynamic-kpis {
      display: flex;
      flex-wrap: wrap;
      gap: 14px;
      margin-bottom: 12px;
      font-size: 0.83rem;
      color: var(--muted);
    }
    .dynamic-kpis strong { color: var(--text); }
    .dynamic-kpis .tag-pico { color: var(--crimson); font-weight: 700; }
    [data-theme="dark"] .dynamic-kpis .tag-pico { color: #F87171; }

    /* Tabela de Evidencias */
    .table-wrap { overflow-x: auto; max-height: 440px; overflow-y: auto; border: 1px solid var(--border); border-radius: 8px; }
    table.ev-table { width: 100%; border-collapse: collapse; font-size: 0.85rem; }
    table.ev-table th {
      position: sticky;
      top: 0;
      background: var(--ctrl-bg);
      color: var(--muted);
      text-align: left;
      padding: 9px 11px;
      font-size: 0.75rem;
      text-transform: uppercase;
      letter-spacing: 0.04em;
      border-bottom: 1px solid var(--border);
    }
    table.ev-table td { padding: 9px 11px; border-bottom: 1px solid var(--border); vertical-align: top; }
    table.ev-table tr:hover td { background: var(--ctrl-bg); }
    .grav-pill {
      display: inline-block;
      padding: 2px 8px;
      border-radius: 999px;
      font-size: 0.72rem;
      font-weight: 600;
      color: #fff;
      text-transform: capitalize;
      white-space: nowrap;
    }
    .g-extrema { background: #991B1B; }
    .g-muito-alta { background: #C2410C; }
    .g-alta { background: #B45309; }
    .g-media { background: #1D4ED8; }
    .g-outros { background: #64748B; }
    mark.hl { background: #FEF08A; color: #0F172A; padding: 0 3px; border-radius: 3px; }

    /* Pipeline Steps & Citacao */
    .steps-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(240px, 1fr)); gap: 16px; }
    .step-card {
      background: var(--card);
      border: 1px solid var(--border);
      border-top: 3px solid var(--navy);
      border-radius: 10px;
      padding: 18px;
    }
    .step-num {
      display: inline-block;
      background: var(--navy);
      color: #fff;
      font-size: 0.74rem;
      font-weight: 700;
      padding: 2px 9px;
      border-radius: 999px;
      margin-bottom: 8px;
    }
    .step-card h4 { margin: 0 0 6px; color: var(--navy); font-size: 0.96rem; }
    [data-theme="dark"] .step-card h4 { color: #E2E8F0; }
    .step-card p { margin: 0; font-size: 0.85rem; color: var(--muted); }

    .callout {
      background: var(--navy-dark);
      color: #F8FAFC;
      border-radius: 12px;
      border-left: 4px solid var(--teal);
      padding: 22px 26px;
    }
    .callout h3 { margin: 0 0 8px; color: #fff; font-size: 1.06rem; }
    .callout ul { margin: 0; padding-left: 20px; color: #E2E8F0; font-size: 0.89rem; }
    .callout li { margin-bottom: 6px; }

    .cite-box {
      background: var(--ctrl-bg);
      border: 1px solid var(--border);
      border-radius: 8px;
      padding: 12px 14px;
      font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace;
      font-size: 0.8rem;
      white-space: pre-wrap;
      color: var(--text);
      margin: 8px 0 0;
    }

    .team-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(280px, 1fr)); gap: 16px; }

    footer {
      background: var(--navy-dark);
      color: #94A3B8;
      padding: 24px 20px;
      font-size: 0.84rem;
      text-align: center;
      border-top: 3px solid var(--teal);
    }
    footer a { color: #5EEAD4; }

    @media (max-width: 640px) {
      .grid-2 { grid-template-columns: 1fr; }
      .hero-meta { margin-left: 0; width: 100%; }
    }
  </style>
</head>
<body>
  <header class="topbar">
    <div class="topbar-inner">
      <div class="brand">Monitor de Crimes Violentos — AM</div>
      <nav class="nav-links">
        <a href="#indicadores">Indicadores</a>
        <a href="#territorio">Território</a>
        <a href="#qualitativa">Textual</a>
        <a href="#evidencias">Evidências</a>
        <a href="#metodologia">Metodologia</a>
        <a href="#citar">Como Citar</a>
        <button type="button" id="btnTheme" class="btn-theme" aria-label="Alternar tema claro ou escuro">🌙 Escuro</button>
        <a class="btn-nav" href="https://hidelbrando-ufam.shinyapps.io/crimes_am/" target="_blank" rel="noopener">App Shiny ↗</a>
      </nav>
    </div>
  </header>

  <section class="hero">
    <div class="container">
      <span class="hero-badge">Observatório Experimental · Versão 1.5.0 · UFAM / ICET</span>
      <h1>Monitor de Crimes Violentos no Amazonas</h1>
      <p class="lead">
        Ciência de dados aplicada, mineração textual quali-quanti e pesquisa operacional para acompanhar a cobertura midiática de crimes violentos no estado do Amazonas.
      </p>
      <div class="hero-actions">
        <a class="btn btn-primary" href="https://hidelbrando-ufam.shinyapps.io/crimes_am/" target="_blank" rel="noopener">
          Explorar Painel Interativo (Shiny) ↗
        </a>
        <a class="btn btn-outline" href="https://github.com/professorhidelbrando/crimes_am" target="_blank" rel="noopener">
          Repositório &amp; Código Aberto (GitHub)
        </a>
      </div>
      <div class="hero-logos">
        <img src="assets/logo_lamapp.jpg" alt="LAMAPP" />
        <img src="assets/logo_nupec.jpg" alt="NuPeC" />
        <img src="assets/Logo_UFAM.png" alt="UFAM" />
        <img src="assets/Logomarca ICET sem fundo PNG P.png" alt="ICET" />
        <span class="hero-meta">Base atualizada: {{ATUALIZADO_EM}} · Período: {{DMIN}} a {{DMAX}}</span>
      </div>
    </div>
  </section>

  <main class="container">
    <!-- 1. Piramide Invertida -->
    <section id="indicadores">
      <div class="story-brief">
        <div class="section-kicker">Síntese Executiva</div>
        <p>{{SINTESE_TEXTO}}</p>
      </div>

      <div class="kpi-grid">
        <div class="kpi-card">
          <div class="kpi-label">Notícias consolidadas</div>
          <div class="kpi-value">{{N_TOTAL}}</div>
          <div class="kpi-sub">{{DMIN}} a {{DMAX}}</div>
        </div>
        <div class="kpi-card">
          <div class="kpi-label">Crimes violentos</div>
          <div class="kpi-value">{{N_VIOL}}</div>
          <div class="kpi-sub">Recorte classificado pelo pipeline</div>
        </div>
        <div class="kpi-card letal">
          <div class="kpi-label">Crimes letais (CLV)</div>
          <div class="kpi-value">{{N_LETAIS}}</div>
          <div class="kpi-sub">{{PCT_LETAL}}% dos crimes violentos</div>
        </div>
        <div class="kpi-card teal">
          <div class="kpi-label">Portais monitorados</div>
          <div class="kpi-value">{{N_PORTAIS}}</div>
          <div class="kpi-sub">A Crítica · D24AM · Em Tempo · G1 AM</div>
        </div>
      </div>

      <div class="card" style="margin-bottom:20px;">
        <div class="card-head">
          <h3>Evolução Temporal Interativa (Dia a Dia, Semanal ou Mensal)</h3>
          <button type="button" class="btn-png" data-export="chartSerie">⬇ PNG</button>
        </div>
        <p class="takeaway" id="takeawaySerieDinamica">Pico mensal registrado em {{PICO_MES_LBL}}.</p>

        <div class="controls-bar">
          <div class="ctrl-group" role="group" aria-label="Escala temporal">
            <span class="ctrl-label">Escala:</span>
            <button type="button" class="seg-btn active" data-scale="day">Diária</button>
            <button type="button" class="seg-btn" data-scale="week">Semanal</button>
            <button type="button" class="seg-btn" data-scale="month">Mensal</button>
          </div>
          <div class="ctrl-group" role="group" aria-label="Janela de tempo">
            <span class="ctrl-label">Janela:</span>
            <button type="button" class="seg-btn" data-window="30">30d</button>
            <button type="button" class="seg-btn active" data-window="90">90d</button>
            <button type="button" class="seg-btn" data-window="180">6m</button>
            <button type="button" class="seg-btn" data-window="all">Tudo</button>
          </div>
          <div class="ctrl-group">
            <span class="ctrl-label">Portal:</span>
            <select id="selPortal" class="ctrl-select" aria-label="Filtrar por portal">
              <option value="ALL">Todos os portais</option>
            </select>
          </div>
          <div class="ctrl-group">
            <label class="ctrl-check"><input type="checkbox" id="chkMM" checked /> Média móvel (7)</label>
            <label class="ctrl-check"><input type="checkbox" id="chkAcum" /> Acumulada</label>
          </div>
        </div>

        <div class="dynamic-kpis" id="dynStats"></div>
        <div class="chart-wrap-lg"><canvas id="chartSerie"></canvas></div>
      </div>

      <!-- Evolucao na Decada (Ano a Ano) com Marcos de Entrada dos Portais -->
      <div class="card" style="margin-bottom:18px;" id="anual">
        <div class="card-head">
          <h3>Evolução na Década (Ano a Ano) &amp; Marcos de Entrada dos Portais</h3>
          <button type="button" class="btn-png" data-export="chartAnual">⬇ PNG</button>
        </div>
        <p class="takeaway" id="anualTakeaway">Comparação anual com controle de coorte balanceada, Δ% YoY, letalidade e indicação do início de cada portal.</p>

        <div class="controls-bar" style="margin-bottom:10px;">
          <div class="ctrl-group" role="group" aria-label="Coorte anual">
            <span class="ctrl-label">Coorte:</span>
            <button type="button" class="seg-btn active" data-coorte="longa_2017">Longa 2017–2026 (2 portais)</button>
            <button type="button" class="seg-btn" data-coorte="multiportal_2022">Multiportal 2022–2026 (3 portais)</button>
            <button type="button" class="seg-btn" data-coorte="todos">Todos os portais (2016–2026)</button>
          </div>
          <div class="ctrl-group">
            <label class="ctrl-check"><input type="checkbox" id="chkMarcos" checked /> Apontar entrada dos portais</label>
          </div>
        </div>

        <div class="dynamic-kpis" id="anualMarcos" style="gap:8px; margin-bottom:10px;"></div>
        <div class="dynamic-kpis" id="anualStats"></div>
        <div class="chart-wrap-lg"><canvas id="chartAnual"></canvas></div>
      </div>

      <div class="grid-2">
        <div class="card">
          <div class="card-head">
            <h3>Principais Tipos de Crime (cor = gravidade)</h3>
            <button type="button" class="btn-png" data-export="chartTipos">⬇ PNG</button>
          </div>
          <p class="takeaway">Cores semânticas destacam gravidade extrema (vermelho) e muito alta (terracota).</p>
          <div class="chart-wrap"><canvas id="chartTipos"></canvas></div>
        </div>
        <div class="card">
          <div class="card-head">
            <h3>Cobertura por Portal Monitorado</h3>
            <button type="button" class="btn-png" data-export="chartPortais">⬇ PNG</button>
          </div>
          <p class="takeaway">Distribuição de registros violentos entre os quatro portais acompanhados no Amazonas.</p>
          <div class="chart-wrap"><canvas id="chartPortais"></canvas></div>
        </div>
      </div>
    </section>

    <!-- 2. Exploracao Territorial -->
    <section id="territorio">
      <div class="section-kicker">Geografia da Cobertura</div>
      <h2 class="section-title">Território: Zonas de Manaus × Interior do Amazonas</h2>
      <div class="story-brief" style="margin-bottom:18px;">
        <p>Nas manchetes violentas com referência geográfica explícita, foram identificadas <strong>{{N_MANAUS}} menções a Manaus / zonas urbanas</strong> e <strong>{{N_INTERIOR}} menções a municípios do interior do AM</strong> (além de <strong>{{N_RIO}} registros em ambiente fluvial/embarcações</strong>).</p>
      </div>
      <div class="grid-2">
        <div class="card">
          <div class="card-head">
            <h3>Zonas de Manaus Mais Citadas</h3>
            <button type="button" class="btn-png" data-export="chartZonas">⬇ PNG</button>
          </div>
          <p class="takeaway">Frequência de menções explícitas às zonas administrativas da capital nas manchetes.</p>
          <div class="chart-wrap"><canvas id="chartZonas"></canvas></div>
        </div>
        <div class="card">
          <div class="card-head">
            <h3>Municípios do Interior do AM Mais Citados</h3>
            <button type="button" class="btn-png" data-export="chartInterior">⬇ PNG</button>
          </div>
          <p class="takeaway">Top 10 municípios do interior amazonense mencionados nas notícias violentas.</p>
          <div class="chart-wrap"><canvas id="chartInterior"></canvas></div>
        </div>
      </div>
    </section>

    <!-- 3. Analise Qualitativa / Textual -->
    <section id="qualitativa">
      <div class="section-kicker">Abordagem Quanti-Quali</div>
      <h2 class="section-title">Mineração Textual e Enquadramento da Violência</h2>
      <div class="grid-2">
        <div class="card">
          <div class="card-head">
            <h3>Bigramas Dominantes (Modus Operandi &amp; Território)</h3>
            <button type="button" class="btn-png" data-export="chartBigramas">⬇ PNG</button>
          </div>
          <p class="takeaway">Pares consecutivos de termos preservam contexto criminal e territorial (superando nuvens de palavras soltas).</p>
          <div class="chart-wrap"><canvas id="chartBigramas"></canvas></div>
        </div>
        <div class="card">
          <div class="card-head">
            <h3>Meio / Instrumento Explícito nas Manchetes</h3>
            <button type="button" class="btn-png" data-export="chartMeio">⬇ PNG</button>
          </div>
          <p class="takeaway">Codificação temática qualitativa dos instrumentos citados nas notícias violentas.</p>
          <div class="chart-wrap"><canvas id="chartMeio"></canvas></div>
        </div>
      </div>
    </section>

    <!-- 4. Evidencias Qualitativas (Ultimas 100 Manchetes) -->
    <section id="evidencias">
      <div class="section-kicker">Transparência &amp; KWIC</div>
      <h2 class="section-title">Amostra Interativa de Evidências (Últimas 100 Manchetes Violentas)</h2>
      <div class="card">
        <div class="controls-bar">
          <input type="text" id="evBusca" class="ctrl-input" placeholder="Buscar palavra-chave nas manchetes (ex.: zona leste, arma, facção)..." aria-label="Buscar manchetes" />
          <div class="ctrl-group">
            <span class="ctrl-label">Gravidade:</span>
            <select id="evGrav" class="ctrl-select" aria-label="Filtrar por gravidade">
              <option value="ALL">Todas</option>
              <option value="extrema">Extrema</option>
              <option value="muito alta">Muito alta</option>
              <option value="alta">Alta</option>
              <option value="media">Média</option>
            </select>
          </div>
          <span id="evCount" style="font-size:0.82rem; color:var(--muted); font-weight:600;"></span>
        </div>
        <div class="table-wrap">
          <table class="ev-table">
            <thead>
              <tr>
                <th>Data</th>
                <th>Portal</th>
                <th>Manchete (clique para abrir a fonte)</th>
                <th>Tipo</th>
                <th>Gravidade</th>
              </tr>
            </thead>
            <tbody id="evBody"></tbody>
          </table>
        </div>
      </div>
    </section>

    <!-- 5. Metodologia -->
    <section id="metodologia">
      <div class="section-kicker">Arquitetura &amp; Rigor Científico</div>
      <h2 class="section-title">Fluxo Metodológico (v1.4.2)</h2>
      <div class="steps-grid" style="margin-bottom:20px;">
        <div class="step-card">
          <span class="step-num">Etapa 1</span>
          <h4>Coleta Multiportal Assíncrona</h4>
          <p>Scraping em 4 portais locais com isolamento de falhas, extração segura de datas ISO-8601 e execução em segundo plano.</p>
        </div>
        <div class="step-card">
          <span class="step-num">Etapa 2</span>
          <h4>Padronização &amp; Deduplicação</h4>
          <p>Leitura tolerante a tipos, deduplicação exata e por janela temporal configurável, com persistência CSV + SQLite opcional.</p>
        </div>
        <div class="step-card">
          <span class="step-num">Etapa 3</span>
          <h4>Classificação + Auditoria HITL</h4>
          <p>Regras heurísticas refinadas e NLP com preservação automática de validações manuais a cada reprocessamento.</p>
        </div>
        <div class="step-card">
          <span class="step-num">Etapa 4</span>
          <h4>Storytelling &amp; Análise Textual</h4>
          <p>Painel interativo Shiny e portal HTML com síntese narrativa, médias móveis, território, bigramas, TF-IDF e KWIC.</p>
        </div>
      </div>

      <div class="callout">
        <h3>Nota Metodológica e Ética em Pesquisa</h3>
        <ul>
          <li><strong>Unidade de análise:</strong> notícia publicada em portal jornalístico local — não substitui boletins de ocorrência nem estatísticas oficiais da SSP-AM.</li>
          <li><strong>Viés de seleção midiática:</strong> os indicadores refletem a cobertura da imprensa e podem ser afetados por mudanças editoriais ou lacunas de coleta.</li>
          <li><strong>Reprodutibilidade aberta:</strong> código-fonte sob licença MIT, suíte automatizada de 69 testes e integração contínua no GitHub Actions.</li>
        </ul>
      </div>
    </section>

    <!-- 6. Como Citar -->
    <section id="citar">
      <div class="section-kicker">Crédito Científico</div>
      <h2 class="section-title">Como Citar este Observatório</h2>
      <div class="grid-2">
        <div class="card">
          <div class="card-head">
            <h3>Formato ABNT</h3>
            <button type="button" class="btn-png" data-copy="citeAbnt">📋 Copiar</button>
          </div>
          <pre class="cite-box" id="citeAbnt">RODRIGUES, Hidelbrando Ferreira; SOUZA, Luiz Antônio Nascimento de; MENDONÇA, Tiago dos Santos; SILVA, Gisele Pena da. Monitor de Crimes Violentos — Amazonas (crimes_am, v1.4.2). Manaus: NuPeC / LAMAPP / UFAM / ICET, 2026. Disponível em: https://professorhidelbrando.github.io/crimes_am/.</pre>
        </div>
        <div class="card">
          <div class="card-head">
            <h3>Formato BibTeX</h3>
            <button type="button" class="btn-png" data-copy="citeBib">📋 Copiar</button>
          </div>
          <pre class="cite-box" id="citeBib">@misc{crimes_am_2026,
  author       = {Rodrigues, Hidelbrando Ferreira and Souza, Luiz Ant{\^o}nio Nascimento de and Mendon{\c{c}}a, Tiago dos Santos and Silva, Gisele Pena da},
  title        = {Monitor de Crimes Violentos -- Amazonas (crimes\_am)},
  year         = {2026},
  version      = {1.4.2},
  publisher    = {NuPeC / LAMAPP / UFAM / ICET},
  url          = {https://professorhidelbrando.github.io/crimes_am/}
}</pre>
        </div>
      </div>
    </section>

    <!-- 7. Equipe e Parcerias -->
    <section id="equipe">
      <div class="section-kicker">Governança Institucional</div>
      <h2 class="section-title">Equipe e Parcerias</h2>
      <div class="team-grid">
        <div class="card">
          <h3>Coordenação Científica</h3>
          <p class="takeaway" style="margin-bottom:0;">
            Dr. Hidelbrando Ferreira Rodrigues (UFAM / ICET)<br/>
            Dr. Luiz Antônio Nascimento de Souza (UFAM / NuPeC)
          </p>
        </div>
        <div class="card">
          <h3>Equipe Técnica</h3>
          <p class="takeaway" style="margin-bottom:0;">
            Tiago dos Santos Mendonça (Engenharia de Software)<br/>
            Gisele Pena da Silva (Engenharia de Produção)
          </p>
        </div>
        <div class="card">
          <h3>Laboratórios &amp; Apoio</h3>
          <p class="takeaway" style="margin-bottom:0;">
            <a href="https://lamapp-tec.vercel.app/" target="_blank" rel="noopener">LAMAPP</a> ·
            <a href="https://www.nupec.ufam.edu.br/" target="_blank" rel="noopener">NuPeC</a> ·
            <a href="https://ufam.edu.br/" target="_blank" rel="noopener">UFAM</a> ·
            <a href="https://www.icet.ufam.edu.br/" target="_blank" rel="noopener">ICET</a> ·
            <a href="https://tropadosamigos.org" target="_blank" rel="noopener">Tropa dos Amigos Podcast</a>
          </p>
        </div>
      </div>
    </section>
  </main>

  <footer>
    Monitor de Crimes Violentos — Amazonas · NuPeC / LAMAPP / UFAM / ICET · Licença MIT ·
    <a href="https://hidelbrando-ufam.shinyapps.io/crimes_am/" target="_blank" rel="noopener">App Shiny</a> ·
    <a href="https://github.com/professorhidelbrando/crimes_am" target="_blank" rel="noopener">GitHub</a>
  </footer>

  <script>
    const D = {{JS_DATA}};

    // 1. Modo Claro / Escuro com persistencia
    const btnTheme = document.getElementById("btnTheme");
    function applyTheme(t) {
      document.documentElement.setAttribute("data-theme", t);
      btnTheme.textContent = t === "dark" ? "☀️ Claro" : "🌙 Escuro";
      try { localStorage.setItem("crimes_am_theme", t); } catch (e) {}
    }
    const savedTheme = (() => { try { return localStorage.getItem("crimes_am_theme"); } catch (e) { return null; } })();
    if (savedTheme === "dark") applyTheme("dark");
    btnTheme.addEventListener("click", () => {
      const cur = document.documentElement.getAttribute("data-theme") === "dark" ? "light" : "dark";
      applyTheme(cur);
    });

    // 2. Exportacao de graficos em PNG com fundo branco limpo
    document.querySelectorAll("[data-export]").forEach(btn => {
      btn.addEventListener("click", () => {
        const id = btn.dataset.export;
        const srcCanvas = document.getElementById(id);
        if (!srcCanvas) return;
        const tmp = document.createElement("canvas");
        tmp.width = srcCanvas.width;
        tmp.height = srcCanvas.height;
        const ctx = tmp.getContext("2d");
        ctx.fillStyle = "#FFFFFF";
        ctx.fillRect(0, 0, tmp.width, tmp.height);
        ctx.drawImage(srcCanvas, 0, 0);
        const link = document.createElement("a");
        link.download = `crimes_am_${id}.png`;
        link.href = tmp.toDataURL("image/png");
        link.click();
      });
    });

    // 3. Copiar citacao (ABNT / BibTeX)
    document.querySelectorAll("[data-copy]").forEach(btn => {
      btn.addEventListener("click", async () => {
        const el = document.getElementById(btn.dataset.copy);
        if (!el) return;
        try {
          await navigator.clipboard.writeText(el.textContent.trim());
          const orig = btn.textContent;
          btn.textContent = "✓ Copiado";
          setTimeout(() => { btn.textContent = orig; }, 1600);
        } catch (e) {}
      });
    });

    // 4. Evolucao Temporal Dinamica (Diaria / Semanal / Mensal)
    const selPortal = document.getElementById("selPortal");
    (D.portais || []).forEach(p => {
      const opt = document.createElement("option");
      opt.value = p;
      opt.textContent = p;
      selPortal.appendChild(opt);
    });

    const state = { scale: "day", window: "90", portal: "ALL", mm: true, acum: false };
    let chartSerie = null;
    const MESES = ["Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez"];

    function parseISO(s) { const [y, m, d] = s.split("-").map(Number); return new Date(Date.UTC(y, m - 1, d)); }
    function fmtISO(dt) { return dt.toISOString().slice(0, 10); }
    function fmtBR(iso) { const [y, m, d] = iso.split("-"); return `${d}/${m}/${y}`; }
    function bucketKey(iso, scale) {
      if (scale === "day") return iso;
      if (scale === "month") return iso.slice(0, 7) + "-01";
      const dt = parseISO(iso);
      const day = dt.getUTCDay();
      dt.setUTCDate(dt.getUTCDate() + (day === 0 ? -6 : 1 - day));
      return fmtISO(dt);
    }
    function bucketLabel(key, scale) {
      const [y, m, d] = key.split("-");
      return scale === "month" ? `${MESES[Number(m) - 1]}/${y}` : `${d}/${m}/${y.slice(2)}`;
    }
    function movingAvg(arr, k) {
      return arr.map((_, i) => {
        const sl = arr.slice(Math.max(0, i - k + 1), i + 1);
        return Number((sl.reduce((a, b) => a + b, 0) / sl.length).toFixed(2));
      });
    }

    function renderSerieDinamica() {
      const rows = (D.daily || []).filter(r => state.portal === "ALL" || r.portal === state.portal);
      if (!rows.length) return;

      const maxISO = rows.reduce((m, r) => (r.data > m ? r.data : m), rows[0].data);
      const maxDt = parseISO(maxISO);
      let minISO = rows.reduce((m, r) => (r.data < m ? r.data : m), rows[0].data);

      if (state.window !== "all") {
        const cut = new Date(maxDt.getTime());
        cut.setUTCDate(cut.getUTCDate() - Number(state.window));
        const cutISO = fmtISO(cut);
        if (cutISO > minISO) minISO = cutISO;
      }

      const filtrados = rows.filter(r => r.data >= minISO && r.data <= maxISO);
      const map = new Map();
      if (state.scale === "day") {
        const cur = parseISO(minISO);
        while (cur <= maxDt) { map.set(fmtISO(cur), { v: 0, l: 0 }); cur.setUTCDate(cur.getUTCDate() + 1); }
      }
      filtrados.forEach(r => {
        const k = bucketKey(r.data, state.scale);
        const prev = map.get(k) || { v: 0, l: 0 };
        prev.v += Number(r.violentos || 0);
        prev.l += Number(r.letais || 0);
        map.set(k, prev);
      });

      const keys = Array.from(map.keys()).sort();
      const labels = keys.map(k => bucketLabel(k, state.scale));
      let violArr = keys.map(k => map.get(k).v);
      let letalArr = keys.map(k => map.get(k).l);

      const totV = violArr.reduce((a, b) => a + b, 0);
      const totL = letalArr.reduce((a, b) => a + b, 0);
      const mediaV = violArr.length ? (totV / violArr.length) : 0;
      let maxIdx = 0;
      violArr.forEach((v, i) => { if (v > violArr[maxIdx]) maxIdx = i; });

      const mid = Math.floor(violArr.length / 2);
      let tendTxt = "estável";
      if (mid >= 2) {
        const s1 = violArr.slice(0, mid).reduce((a, b) => a + b, 0);
        const s2 = violArr.slice(mid).reduce((a, b) => a + b, 0);
        if (s1 > 0) {
          const pct = (((s2 - s1) / s1) * 100).toFixed(1).replace(".", ",");
          tendTxt = s2 > s1 ? `▲ +${pct}% na 2ª metade` : (s2 < s1 ? `▼ ${pct}% na 2ª metade` : "estável");
        }
      }

      if (state.acum) {
        let av = 0, al = 0;
        violArr = violArr.map(x => (av += x));
        letalArr = letalArr.map(x => (al += x));
      }

      const scaleNome = state.scale === "day" ? "dia" : (state.scale === "week" ? "semana" : "mês");
      const portalNome = state.portal === "ALL" ? "todos os portais" : state.portal;

      document.getElementById("takeawaySerieDinamica").innerHTML =
        `Exibindo evolução <strong>${state.acum ? "acumulada " : ""}por ${scaleNome}</strong> (${fmtBR(minISO)} a ${fmtBR(maxISO)}) em <strong>${portalNome}</strong> — tendência: <strong>${tendTxt}</strong>.`;

      document.getElementById("dynStats").innerHTML = `
        <span>Violentos no recorte: <strong>${totV.toLocaleString("pt-BR")}</strong></span>
        <span>Letais (CLV): <strong>${totL.toLocaleString("pt-BR")}</strong></span>
        <span>Média por ${scaleNome}: <strong>${mediaV.toFixed(1).replace(".", ",")}</strong></span>
        <span>Pico: <span class="tag-pico">${labels[maxIdx] || "—"} (${(map.get(keys[maxIdx])?.v || 0)} notícias)</span></span>
      `;

      const datasets = [
        {
          label: state.acum ? "Crimes violentos (acum.)" : "Crimes violentos",
          data: violArr,
          borderColor: "#1B365D",
          backgroundColor: "rgba(27, 54, 93, 0.12)",
          fill: true,
          tension: 0.2,
          borderWidth: 2,
          pointRadius: state.scale === "day" && violArr.length > 45 ? 1.5 : 3
        },
        {
          label: state.acum ? "Crimes letais (acum.)" : "Crimes letais (CLV)",
          data: letalArr,
          borderColor: "#991B1B",
          fill: false,
          tension: 0.2,
          borderWidth: 2,
          pointRadius: state.scale === "day" && letalArr.length > 45 ? 1.5 : 3
        }
      ];
      if (state.mm && !state.acum && violArr.length >= 4) {
        datasets.push({
          label: "Média móvel (7)",
          data: movingAvg(violArr, 7),
          borderColor: "#0F766E",
          borderWidth: 2.5,
          borderDash: [5, 4],
          fill: false,
          pointRadius: 0,
          tension: 0.25
        });
      }

      if (chartSerie) chartSerie.destroy();
      chartSerie = new Chart(document.getElementById("chartSerie"), {
        type: "line",
        data: { labels, datasets },
        options: {
          responsive: true,
          maintainAspectRatio: false,
          interaction: { mode: "index", intersect: false },
          plugins: { legend: { position: "top" } },
          scales: { x: { ticks: { maxTicksLimit: 14 } }, y: { beginAtZero: true } }
        }
      });
    }

    document.querySelectorAll("[data-scale]").forEach(btn => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("[data-scale]").forEach(b => b.classList.remove("active"));
        btn.classList.add("active");
        state.scale = btn.dataset.scale;
        renderSerieDinamica();
      });
    });
    document.querySelectorAll("[data-window]").forEach(btn => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("[data-window]").forEach(b => b.classList.remove("active"));
        btn.classList.add("active");
        state.window = btn.dataset.window;
        renderSerieDinamica();
      });
    });
    selPortal.addEventListener("change", () => { state.portal = selPortal.value; renderSerieDinamica(); });
    document.getElementById("chkMM").addEventListener("change", e => { state.mm = e.target.checked; renderSerieDinamica(); });
    document.getElementById("chkAcum").addEventListener("change", e => { state.acum = e.target.checked; renderSerieDinamica(); });
    renderSerieDinamica();

    // 4b. Evolucao Anual (Ano a Ano) com Marcos de Entrada dos Portais
    let chartAnual = null;
    const anualState = { coorte: "longa_2017", marcos: true };

    const marcosPlugin = {
      id: "marcosPortais",
      afterDatasetsDraw(chart) {
        if (!anualState.marcos) return;
        const marcos = D.marcos || [];
        const xScale = chart.scales.x;
        const yScale = chart.scales.y;
        if (!xScale || !yScale || !marcos.length) return;
        const ctx = chart.ctx;
        const labels = chart.data.labels || [];
        const grouped = {};
        marcos.forEach(m => {
          const yr = String(m.ano_continuo);
          const idx = labels.indexOf(yr);
          if (idx >= 0) {
            if (!grouped[idx]) grouped[idx] = [];
            grouped[idx].push(`▸ ${m.label} (${m.mes_ano})`);
          }
        });
        ctx.save();
        Object.keys(grouped).forEach(k => {
          const idx = Number(k);
          const x = xScale.getPixelForValue(idx) - (idx > 0 ? (xScale.getPixelForValue(idx) - xScale.getPixelForValue(idx - 1)) * 0.42 : 0);
          ctx.beginPath();
          ctx.setLineDash([4, 4]);
          ctx.strokeStyle = "#0F766E";
          ctx.lineWidth = 1.5;
          ctx.moveTo(x, yScale.top);
          ctx.lineTo(x, yScale.bottom);
          ctx.stroke();
          ctx.setLineDash([]);
          ctx.fillStyle = "#0F766E";
          ctx.font = "600 10px Inter, sans-serif";
          grouped[k].forEach((txt, li) => {
            ctx.fillText(txt, x + 4, yScale.top + 12 + li * 13);
          });
        });
        ctx.restore();
      }
    };

    function renderAnual() {
      const cObj = (D.coortes || {})[anualState.coorte];
      if (!cObj || !cObj.tabela || !cObj.tabela.length) return;

      const marcosEl = document.getElementById("anualMarcos");
      if (marcosEl && D.marcos) {
        marcosEl.innerHTML = `<span style="font-weight:700; color:var(--text);">Entrada dos portais:</span> ` +
          D.marcos.map(m => `<span style="background:var(--ctrl-bg); border:1px solid var(--border); padding:2px 8px; border-radius:6px;"><strong>${m.label}</strong>: ${m.primeira_data} (contínuo em ${m.ano_continuo})</span>`).join(" ");
      }

      const tab = cObj.tabela;
      const labels = tab.map(r => String(r.ano));
      const vals = tab.map(r => Number(r.total));
      const letalPct = tab.map(r => Number(r.letalidade_pct));
      const yoy = tab.map(r => r.yoy_pct);

      const cagr = Array.isArray(cObj.cagr_pct) ? cObj.cagr_pct[0] : cObj.cagr_pct;
      const mkDir = Array.isArray(cObj.mk_dir) ? cObj.mk_dir[0] : cObj.mk_dir;
      const mkTau = Array.isArray(cObj.mk_tau) ? cObj.mk_tau[0] : cObj.mk_tau;
      const mkP = Array.isArray(cObj.mk_p) ? cObj.mk_p[0] : cObj.mk_p;
      const desc = Array.isArray(cObj.descricao) ? cObj.descricao[0] : cObj.descricao;
      const ultimo = tab[tab.length - 1];
      const maxVal = Math.max(...vals);
      const pico = tab[vals.indexOf(maxVal)];

      document.getElementById("anualTakeaway").textContent = `${desc} ${mkDir || ""}`;
      document.getElementById("anualStats").innerHTML = `
        <span>Ritmo anual (CAGR): <strong>${cagr != null ? (cagr >= 0 ? "+" : "") + cagr.toFixed(1) + "%/ano" : "—"}</strong></span>
        <span>Mann-Kendall: <strong>τ = ${mkTau != null ? mkTau.toFixed(2) : "—"} (p = ${mkP != null ? mkP.toFixed(3) : "—"})</strong></span>
        <span>Pico histórico: <span class="tag-pico">${pico.ano} (${pico.total.toLocaleString("pt-BR")})</span></span>
        <span>Último YoY (${ultimo.ano}): <strong>${ultimo.yoy_pct != null ? (ultimo.yoy_pct >= 0 ? "+" : "") + Number(ultimo.yoy_pct).toFixed(1) + "%" : "—"}</strong></span>
      `;

      if (chartAnual) chartAnual.destroy();
      chartAnual = new Chart(document.getElementById("chartAnual"), {
        type: "bar",
        plugins: [marcosPlugin],
        data: {
          labels,
          datasets: [
            {
              type: "bar",
              label: "Crimes Violentos",
              data: vals,
              backgroundColor: "#1B365D",
              borderRadius: 6,
              yAxisID: "y"
            },
            {
              type: "line",
              label: "Índice de Letalidade (%)",
              data: letalPct,
              borderColor: "#991B1B",
              backgroundColor: "#991B1B",
              borderWidth: 2.5,
              tension: 0.2,
              pointRadius: 4,
              yAxisID: "y1"
            }
          ]
        },
        options: {
          responsive: true,
          maintainAspectRatio: false,
          interaction: { mode: "index", intersect: false },
          plugins: {
            legend: { position: "top" },
            tooltip: {
              callbacks: {
                afterBody(items) {
                  const i = items[0].dataIndex;
                  const yv = yoy[i];
                  return yv != null ? `Variação YoY: ${yv >= 0 ? "+" : ""}${Number(yv).toFixed(1)}%` : "";
                }
              }
            }
          },
          scales: {
            y: { beginAtZero: true, title: { display: true, text: "Crimes Violentos" } },
            y1: { beginAtZero: true, position: "right", grid: { drawOnChartArea: false }, title: { display: true, text: "Letalidade (%)" } }
          }
        }
      });
    }

    document.querySelectorAll("[data-coorte]").forEach(btn => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("[data-coorte]").forEach(b => b.classList.remove("active"));
        btn.classList.add("active");
        anualState.coorte = btn.dataset.coorte;
        renderAnual();
      });
    });
    document.getElementById("chkMarcos").addEventListener("change", e => {
      anualState.marcos = e.target.checked;
      renderAnual();
    });
    renderAnual();

    // 5. Demais graficos
    function makeHBar(id, labels, values, colors, labelTxt) {
      new Chart(document.getElementById(id), {
        type: "bar",
        data: { labels, datasets: [{ label: labelTxt, data: values, backgroundColor: colors, borderRadius: 6 }] },
        options: { indexAxis: "y", responsive: true, maintainAspectRatio: false, plugins: { legend: { display: false } }, scales: { x: { beginAtZero: true } } }
      });
    }

    makeHBar("chartTipos", D.tipos_labels, D.tipos_values, D.tipos_colors, "Ocorrências");
    makeHBar("chartPortais", D.portal_labels, D.portal_values, D.portal_labels.map((_, i) => i === 0 ? "#1B365D" : "#0F766E"), "Crimes violentos");
    makeHBar("chartZonas", D.zonas_labels, D.zonas_values, D.zonas_labels.map((_, i) => i === 0 ? "#991B1B" : "#1B365D"), "Menções");
    makeHBar("chartInterior", D.inter_labels, D.inter_values, D.inter_labels.map((_, i) => i === 0 ? "#0F766E" : "#64748B"), "Menções");
    makeHBar("chartBigramas", D.bg_labels, D.bg_values, D.bg_labels.map((_, i) => i < 2 ? "#1B365D" : "#94A3B8"), "Manchetes");
    makeHBar("chartMeio", D.meio_labels, D.meio_values, D.meio_labels.map((_, i) => i === 0 ? "#0F766E" : "#64748B"), "Manchetes");

    // 6. Tabela Interativa de Evidencias (XSS-safe + destaque KWIC)
    function escHtml(s) {
      return String(s || "").replace(/[&<>"\x27]/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", "\"": "&quot;", "\x27": "&#39;" }[c]));
    }
    function gravClass(g) {
      if (g === "extrema") return "g-extrema";
      if (g === "muito alta") return "g-muito-alta";
      if (g === "alta") return "g-alta";
      if (g === "media" || g === "média") return "g-media";
      return "g-outros";
    }
    function renderEvidencias() {
      const q = (document.getElementById("evBusca").value || "").trim();
      const qLow = q.toLowerCase();
      const gSel = document.getElementById("evGrav").value;

      const list = (D.recentes || []).filter(r => {
        if (gSel !== "ALL" && r.gravidade !== gSel) return false;
        if (qLow && !r.titulo.toLowerCase().includes(qLow) && !r.tipo.toLowerCase().includes(qLow)) return false;
        return true;
      });

      document.getElementById("evCount").textContent = `${list.length} de ${(D.recentes || []).length} manchetes`;
      const tbody = document.getElementById("evBody");
      if (!list.length) {
        tbody.innerHTML = "<tr><td colspan=\"5\" style=\"text-align:center; color:var(--muted); padding:20px;\">Nenhuma manchete encontrada para o filtro informado.</td></tr>";
        return;
      }

      const safeRe = q ? new RegExp(q.replace(/[.*+?^${}()|[\]\\]/g, "\\$&"), "gi") : null;
      tbody.innerHTML = list.map(r => {
        let tit = escHtml(r.titulo);
        if (safeRe) tit = tit.replace(safeRe, m => `<mark class="hl">${m}</mark>`);
        const okUrl = /^https?:\/\//i.test(r.url || "");
        const titCell = okUrl
          ? `<a href="${escHtml(r.url)}" target="_blank" rel="noopener noreferrer">${tit} ↗</a>`
          : tit;
        return `<tr>
          <td style="white-space:nowrap;">${escHtml(r.data)}</td>
          <td>${escHtml(r.portal)}</td>
          <td>${titCell}</td>
          <td>${escHtml(r.tipo)}</td>
          <td><span class="grav-pill ${gravClass(r.gravidade)}">${escHtml(r.gravidade)}</span></td>
        </tr>`;
      }).join("");
    }

    document.getElementById("evBusca").addEventListener("input", renderEvidencias);
    document.getElementById("evGrav").addEventListener("change", renderEvidencias);
    renderEvidencias();
  </script>
</body>
</html>)---'

substituicoes <- list(
  "{{ATUALIZADO_EM}}" = atualizado_em,
  "{{DMIN}}"          = dmin,
  "{{DMAX}}"          = dmax,
  "{{SINTESE_TEXTO}}" = sintese_texto,
  "{{N_TOTAL}}"       = format(n_total, big.mark = ".", decimal.mark = ","),
  "{{N_VIOL}}"        = format(n_viol, big.mark = ".", decimal.mark = ","),
  "{{N_LETAIS}}"      = format(n_letais, big.mark = ".", decimal.mark = ","),
  "{{PCT_LETAL}}"     = format(pct_letal, decimal.mark = ","),
  "{{N_PORTAIS}}"     = as.character(n_portais),
  "{{PICO_MES_LBL}}"  = htmlEscape(pico_mes_lbl),
  "{{N_MANAUS}}"      = format(n_manaus_citado, big.mark = ".", decimal.mark = ","),
  "{{N_INTERIOR}}"    = format(n_interior_citado, big.mark = ".", decimal.mark = ","),
  "{{N_RIO}}"         = as.character(n_rio),
  "{{JS_DATA}}"       = as.character(js_data)
)

html_doc <- html_tpl
for (k in names(substituicoes)) {
  html_doc <- gsub(k, substituicoes[[k]], html_doc, fixed = TRUE)
}

out_html <- file.path("docs", "index.html")
writeLines(html_doc, out_html, useBytes = TRUE)
cat("Portal HTML gerado com sucesso em:", out_html, "(", file.info(out_html)$size, "bytes )\n")
