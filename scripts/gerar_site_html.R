############################################################
# gerar_site_html.R
# Gera portal editorial estatico (docs/index.html) para GitHub Pages
# alimentado pelos dados reais de crimes_classificados.csv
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

# Serie diaria por portal para agregacao dinamica (diaria/semanal/mensal) no navegador
serie_diaria_portal <- viol %>%
  filter(!is.na(data_publicacao)) %>%
  group_by(data = format(data_publicacao, "%Y-%m-%d"), portal) %>%
  summarise(
    violentos = n(),
    letais = sum(categoria == "Crime Letal Violento", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(data, portal)

# Serie mensal (para resumo inicial e pico)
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

# Top 8 tipos de crime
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

# Cobertura por portal
por_portal <- viol %>%
  count(portal, sort = TRUE) %>%
  mutate(pct = round(100 * n / sum(n), 1))

# Analise qualitativa (Bigramas + Enquadramento)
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

enq_midia_tab <- enq %>%
  count(enquadramento_midiatico, sort = TRUE) %>%
  mutate(pct = round(100 * n / sum(n), 1))

n_rio <- sum(enq$espaco_territorio == "Rio / embarcação (AM)", na.rm = TRUE)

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

# JSON para Chart.js + agregacao dinamica client-side
js_data <- toJSON(list(
  daily         = serie_diaria_portal,
  portais       = sort(unique(serie_diaria_portal$portal)),
  serie_labels  = serie_labels,
  serie_viol    = serie_mensal$violentos,
  serie_letais  = serie_mensal$letais,
  tipos_labels  = top_tipos$tipo_principal,
  tipos_values  = top_tipos$n,
  tipos_colors  = top_tipos$cor,
  bg_labels     = bg_top$bigrama,
  bg_values     = bg_top$n,
  meio_labels   = meio_tab$meio_instrumento,
  meio_values   = meio_tab$n,
  portal_labels = por_portal$portal,
  portal_values = por_portal$n
), auto_unbox = FALSE)

html_tpl <- '<!DOCTYPE html>
<html lang="pt-BR">
<head>
  <meta charset="UTF-8" />
  <meta name="viewport" content="width=device-width, initial-scale=1.0" />
  <title>Monitor de Crimes Violentos — Amazonas | NuPeC &amp; LAMAPP (UFAM)</title>
  <meta name="description" content="Observatório experimental de monitoramento automatizado, análise quantitativa e qualitativa de notícias sobre crimes violentos no Amazonas (UFAM/ICET/NuPeC/LAMAPP)." />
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
      --border: #E2E8F0;
      --text: #0F172A;
      --muted: #475569;
    }
    * { box-sizing: border-box; }
    body {
      margin: 0;
      font-family: "Inter", system-ui, -apple-system, sans-serif;
      background: var(--bg);
      color: var(--text);
      line-height: 1.6;
      -webkit-font-smoothing: antialiased;
    }
    a { color: var(--teal); text-decoration: none; }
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
      padding: 12px 20px;
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 16px;
      flex-wrap: wrap;
    }
    .brand {
      font-weight: 700;
      font-size: 0.98rem;
      letter-spacing: 0.2px;
      color: #fff;
    }
    .nav-links {
      display: flex;
      gap: 20px;
      align-items: center;
      font-size: 0.88rem;
      flex-wrap: wrap;
    }
    .nav-links a { color: #CBD5E1; font-weight: 500; }
    .nav-links a:hover { color: #fff; text-decoration: none; }
    .btn-nav {
      background: var(--teal);
      color: #fff !important;
      padding: 7px 14px;
      border-radius: 8px;
      font-weight: 600 !important;
    }
    .btn-nav:hover { background: #0d625b; }

    /* Hero */
    .hero {
      background: linear-gradient(135deg, var(--navy-dark) 0%, var(--navy) 70%, #234678 100%);
      color: #fff;
      padding: 52px 20px 44px;
    }
    .container {
      max-width: 1180px;
      margin: 0 auto;
      padding: 0 20px;
    }
    .hero-badge {
      display: inline-block;
      background: rgba(15, 118, 110, 0.28);
      border: 1px solid rgba(94, 234, 212, 0.4);
      color: #99F6E4;
      font-size: 0.76rem;
      font-weight: 600;
      letter-spacing: 0.06em;
      text-transform: uppercase;
      padding: 4px 12px;
      border-radius: 999px;
      margin-bottom: 14px;
    }
    .hero h1 {
      font-family: "Merriweather", Georgia, serif;
      font-size: clamp(1.8rem, 3.2vw, 2.6rem);
      line-height: 1.22;
      margin: 0 0 14px;
      max-width: 820px;
    }
    .hero p.lead {
      font-size: 1.05rem;
      color: #E2E8F0;
      max-width: 760px;
      margin: 0 0 26px;
    }
    .hero-actions {
      display: flex;
      gap: 12px;
      flex-wrap: wrap;
      margin-bottom: 28px;
    }
    .btn {
      display: inline-flex;
      align-items: center;
      gap: 8px;
      padding: 12px 20px;
      border-radius: 10px;
      font-weight: 600;
      font-size: 0.94rem;
      transition: transform 0.15s ease, opacity 0.15s ease;
    }
    .btn:hover { transform: translateY(-1px); text-decoration: none; }
    .btn-primary { background: var(--teal); color: #fff; }
    .btn-outline { background: rgba(255,255,255,0.1); color: #fff; border: 1px solid rgba(255,255,255,0.3); }
    .hero-logos {
      display: flex;
      align-items: center;
      gap: 14px;
      flex-wrap: wrap;
      padding-top: 18px;
      border-top: 1px solid rgba(255,255,255,0.14);
    }
    .hero-logos img {
      height: 40px;
      background: rgba(255,255,255,0.96);
      padding: 4px 8px;
      border-radius: 8px;
      object-fit: contain;
    }
    .hero-meta {
      margin-left: auto;
      font-size: 0.8rem;
      color: #CBD5E1;
    }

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
    h2.section-title {
      font-family: "Merriweather", Georgia, serif;
      font-size: 1.45rem;
      color: var(--navy);
      margin: 0 0 14px;
    }

    /* Executive Brief */
    .story-brief {
      background: var(--card);
      border: 1px solid var(--border);
      border-left: 4px solid var(--teal);
      border-radius: 10px;
      padding: 18px 22px;
      margin-bottom: 24px;
      box-shadow: 0 2px 6px rgba(15,23,42,0.04);
    }
    .story-brief p { margin: 4px 0 0; font-size: 0.98rem; color: var(--text); }

    /* KPI Grid */
    .kpi-grid {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(220px, 1fr));
      gap: 16px;
      margin-bottom: 28px;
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
      font-size: 0.74rem;
      font-weight: 600;
      text-transform: uppercase;
      letter-spacing: 0.05em;
      color: var(--muted);
    }
    .kpi-value {
      font-size: 1.9rem;
      font-weight: 700;
      color: var(--text);
      margin: 4px 0;
      line-height: 1.15;
    }
    .kpi-card.letal .kpi-value { color: var(--crimson); }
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
    .card h3 {
      margin: 0 0 4px;
      font-size: 1.05rem;
      color: var(--navy);
    }
    .card .takeaway {
      font-size: 0.84rem;
      color: var(--muted);
      margin: 0 0 16px;
    }
    .chart-wrap { position: relative; height: 310px; }
    .chart-wrap-lg { position: relative; height: 360px; }

    /* Controles dinamicos da serie temporal */
    .controls-bar {
      display: flex;
      flex-wrap: wrap;
      gap: 10px;
      align-items: center;
      justify-content: space-between;
      background: #F1F5F9;
      border: 1px solid var(--border);
      border-radius: 10px;
      padding: 10px 14px;
      margin-bottom: 14px;
    }
    .ctrl-group {
      display: flex;
      align-items: center;
      gap: 6px;
      flex-wrap: wrap;
    }
    .ctrl-label {
      font-size: 0.74rem;
      font-weight: 700;
      text-transform: uppercase;
      letter-spacing: 0.05em;
      color: var(--muted);
      margin-right: 4px;
    }
    .seg-btn {
      border: 1px solid #CBD5E1;
      background: #FFFFFF;
      color: var(--navy);
      padding: 5px 11px;
      border-radius: 7px;
      font-size: 0.8rem;
      font-weight: 600;
      cursor: pointer;
      transition: all 0.14s ease;
    }
    .seg-btn:hover { border-color: var(--teal); color: var(--teal); }
    .seg-btn.active {
      background: var(--navy);
      border-color: var(--navy);
      color: #FFFFFF;
    }
    .ctrl-select {
      border: 1px solid #CBD5E1;
      background: #FFFFFF;
      color: var(--text);
      padding: 5px 10px;
      border-radius: 7px;
      font-size: 0.82rem;
      font-weight: 500;
    }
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
    .dynamic-kpis strong { color: var(--navy); }
    .dynamic-kpis .tag-pico { color: var(--crimson); font-weight: 700; }

    /* Pipeline Steps */
    .steps-grid {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(240px, 1fr));
      gap: 16px;
    }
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
      font-size: 0.75rem;
      font-weight: 700;
      padding: 2px 9px;
      border-radius: 999px;
      margin-bottom: 8px;
    }
    .step-card h4 { margin: 0 0 6px; color: var(--navy); font-size: 0.98rem; }
    .step-card p { margin: 0; font-size: 0.86rem; color: var(--muted); }

    /* Callout metodologico */
    .callout {
      background: var(--navy-dark);
      color: #F8FAFC;
      border-radius: 12px;
      border-left: 4px solid var(--teal);
      padding: 22px 26px;
    }
    .callout h3 { margin: 0 0 8px; color: #fff; font-size: 1.08rem; }
    .callout ul { margin: 0; padding-left: 20px; color: #E2E8F0; font-size: 0.9rem; }
    .callout li { margin-bottom: 6px; }

    /* Equipe */
    .team-grid {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(280px, 1fr));
      gap: 16px;
    }

    footer {
      background: var(--navy-dark);
      color: #94A3B8;
      padding: 26px 20px;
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
        <a href="#qualitativa">Análise Textual</a>
        <a href="#metodologia">Metodologia</a>
        <a href="#equipe">Equipe</a>
        <a class="btn-nav" href="https://hidelbrando-ufam.shinyapps.io/crimes_am/" target="_blank" rel="noopener">Abrir App Interativo ↗</a>
      </nav>
    </div>
  </header>

  <section class="hero">
    <div class="container">
      <span class="hero-badge">Observatório Experimental · Versão 1.4.1 · UFAM / ICET</span>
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
    <!-- 1. Piramide Invertida: Sintese + KPIs -->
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
        <h3>Evolução Temporal Interativa (Dia a Dia, Semanal ou Mensal)</h3>
        <p class="takeaway" id="takeawaySerieDinamica">Pico mensal registrado em {{PICO_MES_LBL}}. Use os controles abaixo para alternar escala, janela temporal e portal.</p>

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

      <div class="grid-2">
        <div class="card">
          <h3>Principais Tipos de Crime (cor = gravidade)</h3>
          <p class="takeaway">Cores semânticas destacam gravidade extrema (vermelho) e muito alta (terracota).</p>
          <div class="chart-wrap"><canvas id="chartTipos"></canvas></div>
        </div>
        <div class="card">
          <h3>Cobertura por Portal Monitorado</h3>
          <p class="takeaway">Distribuição de registros violentos entre os quatro portais acompanhados no Amazonas.</p>
          <div class="chart-wrap"><canvas id="chartPortais"></canvas></div>
        </div>
      </div>
    </section>

    <!-- 2. Analise Qualitativa / Textual -->
    <section id="qualitativa">
      <div class="section-kicker">Abordagem Quanti-Quali</div>
      <h2 class="section-title">Mineração Textual e Enquadramento da Violência</h2>
      <div class="grid-2">
        <div class="card">
          <h3>Bigramas Dominantes (Modus Operandi &amp; Território)</h3>
          <p class="takeaway">Pares consecutivos de termos superam nuvens de palavras soltas ao preservar contexto criminal e territorial.</p>
          <div class="chart-wrap"><canvas id="chartBigramas"></canvas></div>
        </div>
        <div class="card">
          <h3>Meio / Instrumento Explícito nas Manchetes</h3>
          <p class="takeaway">Codificação temática qualitativa (inclui detecção de {{N_RIO}} ocorrências em ambiente fluvial/embarcações no AM).</p>
          <div class="chart-wrap"><canvas id="chartMeio"></canvas></div>
        </div>
      </div>
    </section>

    <!-- 3. Metodologia -->
    <section id="metodologia">
      <div class="section-kicker">Arquitetura &amp; Rigor Científico</div>
      <h2 class="section-title">Fluxo Metodológico (v1.4.0)</h2>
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
          <p>Painel interativo Shiny com síntese narrativa, médias móveis, bigramas, TF-IDF editorial, enquadramento e KWIC.</p>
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

    <!-- 4. Equipe e Parcerias -->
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

    // Popular seletor de portais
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

    function parseISO(s) {
      const [y, m, d] = s.split("-").map(Number);
      return new Date(Date.UTC(y, m - 1, d));
    }
    function fmtISO(dt) {
      return dt.toISOString().slice(0, 10);
    }
    function fmtBR(iso) {
      const [y, m, d] = iso.split("-");
      return `${d}/${m}/${y}`;
    }
    function bucketKey(iso, scale) {
      if (scale === "day") return iso;
      const dt = parseISO(iso);
      if (scale === "month") return iso.slice(0, 7) + "-01";
      // week: segunda-feira da semana
      const day = dt.getUTCDay();
      const diff = (day === 0 ? -6 : 1 - day);
      dt.setUTCDate(dt.getUTCDate() + diff);
      return fmtISO(dt);
    }
    function bucketLabel(key, scale) {
      const [y, m, d] = key.split("-");
      if (scale === "month") return `${MESES[Number(m) - 1]}/${y}`;
      return `${d}/${m}/${y.slice(2)}`;
    }
    function movingAvg(arr, k) {
      return arr.map((_, i) => {
        const start = Math.max(0, i - k + 1);
        const slice = arr.slice(start, i + 1);
        const sum = slice.reduce((a, b) => a + b, 0);
        return Number((sum / slice.length).toFixed(2));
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

      // Preencher dias contínuos quando escala = day (para nao esconder dias zerados)
      if (state.scale === "day") {
        const cur = parseISO(minISO);
        while (cur <= maxDt) {
          map.set(fmtISO(cur), { v: 0, l: 0 });
          cur.setUTCDate(cur.getUTCDate() + 1);
        }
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

      // Tendencia: 2a metade vs 1a metade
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
          backgroundColor: "rgba(27, 54, 93, 0.10)",
          fill: true,
          tension: 0.2,
          borderWidth: 2,
          pointRadius: state.scale === "day" && violArr.length > 45 ? 1.5 : 3
        },
        {
          label: state.acum ? "Crimes letais (acum.)" : "Crimes letais (CLV)",
          data: letalArr,
          borderColor: "#991B1B",
          backgroundColor: "rgba(153, 27, 27, 0.08)",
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
          scales: {
            x: { ticks: { maxTicksLimit: 14 } },
            y: { beginAtZero: true }
          }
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

    new Chart(document.getElementById("chartPortais"), {
      type: "bar",
      data: {
        labels: D.portal_labels,
        datasets: [{
          label: "Crimes violentos",
          data: D.portal_values,
          backgroundColor: D.portal_labels.map((_, i) => i === 0 ? "#1B365D" : "#0F766E"),
          borderRadius: 6
        }]
      },
      options: {
        indexAxis: "y",
        responsive: true,
        maintainAspectRatio: false,
        plugins: { legend: { display: false } },
        scales: { x: { beginAtZero: true } }
      }
    });

    new Chart(document.getElementById("chartTipos"), {
      type: "bar",
      data: {
        labels: D.tipos_labels,
        datasets: [{
          label: "Ocorrências",
          data: D.tipos_values,
          backgroundColor: D.tipos_colors,
          borderRadius: 6
        }]
      },
      options: {
        indexAxis: "y",
        responsive: true,
        maintainAspectRatio: false,
        plugins: { legend: { display: false } },
        scales: { x: { beginAtZero: true } }
      }
    });

    new Chart(document.getElementById("chartBigramas"), {
      type: "bar",
      data: {
        labels: D.bg_labels,
        datasets: [{
          label: "Manchetes",
          data: D.bg_values,
          backgroundColor: D.bg_labels.map((_, i) => i < 2 ? "#1B365D" : "#94A3B8"),
          borderRadius: 6
        }]
      },
      options: {
        indexAxis: "y",
        responsive: true,
        maintainAspectRatio: false,
        plugins: { legend: { display: false } },
        scales: { x: { beginAtZero: true } }
      }
    });

    new Chart(document.getElementById("chartMeio"), {
      type: "bar",
      data: {
        labels: D.meio_labels,
        datasets: [{
          label: "Manchetes",
          data: D.meio_values,
          backgroundColor: D.meio_labels.map((_, i) => i === 0 ? "#0F766E" : "#64748B"),
          borderRadius: 6
        }]
      },
      options: {
        indexAxis: "y",
        responsive: true,
        maintainAspectRatio: false,
        plugins: { legend: { display: false } },
        scales: { x: { beginAtZero: true } }
      }
    });
  </script>
</body>
</html>'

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
