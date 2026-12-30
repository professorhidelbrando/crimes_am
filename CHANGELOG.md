# Registro de Alterações - Monitor de Crimes Violentos - Amazonas

Todas as mudanças notáveis neste projeto serão documentadas neste arquivo.

## [1.9.3] - 2026-12-30

### Corrigido (Artigo no Deploy do Shiny App)
- Embutido o artigo pré-compilado em `www/artigo_crimes_am.html` (servido diretamente pelo próprio Shiny em `src = "artigo_crimes_am.html"`, eliminando erro 404/dependência de URL externa no `shinyapps.io`).
- Ajustado `.rscignore`: removido `*.html` (para incluir `www/artigo_crimes_am.html`) e adicionado `ArtigoWebSrapingSegurancapublica.Rmd` (evitando que o `rsconnect`/RStudio tente processar o `.Rmd` durante o deploy).

## [1.9.2] - 2026-12-30

### Melhorado (Capa Editorial Executiva no Shiny)
- Removidos os 4 cards de links redundantes da tela inicial (`app.R` e `www/style.css`), substituindo-os por uma **Capa Editorial Executiva**: 2 botões limpos no cabeçalho (*Explorar Monitor Dinâmico* e *Evolução na Década*), 4 KPIs vivos e um painel em 2 colunas com o **gráfico interativo Panorama da Década (Crimes Violentos × Letalidade)** já visível na abertura + card *Sobre o Observatório* com modais sob demanda para *Metodologia completa* e *Como Citar (ABNT/BibTeX)*.

## [1.9.1] - 2026-12-30

### Atualizado (Artigo Científico Reprodutível — Década 2015–2026)
- Reescrito completamente `ArtigoWebSrapingSegurancapublica.Rmd` (que ainda refletia a `v0.0.9` com 2.241 registros) como manuscrito 100% reprodutível em R Markdown alimentado dinamicamente por `data/processed/crimes_classificados.csv` (**56.210 notícias**, **32.810 crimes violentos**, `2015–2026`).
- Incluídas **3 tabelas dinâmicas** (cobertura/marcos de entrada por portal, evolução anual na Coorte Longa Balanceada 2017–2026 com YoY/CAGR/Mann-Kendall e auditoria de integridade `Q01`–`Q10`) e **4 figuras científicas editoriais (`ggplot2`)** (evolução anual com marcos dos portais, composição estrutural %, territorialidade Manaus × Interior e bigramas dominantes).
- Compilado `docs/ArtigoWebSrapingSegurancapublica.html` para leitura instantânea no GitHub Pages e integrado via `iframe` com abertura em tela cheia na aba *Gestão → Artigo em elaboração* do Shiny (`app.R`).

## [1.9.0] - 2026-12-30

### Melhorado (Redesign de Navegação Fluida e Hub Inicial no Shiny)
- **Barra de navegação fixa (`sticky`) e enxuta (`app.R`, `www/style.css`)**: reorganizada em 6 itens diretos (`Início`, `Monitor`, `Década`, `Textual`, `Auditoria`, `Gestão ▾`), com destaque visual na aba ativa, rolagem automática suave ao topo ao trocar de aba e botão flutuante **↑ Topo**.
- **Hub Inicial interativo (`Início`)**: KPIs ao vivo da base consolidada + **4 cards de acesso rápido** (1 clique via `bslib::nav_select()` para *Monitor Dinâmico*, *Evolução na Década*, *Análise Textual* e *Auditoria & Relatórios*) + acordeão recolhível para *Metodologia* e *Como Citar (ABNT & BibTeX)*, eliminando sobrecarga visual na abertura.
- **Rodapé institucional e micro-interações**: suavização visual durante recálculo (`.recalculating`), elevação suave em hover e link direto para o Portal HTML público.

## [1.8.1] - 2026-12-30

### Adicionado (Paridade de Relatórios HTML → App Shiny)
- **Aba `Território (AM)` no Monitor Dinâmico (`R/mod_dashboard.R`)**: adicionados os gráficos interativos de ranking das **Zonas de Manaus** e dos **Top 10 Municípios do Interior do AM**, reagindo a todos os filtros da barra lateral.
- **Curva Acumulada** na aba *Tendência Temporal* (`serie_acum` em `R/mod_dashboard.R`).
- **Bloco "Como Citar" (ABNT & BibTeX)** com botões de cópia rápida na aba *Apresentação* (`app.R`).

## [1.8.0] - 2026-12-30

### Adicionado (Análise Longitudinal Ano a Ano + Marcos de Entrada dos Portais)
- **Motor longitudinal (`R/analise_anual.R`)**: implementadas `obter_marcos_entrada_portais()` (detecta automaticamente a 1ª data e o ano de início contínuo de cada portal), `calcular_evolucao_anual()` (com 3 coortes balanceadas: *Longa 2017–2026*, *Multiportal 2022–2026* e *Todos*), `testar_tendencia_mann_kendall()` (teste não-paramétrico de Mann-Kendall + inclinação de Theil-Sen), `calcular_sazonalidade_anual()`, `calcular_composicao_anual()` e `calcular_territorio_anual()`.
- **Nova aba `Evolução Anual` no App Shiny (`R/mod_evolucao_anual.R` e `app.R`)**: seletor de coorte balanceada, toggle *Deduplicar eventos cross-portal*, badges e **linhas verticais anotadas no gráfico apontando o momento de entrada de cada portal**, KPIs de CAGR/Mann-Kendall/Pico/Letalidade, curvas sazonais (Jan–Dez por ano), composição % estrutural, interiorização (Manaus × Interior) e tabela YoY exportável.
- **Portal HTML (`scripts/gerar_site_html.R` → `docs/index.html`)**: nova seção interativa **Evolução na Década (Ano a Ano)** com seletor de coorte, badges de entrada dos portais e plugin Chart.js que desenha os marcos verticais de entrada de cada portal diretamente no gráfico.
- **Testes unitários (`tests/testthat/test_analise_anual.R`)**: 14 novas verificações cobrindo marcos de entrada, coortes balanceadas, YoY, CAGR e Mann-Kendall.

## [1.7.1] - 2026-12-30

### Melhorado (Idempotência da Coleta — Não Repetir Períodos Concluídos)
- Implementada `calcular_subintervalos_faltantes()` em `scripts/01_scraping.R` e parâmetro `pular_ja_coletados = TRUE` em `rodar_scraping()` e `executar_coleta_portal()`: antes de consultar a API/HTML, o coletor verifica os períodos já concluídos em `data/raw/` e `data/processed/crimes_classificados.csv`, pulando integralmente intervalos já coletados (`[SKIP]`) ou recortando automaticamente apenas os sub-intervalos faltantes (`[DELTA]`), sempre preservando os últimos 2 dias (hoje/ontem) para não perder publicações recentes.
- Adicionado checkbox **Não repetir períodos já concluídos (pular/recortar)** na aba *Operação → Controle de Coleta* (`R/mod_controle_coleta.R` e `R/mod_coleta_execucao.R`) + testes unitários em `tests/testthat/test_territorio_e_dedup.R`.

### Corrigido (Coletor Automático no GitHub Actions)
- Corrigido `.github/workflows/coleta_diaria.yml`: substituído `Rscript --vanilla` (que ignorava `R_LIBS_USER` no Ubuntu e derrubava o passo 5 em <1 s) por `Rscript --no-save --no-restore --no-init-file` e instalação direta dos 16 binários RSPM (reduzindo o setup de ~5m26s para ~20s).
- Executada coleta incremental até `30/12/2026` (+277 notícias novas → **56.210 registros consolidados**, **32.810 crimes violentos**).

## [1.7.0] - 2026-12-16

### Adicionado (Processo Completo de Consulta, Validação e Auditoria de Dados)
- **Módulo de auditoria (`R/auditoria_dados.R`)**: implementadas `validar_integridade_base()` (10 regras objetivas `Q01`–`Q10`: esquema, unicidade de URLs, completude de campos críticos, horizonte temporal, consistência `crime_violento × categoria`, domínio de gravidade, sanidade demográfica, sincronização CSV × SQLite, continuidade mensal 2022–2026 e governança HITL), `auditar_cobertura_interna()`, `auditar_contra_fontes_api()` (comparação direta contra `X-WP-Total` das APIs oficiais) e `executar_auditoria_completa()`.
- **CLI auditável (`scripts/05_auditoria_dados.R`)**: execução via `Rscript --vanilla scripts/05_auditoria_dados.R` (ou `--sem-api`), gerando relatório Markdown datado (`outputs/auditoria_dados_YYYYMMDD_HHMMSS.md`) e CSVs auditáveis (`auditoria_resumo_checks.csv`, `auditoria_cobertura_api.csv`) com código de saída `0`/`1` para CI/CD.
- **Painel interativo de Auditoria no Shiny (`R/mod_relatorios.R`)**: card dedicado na aba *Relatórios & Auditoria* com execução sob demanda, badges coloridos (`PASS`/`WARN`/`FAIL`), matriz *Ano × Portal*, comparação opcional com APIs oficiais e download do relatório `.md`.
- **Série histórica da década (2015–2026)**: consolidadas **55.966 notícias únicas** (**32.723 crimes violentos**, ~99,9%–100% de completude frente às APIs oficiais dos 3 portais WordPress) e adicionada cobertura de testes em `tests/testthat/test_auditoria_dados.R` (**106/106 PASS, 0 WARN**).

## [1.6.0] - 2026-12-16

### Adicionado (Observatório Autônomo, Território e Eventos Únicos Cross-Portal)
- **Automação diária na nuvem (GitHub Actions)**: criado workflow agendado `.github/workflows/coleta_diaria.yml` (cron diário 06h Manaus + execução manual) e orquestrador `scripts/rodar_atualizacao_diaria.R`, que executam coleta incremental paralela, reprocessamento completo e publicação automática do portal estático `docs/index.html` no GitHub Pages.
- **Coleta incremental por *checkpoint* (`scripts/01_scraping.R`)**: suporte a `rodar_scraping(data_inicio = "auto")` via `obter_checkpoint_portais()`, retomando cada portal a partir da última data presente na base consolidada com 1 dia de sobreposição segura.
- **Enriquecimento territorial estruturado (`R/classification_utils.R` e `scripts/03_cleaning.R`)**: novas colunas oficiais `zona_manaus` (7 zonas de Manaus) e `municipio_am` (Manaus + 27 municípios do interior do AM) persistidas no CSV e no SQLite, com filtros interativos integrados ao **Monitor Dinâmico** (`R/mod_dashboard.R`).
- **Deduplicação *cross-portal* de eventos (`identificar_duplicatas_cross_portal()`)**: agrupamento de manchetes equivalentes entre portais distintos em janela ±1 dia (Jaccard ≥ 0,45 e ≥ 3 tokens relevantes), gerando `grupo_evento` e `possivel_duplicata_cross_portal` + filtro *Deduplicar eventos cross-portal* no dashboard Shiny.
- **Qualidade de código e testes**: eliminados todos os 5 warnings da suíte `testthat` (`plotly_empty` com `type = "scatter"` e `select(dplyr::all_of(...))` em `R/inventario_coleta.R`) e adicionada cobertura unitária em `tests/testthat/test_territorio_e_dedup.R`.

## [1.5.1] - 2026-12-16

### Otimizado (Desempenho de Coleta e Classificação)
- **Vetorização completa do classificador (`R/classification_utils.R` e `scripts/03_cleaning.R`)**: implementadas funções vetorizadas (`classificar_crimes_vec()`, `extrair_genero_vec()`, `extrair_idade_vec()`, `classificar_faixa_etaria_vec()`) e eliminada a segunda passagem redundante sobre os títulos (`crime_violento = categoria != "Outros"`), mantendo 100% de equivalência de resultados e compatibilidade com funções escalares. Tempo na base de 6.644 registros reduzido de **8,89 s para 0,63 s (14,1× mais rápido)**.
- **Coleta HTTP de alta eficiência (`scripts/01_scraping.R`)**: reaproveitamento de conexão TCP/TLS (*HTTP Keep-Alive* via `httr::handle()`), compressão `gzip`/`deflate`, *retry* com *backoff* exponencial e respeito a `Retry-After` (429/5xx), *fast-path* em `decodificar_html_texto()` (evita parser `xml2` em títulos sem entidades HTML) e pausa cortês otimizada (`0,15 s`).
- **Coleta paralela por portal (`rodar_scraping()`)**: disparo simultâneo dos portais via workers `callr::r_bg()` (controlável por `CRIMES_AM_PARALELO=0/1`), com fallback sequencial automático e consolidação segura de `logs/scraping_log.csv` no processo pai.

## [1.5.0] - 2026-12-16

### Adicionado (Coleta Histórica via WordPress REST API)
- Implementado `coletar_wordpress_api()` em `scripts/01_scraping.R` como coletor primário para **A Crítica** (`cat=6`), **Em Tempo** (`cat=18`) e **D24AM** (`cat=86`), com filtro exato por intervalo de datas (`after`/`before`), paginação de 100 notícias por requisição (`_fields=date,link,title`) e fallback automático para HTML/RSS.
- Recuperadas **3.827 notícias policiais** do 1º semestre de 2026 (`01/01/2026` a `30/06/2026`), elevando a base consolidada para **6.644 registros** (**3.744 crimes violentos**) e atualizando `docs/index.html`.

## [1.4.3] - 2026-12-16

### Melhorado (Qualidade da Base e Classificador)
- Refinadas regras de `R/classification_utils.R` para recuperar falsos negativos reais (`estuprar`, `abusador`, `traficante`/`drogas`/`maconha`/`cocaína`/`skunk`, `baleado`/`tiroteio` e `medida protetiva`), elevando a identificação de crimes violentos na base de **39,3% (1.109)** para **56,0% (1.577)** (+468 registros recuperados).
- Corrigido `scripts/02_parse.R` para preencher `data_coleta` (0% `NA`), padronizar `data_publicacao_faltante` (0% `NA`) e eliminar duplicidade por `url` (0 URLs duplicadas).
- Base reprocessada (CSV + SQLite) e portal `docs/index.html` regenerado com os indicadores atualizados.

## [1.4.2] - 2026-12-15

### Adicionado (Portal HTML — Território, Evidências, Tema Escuro e Citação)
- **Seção Território** em `docs/index.html` (`scripts/gerar_site_html.R`): extração automática das 6 zonas de Manaus e Top 10 municípios do interior do Amazonas citados nas manchetes violentas.
- **Amostra Interativa de Evidências (Últimas 100 Manchetes):** busca instantânea com destaque KWIC (`<mark>`), filtro por gravidade, badges semânticos e link clicável para a fonte original (protegido contra XSS).
- **Modo Claro/Escuro** persistente (`localStorage`) + botão **⬇ PNG** em cada gráfico para exportação em alta nitidez (fundo branco).
- **Bloco "Como Citar"** (ABNT e BibTeX com botão *Copiar*) e meta tags **Open Graph / Twitter Card** para compartilhamento social.

## [1.4.1] - 2026-12-15

### Melhorado (Portal HTML Interativo)
- Adicionados controles dinâmicos em tempo real no portal `docs/index.html` (`scripts/gerar_site_html.R`): alternância de escala (**Diária / Semanal / Mensal**), janela (**30d / 90d / 6m / Tudo**), filtro por **Portal**, **Média Móvel (7)**, **Curva Acumulada** e subtítulo/KPIs dinâmicos com tendência e pico exato.
- Adicionado gráfico de cobertura por portal monitorado ao lado dos tipos de crime.

## [1.4.0] - 2026-12-15

### Adicionado (Portal Editorial HTML / GitHub Pages)
- Criado gerador reprodutível `scripts/gerar_site_html.R` e portal estático `docs/index.html` (pronto para GitHub Pages) na paleta *Civic Navy & Amazon Teal*, alimentado automaticamente pelos dados reais de `crimes_classificados.csv`.
- Inclui Síntese Executiva (Storytelling), KPIs editoriais, 4 gráficos interativos (Chart.js: evolução mensal violentos × letais, top tipos por gravidade, bigramas dominantes e meio/instrumento), metodologia completa, nota ética e link direto para o app interativo no `shinyapps.io`.

## [1.3.3] - 2026-12-15

### Corrigido (Deploy rsconnect / Posit Connect Cloud / shinyapps.io)
- Corrigido `.rscignore` (raiz e subdiretórios `data/`, `data/processed/`, `outputs/` e `scripts/`), reduzindo o bundle de deploy de **65 MB (362 arquivos)** para **5,19 MB (66 arquivos)**.
- Movidos `robotstxt`, `tidymodels` e `textrecipes` de `Imports` para `Suggests` em `DESCRIPTION`, eliminando o erro de snapshot de pacotes ausentes no `rsconnect::appDependencies()`.
- Atualizado `deploy.R` para detectar automaticamente a conta/servidor configurada no `rsconnect::accounts()` (compatível com `connect.posit.cloud` e `shinyapps.io`).

## [1.3.2] - 2026-12-15

### Melhorado
- Eliminada repetição do aviso `[ROBOTS] Pacote robotstxt nao instalado` em `scripts/01_scraping.R` (agora registrado apenas uma vez por sessão de coleta), deixando o log da aba *Log* muito mais limpo.

## [1.3.1] - 2026-12-15

### Corrigido
- Corrigida inicialização do subprocesso assíncrono `callr::r_bg()` em `R/mod_coleta_execucao.R` (`user_profile = FALSE`, `system_profile = FALSE`, `--no-init-file` e `libpath = .libPaths()`), evitando erro ao disparar bootstrap do `renv` no R 4.6.

## [1.3.0] - 2026-12-15

### Adicionado (Análise Textual & Qualitativa + Atualização Metodológica)
- Novo motor de mineração textual qualitativa em `R/analise_textual.R`:
  - **Bigramas** com filtragem de stopwords PT-BR e termos genéricos configurável.
  - **TF-IDF discriminativo** por Portal ou Categoria para análise de viés e vocabulário editorial.
  - **Codificação temática da violência** (*Meio/Instrumento*, *Espaço/Território* incluindo ambiente fluvial amazônico e *Enquadramento Midiático*).
  - **KWIC (*Key Word In Context*)** com destaque `<mark>` protegido contra XSS e link clicável para a fonte.
- Nova aba **Análise Textual** (`R/mod_analise_textual.R`) integrada ao `app.R` seguindo a paleta *Civic Navy & Amazon Teal* e síntese qualitativa automática.
- Documentação metodológica sincronizada em `APRESENTACAO.md`, `app.R` (quadro *Abordagem metodológica*) e `README.md`.

## [1.2.0] - 2026-12-15

### Melhorado (Editorial Design & Data Storytelling)
- **Nova paleta editorial *Civic Navy & Amazon Teal*** (`www/style.css`, `app.R`): substituição do roxo/índigo por Azul Marinho Editorial (`#1B365D`), Verde-Petróleo Amazônico (`#0F766E`) e tons semânticos sóbrios de gravidade (`#991B1B`, `#C2410C`, `#B45309`).
- **Camada de Data Storytelling** (`R/mod_dashboard.R`, `R/mod_relatorios.R`):
  - **Resumo Narrativo Executivo** automático no topo do Monitor Dinâmico (Pirâmide Invertida) com variação percentual vs. período imediatamente anterior (`▲/▼ %`).
  - KPIs editoriais minimalistas (regra 60-30-10) com destaque visual concentrado no indicador crítico de letalidade.
  - Subtítulos dinâmicos com achados (*takeaway titles*) nos cards de Série Temporal, Tipos, Categorias e Letalidade Mensal.
  - Série Temporal enriquecida com linha tracejada de média do período e anotação automática do pico máximo; Índice de Letalidade Mensal com linha de média histórica.
  - Gráfico de rosca substituído por barras horizontais ordenadas com destaque pré-atentivo na categoria líder.

## [1.1.0] - 2026-12-15

### Adicionado / Melhorado (Fase 1 — UX & Dashboard 2.0)
- Layout migrado para `bslib::page_navbar()` (Bootstrap 5 nativo) com `nav_menu` agrupando *Operação* e *Projeto* e alternador de modo claro/escuro (`bslib::input_dark_mode()`).
- **Monitor Dinâmico 2.0** (`R/mod_dashboard.R`):
  - Sidebar recolhível (`bslib::sidebar()`) com filtros reativos instantâneos, busca por palavra-chave (`debounce(300)`), seleção múltipla de portais, filtros por categoria/gênero, botão *Limpar filtros* e toggle *Apenas crimes violentos* ativo por padrão.
  - 4 `bslib::value_box()` modernos (Notícias, Crimes Letais, Gravidade Crítica e Portais/Top Tipos).
  - Gráficos em **Plotly nativo** dentro de `bslib::card(full_screen = TRUE)`: Série Temporal com seletor de granularidade (*Diária/Semanal/Mensal*) e média móvel (7 períodos); Top 15 Tipos colorido pela gravidade semântica; distribuição por Categoria; Perfil das Vítimas (*Gênero × Faixa Etária*); e Cobertura *Portal × Categoria*.
  - Tabela de Notícias com **títulos clicáveis** (com sanitização XSS e validação `^https?://`), badges coloridos de gravidade e download CSV compatível com Excel BR (`write_excel_csv`).
- **Relatórios & Auditoria dinâmicos** (`R/mod_relatorios.R`): cards `bslib` expansíveis, gráfico de letalidade mensal em Plotly nativo e cálculo dinâmico sobre a base carregada (com fallback para CSVs estáticos).
- Novo Design System em `www/style.css` com tokens CSS, paleta semântica de gravidade e suporte a modo escuro.

## [1.0.0] - 2026-12-15

### Segurança
- Removidas credenciais hardcoded de `configurar_rsconnect.R` (leitura via `RSCONNECT_ACCOUNT`, `RSCONNECT_TOKEN` e `RSCONNECT_SECRET`).
- Aplicada validação efetiva de `CRIMES_AM_PIPELINE_KEYS` / `PIPELINE_AUTH_ENABLED` antes de acionar scraping no painel *Controle da Coleta*.
- Adicionada proteção para `.Renviron` e `.env*` em `.gitignore` e `.rscignore`.

### Corrigido
- Corrigida extração de datas ISO-8601 (`parse_iso_date_safe()`) e isolamento de falhas por portal (`tryCatch`) em `scripts/01_scraping.R`, restaurando coleta com datas exatas no **Em Tempo** e atualizando seletor/paginação de **A Crítica** (4/4 portais operacionais).
- Movidos `01_exportar_para_validacao.R` e `02_aplicar_validacao.R` de `R/` para `scripts/`, evitando auto-execução ao iniciar o Shiny.
- Corrigido bug de scoping no `dplyr` (`filter(.data$portal == .env$portal)`) em `R/visualizacao_lacunas.R`, `R/exportacao_relatorios.R` e `R/gestao_arquivos_raw.R`.
- Corrigida geração de anomalias em `scripts/04_analysis.R` (passou a filtrar `df` em vez de `viol`).
- Corrigido classificador heurístico em `R/classification_utils.R` (remoção de código morto/mojibake, inclusão de `feminicidio`/`chacina` na regra principal, fronteiras de palavra `\b`, tratamento `"faça"` vs `"faca"`, normalização em `extrair_genero()` e correção de `"Violência Letal Contextual"`).
- Corrigido `select(-flag_validado)` em `validador_classificacao.R` e leitura tolerante a tipos/CSVs vazios em `scripts/02_parse.R`.
- Corrigidos filtros de data hardcoded em 2025 em `R/mod_dashboard.R`, remoção de blocos duplicados em `R/mod_controle_coleta.R`, `ultima_atualizacao` em `app.R` e remoção do módulo órfão `mod_controle_pipeline`.

### Adicionado / Melhorado
- Execução assíncrona do scraping/pipeline no Shiny via `callr::r_bg()` com streaming de log e cancelamento real em `R/mod_coleta_execucao.R`.
- Modularização de `R/mod_controle_coleta.R` em `R/mod_coleta_execucao.R`, `R/mod_coleta_inventario.R` e `R/mod_coleta_metricas_relatorios.R`.
- Persistência automática de validações manuais (`R/validacao_overrides.R`) reaplicadas em `scripts/03_cleaning.R`.
- Camada de persistência SQLite opcional com fallback transparente para CSV (`R/storage_db.R`).
- CI no GitHub Actions (`.github/workflows/ci.yml`), testes de regressão e smoke test completo dos módulos Shiny (`49/49` testes passando).
- Organização da raiz: docs auxiliares movidos para `doc/` e scripts de deploy redundantes arquivados em `scripts/legacy/`.

## [0.0.9] - 2026-01-03

### Adicionado
- Artigo científico em `.Rmd` renderizado no app (com fallback quando `rmarkdown/pandoc` não estiver disponível).
- Metadados de execução do pipeline (run id, parâmetros e variáveis de ambiente) registrados em JSON por run.
- Orquestração opcional reprodutível via `targets` (`_targets.R`).

### Atualizado
- Scraper: `GET` robusto com `robots.txt` (quando disponível), suporte a `Retry-After`, cache por URL e user-agent com URL do repositório.
- Deduplicação configurável por `CRIMES_AM_DEDUP_POR` (colunas) e janela parametrizada em `scripts/02_parse.R`.
- Dashboard/relatórios: filtros mais explícitos e textos de contexto para interpretação dos indicadores.
- Dependências: adiciona `robotstxt`, `jsonlite` e `targets` ao projeto.

### Removido
- `ArtigoWebSrapingSegurancapublica.md` (substituído por `ArtigoWebSrapingSegurancapublica.Rmd`).
- Artefatos HTML versionados (outputs gerados localmente) e reorganização de scripts exploratórios para `legacy/`.

## [0.0.8] - 2025-12-29

### Atualizado
- Aba "Controle de Coleta": filtros de lacunas por `Portal` + `Ano` (desde 2000) + `Mês` (ou "Todos"), mantendo a visualização mês a mês desde janeiro/2025.
- Aba "Controle de Coleta": tabela "Cobertura por portal" agora mostra `Dias faltando` e `Cobertura (%)` além do período e totais.
- Aba "Controle de Coleta": feedback de execução mais explícito (status PRONTO/EM ANDAMENTO/ATENÇÃO/ERRO/OK, mensagens e aviso quando o pipeline está desativado).

### Removido
- Aba "Apresentação": painel "Executar pipeline (admin)".

## [0.0.7] - 2025-12-28

### Adicionado
- Painel de "Lacunas por portal" reorganizado para exibir todos os meses desde janeiro de 2025 e os dias que ainda faltam coletar.
### Atualizado
- Metadados e documentação de versionamento ajustados para a nova release.

## [0.0.1] - 2025-01-XX

### Adicionado
- Nova aba "Apresentação" no dashboard Shiny com conteúdo do arquivo `APRESENTACAO.md`
- Função `carregar_apresentacao()` para renderizar markdown como HTML formatado
- Logos da UFAM e ICET adicionadas no cabeçalho do aplicativo
- Arquivo `APRESENTACAO.md` criado com descrição completa do projeto e parcerias
- Sistema de versionamento implementado com scripts automatizados
- Documentação de versionamento (VERSIONAMENTO.md e INSTRUCOES_GIT.md)
- Coletor de notícias do portal **A Crítica** (acritica.com) implementado

### Limitações Conhecidas
- **Fonte de dados:** A versão atual extrai informações exclusivamente do portal A Crítica. Expansão para outros portais está planejada para versões futuras.

### Modificado
- Layout do cabeçalho: logos reposicionadas horizontalmente (lado a lado)
  - Lado esquerdo: UFAM e ICET (dispostas horizontalmente)
  - Lado direito: LAMAPP e NuPeC (dispostas horizontalmente)
- Série mensal corrigida: alterado de `plotOutput` para `plotlyOutput` para reatividade
- Melhorado tratamento de erros na série mensal para evitar páginas em branco
- Aba "Apresentação" posicionada como primeira guia do dashboard
- Arquivo `.gitignore` atualizado com exclusões apropriadas

### Corrigido
- Série mensal agora é reativa aos filtros de data selecionados
- Página não aparece mais em branco quando não há dados disponíveis
- Gráfico da série mensal exibe mensagem informativa quando não há dados

---

## Versões Anteriores

### Características Principais
- Visual Profissional + Backend Blindado
- Dashboard Shiny com múltiplas abas de análise
- Sistema de classificação heurística e NLP (Processamento de Linguagem Natural)
- Pipeline completo de scraping e processamento de dados
- Interface interativa com filtros e visualizações dinâmicas

