# Monitor de Crimes Violentos - Amazonas

**Versão:** 1.6.0 (2026-12-16)

## Sobre o projeto

O **Monitor de Crimes Violentos - Amazonas** é uma ferramenta experimental de monitoramento automatizado de notícias sobre crimes violentos no estado do Amazonas. O sistema integra tecnologias de **web scraping**, **processamento de linguagem natural (NLP)** e **visualização interativa de dados** para coletar, classificar e analisar notícias policiais publicadas em portais de notícias locais.

### Portais monitorados e janela histórica disponível (2015–2026)

- **A Crítica** ([acritica.com/policia](https://www.acritica.com/policia)) — arquivo contínuo via WordPress REST API desde **2015/2016**
- **D24AM** ([d24am.com/policia](https://d24am.com/policia/)) — arquivo contínuo via WordPress REST API desde **2016/2017**
- **Em Tempo** ([emtempo.com.br/category/policia](https://emtempo.com.br/category/policia/)) — arquivo contínuo via WordPress REST API desde **2021/2022**
- **G1 Amazonas** ([g1.globo.com/am/amazonas](https://g1.globo.com/am/amazonas/)) — coleta via feed RSS recente (cobertura salva a partir de **2025**)

> *Nota metodológica de comparabilidade temporal:* ao comparar volumes absolutos entre anos anteriores a 2022 e posteriores a 2022, considere a entrada progressiva dos portais na série histórica (*A Crítica* em 2016, *D24AM* em 2017 e *Em Tempo* em 2022). Para comparações estritamente homogêneas entre os três grandes portais locais, utilize o recorte **2022–2026** ou filtre por portal individualmente.

### Principais funcionalidades e metodologia (v1.3.0)

- **Coleta automatizada, paralela, incremental e na nuvem**: scraping multiportal (`A Crítica`, `D24AM`, `Em Tempo` via WordPress REST API com *HTTP Keep-Alive*, `gzip` e *retry/backoff* + fallback HTML/RSS; e `G1 Amazonas` via RSS) executado em paralelo por portal via `callr::r_bg()`, com modo incremental por *checkpoint* (`data_inicio = "auto"`) e atualização diária automática via GitHub Actions (`.github/workflows/coleta_diaria.yml`).
- **Deduplicação, territorialização e persistência**: padronização tolerante a tipos em `02_parse.R`, enriquecimento territorial estruturado (`zona_manaus`, `municipio_am`), identificação de ocorrências únicas *cross-portal* (`grupo_evento`, `possivel_duplicata_cross_portal`, similaridade de Jaccard em janela ±1 dia) e persistência híbrida CSV + SQLite (`R/storage_db.R`).
- **Classificação vetorizada híbrida + preservação de validação humana (HITL)**: regras heurísticas 100% vetorizadas em passagem única (`R/classification_utils.R`, >14× mais rápidas) + suporte a modelos NLP, preservando automaticamente correções validadas por humanos (`R/validacao_overrides.R`) a cada reexecução do pipeline.
- **Análise quantitativa e Data Storytelling**: Monitor Dinâmico (`bslib` 5) com síntese narrativa executiva, deltas de período, médias móveis, anotações de pico e índice de letalidade mensal dinâmico.
- **Análise textual e qualitativa da violência**: módulo dedicado (`R/analise_textual.R`, `R/mod_analise_textual.R`) com **Bigramas** (*modus operandi* e territorialidade), **TF-IDF discriminativo** por portal/categoria (viés editorial), **codificação temática** (*Meio/Instrumento × Espaço/Território × Enquadramento Midiático*, incluindo especificidade fluvial amazônica) e **KWIC** (*Key Word In Context*) com destaque seguro e link para a fonte original.
- **Conteúdo técnico e reprodutibilidade**: artigo científico em `.Rmd` renderizado no app, suíte automatizada `testthat` e integração contínua (GitHub Actions).

### Objetivos

O projeto visa contribuir para a pesquisa em **ciência de dados** e **avaliação de políticas públicas**, fornecendo uma base de dados estruturada e análises que possam apoiar:

- Estudos sobre padrões de criminalidade no Amazonas.
- Avaliação de políticas de segurança pública.
- Pesquisas acadêmicas em ciências sociais e criminologia.
- Monitoramento de tendências e indicadores de violência.

---

## Tecnologias utilizadas

- **R**: linguagem principal para desenvolvimento.
- **Shiny + bslib**: interface web interativa.
- **Tidymodels**: suporte a modelos de machine learning.
- **Web scraping**: `httr`, `rvest`, `xml2` e `robotstxt`.
- **NLP**: rotinas de processamento de texto para classificação e enriquecimento.
- **Visualização**: `ggplot2`, `plotly`, `DT` e `reactable`.

---

## Leituras e cuidados para análise criminológica

- A **unidade de análise** aqui é a *notícia publicada*, não o boletim de ocorrência ou processo judicial.
- Os indicadores refletem a **cobertura midiática**, não a totalidade dos crimes ocorridos (viés de seleção da mídia).
- Mudanças editoriais dos portais podem afetar as séries (por exemplo, novas seções, reestruturação de páginas, alterações de layout).
- As categorias e tipologias buscam dialogar com a literatura em violência/criminalidade, mas são simplificações operacionais.

---

## Status do projeto

O projeto está em **evolução contínua**, com melhorias regulares no pipeline de coleta, deduplicação, classificação e apresentação dos indicadores.

Para histórico de alterações, consulte o arquivo [`CHANGELOG.md`](CHANGELOG.md).

---

## Licença

Este projeto é distribuído sob a licença MIT. Consulte o arquivo [`LICENSE`](LICENSE).
