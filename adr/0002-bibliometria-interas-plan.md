# O INCT em Números (Bibliometria & Redes) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Construir o pipeline reprodutível em R (`openalexR` + `bibliometrix` + `igraph`) e a página interativa `interas-em-numeros.qmd` demonstrando a evolução temporal da colaboração em rede do INCT INTERAS de 2022 a 2026.

**Architecture:** Um orquestrador R (`scripts/analise_bibliometrica.R`) lê `INTERAS_atualizado.bib` e os perfis de `pessoas/*/*.qmd`, enriquece os 825 DOIs via API do OpenAlex com cache incremental em `local_only/`, calcula métricas de rede anuais (2022–2026) e acumuladas com `bibliometrix` + `igraph`, e persiste `scripts/dados_bibliometria.rds`. A página `interas-em-numeros.qmd` lê apenas o `.rds` pré-processado e renderiza gráficos `plotly` e redes `visNetwork` sem chamadas de API durante o `quarto render`.

**Tech Stack:** R (`openalexR`, `bibliometrix`, `igraph`, `visNetwork`, `plotly`, `yaml`, `dplyr`, `tidyr`, `stringr`, `DT`), Quarto Website (`_quarto.yml`).

**Spec:** [0002-bibliometria-interas-em-numeros.md](file:///home/mario/docs/Projetos/IPEN/INCT_INTERAS_202212/interaswebsite/adr/0002-bibliometria-interas-em-numeros.md)

## Global Constraints

- `INTERAS_atualizado.bib` (837 entradas; 825 com DOI) está em BibLaTeX (`date`, `journaltitle`) e não possui afiliações nem citações; toda afiliação/desambiguação vem do OpenAlex + `pessoas/*/*.qmd`.
- `docs/` é o `output-dir` do Quarto no `_quarto.yml`: nunca gravar fontes ou dados intermediários dentro de `docs/`.
- `quarto render` não deve fazer requisições HTTP ao OpenAlex; todo dado consumido por `interas-em-numeros.qmd` vem de `scripts/dados_bibliometria.rds`.
- Cache de API fica em `local_only/cache_openalex_bibliometria.rds` (já ignorado pelo `.gitignore`).
- Foco analítico em topologia de rede, evolução temporal (2022–2026), hubs, pontes e colaboração intra-INCT/internacional — sem ranking punitivo de produtividade individual.

## Review Focus

- **Registros sem DOI (~12 artigos de 837):** devem ser preservados nas contagens anuais de produção a partir do `.bib`, sem quebrar o lote de consultas ao OpenAlex.
- **Formatação variável de `date` no BibLaTeX (`2024`, `2024-06`, `2024-06-27`):** extração do ano deve usar os 4 primeiros dígitos válidos (`^(\\d{4})`).
- **Autorias sem afiliação ou sem ORCID no OpenAlex:** fallback por correspondência normalizada de nome contra `pessoas/*/*.qmd`, evitando `NA` silencioso nos rótulos de grupo/ICT.
- **Subgrafos anuais esparsos (ex.: 2022 com apenas 23 artigos):** se um ano tiver poucas arestas, `igraph`/`visNetwork` não pode falhar por grafo vazio ou nós isolados sem atributo `group`.
- **Rate limit / falhas parciais da API OpenAlex:** busca em lotes de 50 DOIs com cache incremental salvo a cada lote bem-sucedido.

---

### Task 1: Verificar e Instalar Pacotes R Necessários

**Files:**
- Create: `scripts/R/check_packages.R`

**Interfaces:**
- Produces: ambiente R com `openalexR`, `bibliometrix`, `igraph`, `visNetwork`, `plotly`, `yaml`, `dplyr`, `tidyr`, `stringr`, `DT` carregáveis.

- [ ] **Step 1: Criar `scripts/R/check_packages.R` que verifica e instala pacotes faltantes**

```r
required_pkgs <- c(
  "openalexR", "bibliometrix", "igraph", "visNetwork",
  "plotly", "yaml", "dplyr", "tidyr", "stringr", "DT"
)
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}
loaded <- vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)
print(loaded)
if (!all(loaded)) stop("Pacotes faltantes: ", paste(names(loaded)[!loaded], collapse = ", "))
```

- [ ] **Step 2: Executar `Rscript scripts/R/check_packages.R` e confirmar todos `TRUE`**

Run: `Rscript scripts/R/check_packages.R`
Expected: Todos os pacotes retornam `TRUE`, código de saída `0`.

---

### Task 2: Mapeamento de Membros e Grupos INTERAS (`scripts/R/mapear_membros.R`)

**Files:**
- Create: `scripts/R/mapear_membros.R`
- Test: `scripts/R/test_mapear_membros.R`

**Interfaces:**
- Consumes: `pessoas/*/*.qmd`, `scripts/grupos_membros.json`
- Produces: `mapear_membros_interas(pessoas_dir = "pessoas", grupos_json = "scripts/grupos_membros.json")` retornando `data.frame` com colunas `nome`, `nome_norm`, `orcid`, `categoria`, `instituicao`, `grupo`, `arquivo`.

- [ ] **Step 1: Escrever teste de fumaça `scripts/R/test_mapear_membros.R`**

Verifica que `mapear_membros_interas()` retorna `> 30` membros, colunas obrigatórias presentes, ORCIDs no formato `0000-000X-XXXX-XXXX` (ou `NA`) e nenhuma linha com `nome` vazio.

- [ ] **Step 2: Executar o teste para confirmar falha antes da implementação**

Run: `Rscript scripts/R/test_mapear_membros.R`
Expected: FAIL ("cannot open file 'scripts/R/mapear_membros.R'").

- [ ] **Step 3: Implementar `mapear_membros_interas()` em `scripts/R/mapear_membros.R`**

Ler o YAML frontmatter entre `---` com `yaml::yaml.load()`, extrair `title` e o link `ORCID` em `about$links`, extrair a primeira linha não vazia após `### Instituição`, atribuir `categoria` pelo subdiretório e cruzar o caminho relativo com `scripts/grupos_membros.json` via `jsonlite::fromJSON()`.

- [ ] **Step 4: Executar `Rscript scripts/R/test_mapear_membros.R`**

Run: `Rscript scripts/R/test_mapear_membros.R`
Expected: PASS com contagem de membros e ORCIDs válidos impressa.

- [ ] **Step 5: Commit**

```bash
git add scripts/R/check_packages.R scripts/R/mapear_membros.R scripts/R/test_mapear_membros.R
git commit -m "feat(bibliometria): adiciona mapeamento de membros e grupos INTERAS"
```

---

### Task 3: Enriquecimento OpenAlex com Cache Incremental (`scripts/R/enriquecer_openalex.R`)

**Files:**
- Create: `scripts/R/enriquecer_openalex.R`
- Test: `scripts/R/test_enriquecer_openalex.R`

**Interfaces:**
- Consumes: `INTERAS_atualizado.bib`, `local_only/cache_openalex_bibliometria.rds` (se existir)
- Produces:
  - `ler_bib_dois(bib_path = "INTERAS_atualizado.bib")` -> `data.frame` (`bibkey`, `title`, `year`, `doi`, `journal`, `abstract`, `author_raw`)
  - `enriquecer_openalex(bib_df, cache_path = "local_only/cache_openalex_bibliometria.rds")` -> lista com `works_oa` (dataframe do OpenAlex) e `bib_df` (completo, incluindo registros sem DOI).

- [ ] **Step 1: Escrever teste `scripts/R/test_enriquecer_openalex.R`**

Testa `ler_bib_dois()` garantindo `nrow(bib_df) >= 830`, `sum(!is.na(bib_df$doi)) >= 820`, e todos os `year` extraídos como inteiros entre `2022` e `2027` (cobrindo os formatos `2024`, `2024-06` e `2024-06-27`). Testa também `enriquecer_openalex()` em uma amostra de 5 DOIs gravando em arquivo temporário.

- [ ] **Step 2: Executar teste para confirmar falha**

Run: `Rscript scripts/R/test_enriquecer_openalex.R`
Expected: FAIL.

- [ ] **Step 3: Implementar `ler_bib_dois()` e `enriquecer_openalex()` em `scripts/R/enriquecer_openalex.R`**

Parser robusto de entradas `@article`/`@misc` do `.bib` extraindo `bibkey`, `title`, `date`/`year`, `doi`, `journaltitle`, `abstract`, `author`; normalização de DOI (`tolower(trimws(...))`); consulta em lotes de 50 DOIs via `openalexR::oa_fetch(entity = "works", doi = batch, verbose = FALSE)` salvando cache incremental a cada lote.

- [ ] **Step 4: Executar `Rscript scripts/R/test_enriquecer_openalex.R`**

Run: `Rscript scripts/R/test_enriquecer_openalex.R`
Expected: PASS.

- [ ] **Step 5: Commit**

```bash
git add scripts/R/enriquecer_openalex.R scripts/R/test_enriquecer_openalex.R
git commit -m "feat(bibliometria): adiciona parser bib e enriquecimento OpenAlex com cache"
```

---

### Task 4: Análise Bibliométrica, Redes Temporais e Orquestrador (`scripts/R/calcular_redes.R` & `scripts/analise_bibliometrica.R`)

**Files:**
- Create: `scripts/R/calcular_redes.R`
- Create: `scripts/analise_bibliometrica.R`
- Test: `scripts/R/test_calcular_redes.R`

**Interfaces:**
- Consumes: `works_oa`, `bib_df`, `members_df`
- Produces: `scripts/dados_bibliometria.rds` contendo:
  - `resumo_geral` (totais, período, autores únicos, instituições, países, % intra-INCT, % internacional)
  - `serie_anual` (`year`, `n_artigos`, `n_intra_inct`, `pct_intra_inct`, `n_internacional`, `pct_internacional`, `n_nos`, `n_arestas`, `densidade`, `n_componentes`, `maior_componente`)
  - `redes_por_periodo` (lista nomeada `"Acumulada (2022–2026)"`, `"2022"`, `"2023"`, `"2024"`, `"2025"`, `"2026"`, cada uma com `nodes` e `edges` prontos para `visNetwork`, além de `hubs_df` com `degree` e `betweenness`)
  - `instituicoes_df` e `paises_df` (top parceiros nacionais/estrangeiros e evolução)
  - `conceitos_df` e `temas_bib` (coocorrência/mapa temático via `bibliometrix`)

- [ ] **Step 1: Escrever teste `scripts/R/test_calcular_redes.R`**

Usa um conjunto sintético mínimo (3 artigos em 2022–2023 com 4 autores e 2 instituições) para validar cálculo de `serie_anual`, `densidade`, `maior_componente`, `hubs_df` e tratamento seguro de ano com 0 arestas.

- [ ] **Step 2: Executar teste para confirmar falha**

Run: `Rscript scripts/R/test_calcular_redes.R`
Expected: FAIL.

- [ ] **Step 3: Implementar `scripts/R/calcular_redes.R` e `scripts/analise_bibliometrica.R`**

Desambiguar autores por OpenAlex Author ID / ORCID; marcar vínculo INTERAS cruzando ORCID e nome normalizado contra `members_df`; usar `igraph` para métricas topológicas por ano e acumulada e `bibliometrix::oa2bibliometrix()` + `biblioAnalysis()`/`thematicMap()` (ou coocorrência de conceitos OpenAlex) para métricas bibliométricas.

- [ ] **Step 4: Executar `Rscript scripts/R/test_calcular_redes.R` e depois rodar o pipeline completo `Rscript scripts/analise_bibliometrica.R`**

Run: `Rscript scripts/R/test_calcular_redes.R && Rscript scripts/analise_bibliometrica.R`
Expected: Testes passam e `scripts/dados_bibliometria.rds` é gerado com sucesso.

- [ ] **Step 5: Commit**

```bash
git add scripts/R/calcular_redes.R scripts/R/test_calcular_redes.R scripts/analise_bibliometrica.R scripts/dados_bibliometria.rds
git commit -m "feat(bibliometria): gera metricas temporais e redes via OpenAlex, bibliometrix e igraph"
```

---

### Task 5: Página Quarto `interas-em-numeros.qmd` e Integração no Site

**Files:**
- Create: `interas-em-numeros.qmd`
- Modify: `_quarto.yml:7-19` e `_quarto.yml:54-55`

**Interfaces:**
- Consumes: `scripts/dados_bibliometria.rds`
- Produces: `docs/interas-em-numeros.html` via `quarto render interas-em-numeros.qmd`

- [ ] **Step 1: Criar `interas-em-numeros.qmd`**

Seções:
1. **Visão Geral (2022–2026):** cards com totais (publicações, pesquisadores INTERAS conectados, parcerias intra-INCT, países colaboradores).
2. **Evolução Temporal da Rede:** gráficos `plotly` de produção anual vs. coautoria intra-INCT/internacional e evolução de densidade + tamanho do maior componente conectado (2022 → 2026).
3. **Rede Interativa de Coautoria (Hubs & Pontes):** `::: {.panel-tabset}` com abas *Acumulada (2022–2026)*, *2022*, *2023*, *2024*, *2025*, *2026* renderizando `visNetwork` (nós coloridos por instituição/categoria, tamanho por grau) + tabela `DT` dos principais hubs e pontes.
4. **Colaboração Institucional e Internacionalização:** gráfico `plotly` das principais ICTs/universidades parceiras e países.
5. **Dinâmica Temática:** visualização dos principais tópicos/conceitos e nota metodológica transparente (OpenAlex + `bibliometrix` + `igraph`).

- [ ] **Step 2: Atualizar `_quarto.yml`**

Descomentar `O INCT EM NÚMEROS` -> `interas-em-numeros.qmd` no menu e incluir `"interas-em-numeros.qmd"` em `project.render`.

- [ ] **Step 3: Renderizar e verificar no Quarto**

Run: `quarto render interas-em-numeros.qmd`
Expected: Renderização concluída sem erros, gerando `docs/interas-em-numeros.html`.

- [ ] **Step 4: Commit**

```bash
git add interas-em-numeros.qmd _quarto.yml
git commit -m "feat(site): publica secao O INCT em Numeros com evolucao bibliometrica 2022-2026"
```
