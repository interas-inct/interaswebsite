# ADR 0002: Seção "O INCT em Números" — Análises Bibliométricas e Evolução da Rede (2022–2026)

**Status:** Implementado (auditado e corrigido)  
**Data:** 2026-12-17

---

## 1. Intenção e Objetivo

Criar a seção **O INCT em Números** (`interas-em-numeros.qmd`) no site oficial do INCT INTERAS para demonstrar, com dados auditáveis e visualizações interativas, como o INCT fomentou a **colaboração em rede**, a **integração entre laboratórios/ICTs** e a **internacionalização** desde sua criação (2022) até o presente (2026).

---

## 2. Escopo

### Objetivos (Goals)
- **Evolução temporal (2022–2026):** mostrar ano a ano o crescimento da produção (2022: 23, 2023: 177, 2024: 199, 2025: 204, 2026: 233+ artigos), da taxa de coautoria **intra-INCT** (artigos envolvendo $\ge 2$ grupos/ICTs do INTERAS) e das métricas estruturais da rede (densidade, número de componentes e tamanho do maior componente conectado).
- **Identificação de Hubs e Pontes:** mapear os pesquisadores mais conectados (*degree* / força de coautoria) e os pesquisadores-ponte (*betweenness centrality*) que conectam diferentes subgrupos do INCT.
- **Colaboração Institucional e Internacional:** quantificar e visualizar parcerias entre as ICTs nacionais participantes e instituições estrangeiras.
- **Evolução Temática:** mapear a convergência de tópicos/conceitos ao longo do tempo.
- **Reprodutibilidade e Atualização Simples:** manter um pipeline em R que possa ser reexecutado sempre que `INTERAS_atualizado.bib` for atualizado, sem que o `quarto render` dependa de chamadas de rede/API.

### Não-Objetivos (Non-Goals)
- Ranquear pesquisadores individualmente por produtividade para fins avaliativos punitivos (o foco é **topologia de rede e colaboração**, não ranking individual de mérito).
- Alterar o pipeline de geração das páginas de artigos individuais (`gera_pub_bib2.R`).

### Anti-Objetivos (Anti-Goals)
- Não usar nomes brutos do `.bib` sem desambiguação (o que fragmentaria nós como `Souza, Divanizia` / `Souza, Divanizia N.` / `Souza, Divanizia Do Nascimento`).
- Não rodar consultas à API do OpenAlex durante `quarto render` (tornaria o build do site lento e frágil).

---

## 3. Restrições e Achados do Repositório

- `INTERAS_atualizado.bib` possui **837 entradas** (835 `@article`, 2 `@misc`), das quais **825 (98,6%) têm DOI**, mas está em formato BibLaTeX sem `affiliations`, `keywords` ou `cited-references`.
- Os cadastros em `pessoas/*/*.qmd` e `grupos/` contêm nomes, ORCIDs e vínculos de grupos/laboratórios que permitem identificar quais autores pertencem ao INCT INTERAS e a qual ICT/grupo pertencem.
- O `_quarto.yml` já possui o item comentado `interas-em-numeros.qmd` no menu `INCT INTERAS` e usa `output-dir: docs`.
- Os pacotes R necessários (`bibliometrix`, `openalexR`, `igraph`, `visNetwork`, `plotly`, `yaml`, `dplyr`, `tidyr`) ainda não estão instalados no ambiente atual e deverão ser instalados na fase de execução.

---

## 4. Abordagens Consideradas

1. **Opção 1 (Escolhida) — Pipeline 100% R (`openalexR` + `bibliometrix` + `igraph`) + Widgets Interativos (`visNetwork` + `plotly`) em `interas-em-numeros.qmd`:**
   - Enriquecimento via OpenAlex a partir dos 825 DOIs (com cache local para reexecuções incrementais), cruzamento com `pessoas/` e `grupos/`, análise com `bibliometrix` + `igraph` e saída pré-processada em `.rds` consumida pelo Quarto.
   - *Trade-off:* mantém todo o ecossistema em R/Quarto (alinhado ao `gera_pub_bib2.R`), oferece grafos interativos (zoom, clique, filtro por ano em abas) sem exigir manutenção de JS customizado.
2. **Opção 2 — Gráficos estáticos (`ggraph`/`ggplot2` em SVG):** mais leve, mas sem exploração interativa dos nós e conexões.
3. **Opção 3 — JSON + JS customizado (ECharts/D3):** permite animação contínua de timeline, mas adiciona complexidade de manutenção em JS no repositório.

---

## 5. Arquitetura da Solução

1. **Script de Enriquecimento e Análise (`scripts/analise_bibliometrica.R`):**
   - Lê `INTERAS_atualizado.bib` e extrai os DOIs (e metadados de fallback para os ~12 registros sem DOI).
   - Consulta OpenAlex via `openalexR` em lotes por DOI, salvando cache incremental em `local_only/cache_openalex_bibliometria.rds`.
   - Lê os perfis de `pessoas/*/*.qmd` (YAML frontmatter: `title`, `orcid`, categoria, grupo) e `scripts/grupos_membros.json` para mapear **Autores INTERAS** e seus respectivos **Grupos/ICTs**.
   - Constrói o dataframe estruturado compatível com `bibliometrix`, calcula métricas anuais (2022–2026) e acumuladas com `bibliometrix` + `igraph`, e grava os resultados consolidados em `scripts/dados_bibliometria.rds`.
2. **Página Quarto (`interas-em-numeros.qmd`) e Menu (`_quarto.yml`):**
   - Descomenta `O INCT EM NÚMEROS` -> `interas-em-numeros.qmd` em `_quarto.yml` e adiciona `interas-em-numeros.qmd` em `project.render`.
   - Lê `scripts/dados_bibliometria.rds` e renderiza:
     - **Visão Geral & Evolução Temporal (2022–2026):** cards de resumo + gráficos `plotly` (publicações anuais, % intra-INCT, % internacional, evolução da densidade e do maior componente conectado).
     - **Rede de Coautoria INTERAS:** abas por período (*Acumulada 2022–2026*, *2022*, *2023*, *2024*, *2025*, *2026*) com `visNetwork`, nós coloridos por grupo/ICT, tamanho por grau (*hubs*) e tabela resumida de *hubs* e *pontes* (*betweenness*).
     - **Rede Institucional & Internacionalização:** top instituições parceiras e distribuição geográfica.
     - **Mapa Temático:** evolução e agrupamento dos principais tópicos/conceitos.

---

## 6. Decisão de Consistência Dinâmica (Zero Hardcode de Anos e Tipos)

Para garantir que futuras execuções incrementais do pipeline (`sync_openalex.py` + `gera_pub_bib2.R` + `analise_bibliometrica.R`) mantenham **100% de consistência numérica** entre o arquivo mestre `INTERAS_atualizado.bib`, a listagem de **Produção** (`Artigo` vs. `Outros`) e a página **O INCT em Números**:

1. **Período dinâmico (`anos_alvo`):** `analise_bibliometrica.R` e `calcular_metricas_e_redes()` derivam `anos_alvo` automaticamente dos anos presentes em `INTERAS_atualizado.bib` (`>= 2022`), incluindo publicações *early access* de anos futuros (ex.: 2027) sem necessidade de editar scripts ou `.qmd`.
2. **Chave acumulada estável (`"acumulada"`):** as redes anuais e a rede acumulada usam chaves estáveis no `.rds` e geram dinamicamente as abas Bootstrap no `interas-em-numeros.qmd` para todos os anos encontrados.
3. **Discriminação por `bibtype`:** `ler_bib_dois()` extrai o tipo de entrada BibTeX (`@article` vs. `@misc`/outros), permitindo que o card principal exiba o total completo do `.bib` acompanhado do detalhamento dinâmico (`N artigos + M outros`), conciliando integralmente o total com o filtro `Artigo (N)` da página de Produção e com os relatórios da coordenação.
