# Guia de Automação — Atualização de Publicações do INCT INTERAS

Este documento descreve como executar e automatizar o pipeline de atualização de artigos científicos, métricas bibliométricas e perfis de pesquisadores do portal do INTERAS.

---

## 1. Visão Geral do Pipeline

| Etapa | Script / Comando | O que faz |
|---|---|---|
| **1. Coleta OpenAlex** | `scripts/sync_openalex.py` | Lê os ORCIDs em `pessoas/**/*.qmd`, consulta artigos publicados a partir de `2022-12-01` no OpenAlex e deduplica contra o `.bib` mestre. |
| **2. Geração de `.qmd`** | `gera_pub_bib2.R` | Converte o `.bib` consolidado em arquivos `.qmd` em `publicacoes/artigos/` de forma **incremental** (preserva inalterados e remove órfãos). |
| **3. Enriquecimento de perfis** | `scripts/enrich_profiles.py` | Atualiza os indicadores do OpenAlex (*h-index*, *i10*, citações), a lista de publicações e os links de grupo em `pessoas/**/*.qmd`. |
| **4. Bibliometria e redes** | `scripts/analise_bibliometrica.R` | Enriquece os DOIs via OpenAlex (com cache em `local_only/`), calcula redes temporais (2022–2026) e grava `scripts/dados_bibliometria.rds` para `interas-em-numeros.qmd`. |
| **5. Renderização e publicação** | `quarto render` + `git push` | Compila o site estático em `docs/` e publica via GitHub Pages. |

---

## 2. Execução Manual (Sob Demanda)

Sempre que quiser atualizar o site localmente:

```bash
# 1. Buscar apenas artigos inéditos usando o consolidado atual como base
python3 scripts/sync_openalex.py --base-bib INTERAS_atualizado.bib

# (Opcional) Simular antes sem gravar arquivos:
# python3 scripts/sync_openalex.py --base-bib INTERAS_atualizado.bib --dry-run

# 2. Gerar/atualizar incrementalmente os .qmd de artigos
Rscript gera_pub_bib2.R

# 3. Atualizar métricas OpenAlex e listas de publicações nos perfis
python3 scripts/enrich_profiles.py

# 4. Atualizar dados bibliométricos e redes para "O INCT em Números"
# (Na primeira execução, garanta os pacotes R: Rscript scripts/R/check_packages.R)
Rscript scripts/analise_bibliometrica.R

# 5. (Opcional) Gerar o Relatório Executivo em PDF para a Coordenação em local_only/
quarto render scripts/relatorio_executivo_coordenacao_interas.qmd && mv scripts/relatorio_executivo_coordenacao_interas.pdf local_only/

# 6. Renderizar o site completo em docs/
quarto render

# 7. Revisar alterações e publicar
git status
git add INTERAS_atualizado.bib publicacoes/ pessoas/ scripts/dados_bibliometria.rds docs/
git commit -m "Atualização periódica de publicações e bibliometria via OpenAlex/ORCID"
git push origin main
```

> **Integração com o Zotero:** Se houver artigos inéditos, o passo 1 gera `local_only/novos_artigos_YYYYMMDD.bib` (ignorado pelo Git). Basta importar esse arquivo diretamente na coleção do grupo INTERAS no Zotero (`https://www.zotero.org/groups/5921410/interas`) sem risco de duplicar registros anteriores.

---

## 3. Manutenção e Curadoria

- **Remover um artigo fora de escopo:**
  1. Adicione o DOI do artigo (um por linha) em `scripts/exclude_dois.txt`.
  2. Remova a entrada correspondente de `INTERAS_atualizado.bib`.
  3. Rode `Rscript gera_pub_bib2.R` — o script remove automaticamente o `.qmd` órfão de `publicacoes/artigos/`.
- **Adicionar novos ORCIDs:**
  - Inclua o bloco abaixo em `about.links` no arquivo `.qmd` do pesquisador em `pessoas/<categoria>/<nome>.qmd`:
    ```yaml
        - icon: person-badge
          text: ORCID
          href: "https://orcid.org/0000-0000-0000-0000"
    ```
  - Na próxima execução de `sync_openalex.py` e `enrich_profiles.py`, o pesquisador entra automaticamente.
- **Vincular pesquisadores a grupos:**
  - Adicione links para `/pessoas/<categoria>/<nome>.qmd` diretamente na página do grupo em `grupos/*.qmd` **ou** registre o vínculo em `scripts/grupos_membros.json`.

---

## 4. Opção A — Automação Local via `cron`

Se preferir rodar na própria máquina (ex.: todo dia 1º do mês às 08h00) e revisar antes de publicar, crie um script `local_only/atualizar_site.sh` (ou rode manualmente):

```bash
#!/usr/bin/env bash
set -euo pipefail

cd /home/mario/docs/Projetos/IPEN/INCT_INTERAS_202212/interaswebsite

python3 scripts/sync_openalex.py --base-bib INTERAS_atualizado.bib
Rscript gera_pub_bib2.R
python3 scripts/enrich_profiles.py
Rscript scripts/analise_bibliometrica.R
quarto render scripts/relatorio_executivo_coordenacao_interas.qmd && mv scripts/relatorio_executivo_coordenacao_interas.pdf local_only/
quarto render
```

Para agendar no `crontab -e` (gera tudo localmente para revisão, sem `git push` automático):

```cron
0 8 1 * * /home/mario/docs/Projetos/IPEN/INCT_INTERAS_202212/interaswebsite/local_only/atualizar_site.sh >> /tmp/interas_sync.log 2>&1
```

---

## 5. Opção B — Automação Completa na Nuvem (GitHub Actions)

Para automatizar 100% no GitHub (com abertura automática de **Pull Request** mensal para você apenas aprovar o *merge* antes de ir ao ar), crie `.github/workflows/atualizar-publicacoes.yml`:

```yaml
name: Atualizar Publicações (OpenAlex/ORCID)

on:
  schedule:
    # Todo dia 1º de cada mês às 09:00 UTC (06:00 BRT)
    - cron: "0 9 1 * *"
  workflow_dispatch:

permissions:
  contents: write
  pull-requests: write

jobs:
  sync-publications:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v4

      - name: Configurar Python
        uses: actions/setup-python@v5
        with:
          python-version: "3.12"

      - name: Instalar PyYAML
        run: pip install pyyaml

      - name: Configurar R
        uses: r-lib/actions/setup-r@v2

      - name: Instalar pacotes R necessários
        run: Rscript scripts/R/check_packages.R && Rscript -e 'install.packages(c("biblio", "glue"), repos="https://cloud.r-project.org")'

      - name: Instalar Quarto
        uses: quarto-dev/quarto-actions/setup@v2

      - name: Sincronizar OpenAlex, perfis, bibliometria e renderizar site
        run: |
          python3 scripts/sync_openalex.py --base-bib INTERAS_atualizado.bib
          Rscript gera_pub_bib2.R
          python3 scripts/enrich_profiles.py
          Rscript scripts/analise_bibliometrica.R
          quarto render

      - name: Abrir Pull Request com as atualizações
        uses: peter-evans/create-pull-request@v6
        with:
          commit-message: "chore: atualização mensal de publicações via OpenAlex/ORCID"
          title: "Atualização mensal de publicações (OpenAlex/ORCID)"
          body: "Atualização automática de artigos, métricas OpenAlex e perfis em `pessoas/`."
          branch: bot/atualizar-publicacoes
```

> **Dica:** O modelo com Pull Request permite conferir rapidamente o diff dos novos artigos antes de publicar em `main`. Caso queira usar uma chave gratuita da API do OpenAlex no futuro (para paginação via cursor), basta cadastrar o secret `OPENALEX_API_KEY` no repositório e passá-lo como variável de ambiente no step de sincronização.
