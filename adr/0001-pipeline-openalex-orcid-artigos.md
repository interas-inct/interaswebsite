# ADR 0001: Pipeline OpenAlex/ORCID para Atualização de Artigos Científicos

- **Data:** 2026-12-17
- **Status:** Aceita
- **Contexto:**
  O `scriptLattes` deixou de funcionar após mudanças estruturais e barreiras anti-bot na Plataforma Lattes do CNPq. Enquanto se verifica a disponibilidade institucional do Extrator Lattes oficial (XML) para cobertura completa (incluindo patentes e softwares do INPI), o site do INCT INTERAS precisa manter a seção de artigos (`publicacoes/artigos/`) atualizada de forma automatizada e integrada ao grupo do Zotero (`https://www.zotero.org/groups/5921410/interas`).

## Decisão

Adotar um pipeline híbrido baseado em **OpenAlex + ORCID** com saída em **BibTeX (`.bib`)** e geração **incremental** de `.qmd`:

1. **Fonte de identificadores:** Os ORCIDs são lidos dinamicamente dos perfis em `pessoas/**/*.qmd` (46 membros com ORCID verificado na primeira etapa; novos ORCIDs entram automaticamente).
2. **Coleta e recorte:** O script `scripts/sync_openalex.py` consulta a API pública do OpenAlex (`https://api.openalex.org/works`) filtrando por `author.orcid` e `from_publication_date:2022-12-01` (início do INCT INTERAS), utilizando recorte temporal sem restrição rígida de coautoria interna ou menção textual ao INCT, com suporte a lista de exclusão manual (`scripts/exclude_dois.txt`).
3. **Deduplicação e integração com Zotero:** Os trabalhos retornados são deduplicados por DOI normalizado (e título normalizado como fallback) contra o `.bib` mestre existente. O script gera:
   - Um `.bib` mestre consolidado atualizado;
   - Um arquivo separado apenas com os artigos inéditos (`local_only/novos_artigos_YYYYMMDD.bib`) para importação direta no Zotero sem duplicatas;
   - Um relatório resumido da execução.
4. **Renderização incremental:** O script `gera_pub_bib2.R` passa a operar em modo incremental (gravando apenas `.qmd` novos ou cujo conteúdo mudou, sem apagar todo o diretório `publicacoes/artigos/` a cada execução), preservando timestamps e otimizando o `quarto render`.

## Consequências

- **Positivas:** Independência de *web scraping* frágil no Lattes para artigos; compatibilidade direta com o fluxo Zotero; builds Quarto mais rápidos.
- **Limitações conhecidas:** Membros ainda sem ORCID (47 de 93) não são cobertos até que seus ORCIDs sejam cadastrados; patentes e softwares nacionais (INPI) continuam fora do escopo do OpenAlex e dependem de curadoria manual ou futuro uso do Extrator Lattes XML.
