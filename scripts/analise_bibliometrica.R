suppressPackageStartupMessages({
  library(openalexR)
  library(igraph)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(yaml)
  library(jsonlite)
})
has_bibliometrix <- requireNamespace("bibliometrix", quietly = TRUE)

source("scripts/R/mapear_membros.R")
source("scripts/R/enriquecer_openalex.R")
source("scripts/R/calcular_redes.R")

cat("=== 1. Mapeando membros INTERAS (pessoas/ e grupos) ===\n")
members_df <- mapear_membros_interas("pessoas", "scripts/grupos_membros.json")
cat(sprintf("Membros mapeados: %d (%d com ORCID)\n", nrow(members_df), sum(!is.na(members_df$orcid))))

cat("\n=== 2. Lendo INTERAS_atualizado.bib ===\n")
bib_df <- ler_bib_dois("INTERAS_atualizado.bib")
cat(sprintf("Publicações no .bib: %d (%d com DOI)\n", nrow(bib_df), sum(!is.na(bib_df$doi))))

cat("\n=== 3. Enriquecendo via OpenAlex (com cache) ===\n")
oa_res <- enriquecer_openalex(bib_df, cache_path = "local_only/cache_openalex_bibliometria.rds", batch_size = 50L)
dois_ativos <- unique(na.omit(bib_df$doi))
works_oa <- oa_res$works_oa |>
  dplyr::filter(doi %in% dois_ativos) |>
  dplyr::distinct(id, .keep_all = TRUE)
doi_year_map <- stats::setNames(bib_df$year, bib_df$doi)
works_oa$year_bib <- ifelse(
  !is.na(works_oa$doi) & works_oa$doi %in% names(doi_year_map),
  as.integer(doi_year_map[works_oa$doi]),
  as.integer(works_oa$publication_year)
)
cat(sprintf("Obras recuperadas no OpenAlex (filtradas pelo .bib ativo): %d\n", nrow(works_oa)))

cat("\n=== 4. Extraindo autorias e calculando métricas de rede ===\n")
auth_df <- extrair_autorias_oa(works_oa, bib_df)
anos_alvo <- sort(unique(na.omit(bib_df$year[bib_df$year >= 2022L])))
resultado <- calcular_metricas_e_redes(auth_df, bib_df, members_df, anos_alvo = anos_alvo)

cat("\n=== 5. Extraindo tópicos/conceitos e resumo bibliometrix ===\n")
conceitos_raw <- tryCatch({
  col_tema <- if ("topics" %in% names(works_oa)) "topics" else if ("concepts" %in% names(works_oa)) "concepts" else NULL
  if (!is.null(col_tema)) {
    cl <- lapply(seq_len(nrow(works_oa)), function(i) {
      ct <- works_oa[[col_tema]][[i]]
      yr <- works_oa$year_bib[i]
      if (is.null(ct) || !is.data.frame(ct) || nrow(ct) == 0) return(NULL)
      if ("level" %in% names(ct) && "score" %in% names(ct)) {
        ct <- ct[ct$level %in% c(1, 2) & ct$score >= 0.3, , drop = FALSE]
      } else if ("score" %in% names(ct)) {
        ct <- ct[ct$score >= 0.3, , drop = FALSE]
      }
      if (nrow(ct) == 0) return(NULL)
      data.frame(year = as.integer(yr), conceito = as.character(ct$display_name), stringsAsFactors = FALSE)
    })
    dplyr::bind_rows(cl) |>
      dplyr::filter(!is.na(conceito), !is.na(year), year %in% anos_alvo)
  } else {
    data.frame(year = integer(), conceito = character())
  }
}, error = function(e) {
  data.frame(year = integer(), conceito = character())
})

conceitos_df <- conceitos_raw |>
  dplyr::group_by(conceito) |>
  dplyr::summarise(n_artigos = dplyr::n(), .groups = "drop") |>
  dplyr::arrange(dplyr::desc(n_artigos)) |>
  utils::head(25)

top5_conceitos <- utils::head(conceitos_df$conceito, 6)
conceitos_anual <- conceitos_raw |>
  dplyr::filter(conceito %in% top5_conceitos) |>
  dplyr::group_by(year, conceito) |>
  dplyr::summarise(n_artigos = dplyr::n(), .groups = "drop")

cat("\n=== 6. Calculando métricas de impacto, citações, Acesso Aberto e periódicos ===\n")
works_alvo <- works_oa[works_oa$year_bib %in% anos_alvo, , drop = FALSE]
cites_vec <- sort(ifelse(is.na(works_alvo$cited_by_count), 0L, as.integer(works_alvo$cited_by_count)), decreasing = TRUE)
h_index_inct <- sum(cites_vec >= seq_along(cites_vec))
i10_index_inct <- sum(cites_vec >= 10L)

resumo_impacto <- list(
  total_citacoes = sum(cites_vec, na.rm = TRUE),
  media_citacoes = round(mean(cites_vec, na.rm = TRUE), 1),
  mediana_citacoes = stats::median(cites_vec, na.rm = TRUE),
  max_citacoes = if (length(cites_vec) > 0) max(cites_vec, na.rm = TRUE) else 0L,
  h_index_inct = h_index_inct,
  i10_index_inct = i10_index_inct,
  fwci_medio = if ("fwci" %in% names(works_alvo)) round(mean(works_alvo$fwci, na.rm = TRUE), 2) else NA_real_,
  fwci_mediana = if ("fwci" %in% names(works_alvo)) round(stats::median(works_alvo$fwci, na.rm = TRUE), 2) else NA_real_,
  fwci_n_validos = if ("fwci" %in% names(works_alvo)) sum(!is.na(works_alvo$fwci)) else 0L,
  pct_acima_mundial = if ("fwci" %in% names(works_alvo)) round(100 * mean(works_alvo$fwci >= 1, na.rm = TRUE), 1) else NA_real_,
  pct_oa = if ("is_oa" %in% names(works_alvo)) round(100 * mean(works_alvo$is_oa, na.rm = TRUE), 1) else NA_real_,
  n_oa_aberto = if ("is_oa" %in% names(works_alvo)) sum(works_alvo$is_oa, na.rm = TRUE) else 0L
)

citacoes_anuais_df <- tryCatch({
  cby_list <- lapply(seq_len(nrow(works_alvo)), function(i) {
    cby <- works_alvo$counts_by_year[[i]]
    if (is.null(cby) || !is.data.frame(cby) || nrow(cby) == 0) return(NULL)
    data.frame(year = as.integer(cby$year), citacoes = as.integer(cby$cited_by_count), stringsAsFactors = FALSE)
  })
  dplyr::bind_rows(cby_list) |>
    dplyr::filter(year %in% anos_alvo) |>
    dplyr::group_by(year) |>
    dplyr::summarise(citacoes_ano = sum(citacoes, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(year) |>
    dplyr::mutate(citacoes_acumuladas = cumsum(citacoes_ano))
}, error = function(e) {
  data.frame(year = integer(), citacoes_ano = integer(), citacoes_acumuladas = integer())
})

impacto_por_ano_df <- works_alvo |>
  dplyr::group_by(year = year_bib) |>
  dplyr::summarise(
    n_obras = dplyr::n(),
    citacoes_totais = sum(cited_by_count, na.rm = TRUE),
    fwci_medio = round(mean(fwci, na.rm = TRUE), 2),
    fwci_mediana = round(stats::median(fwci, na.rm = TRUE), 2),
    pct_oa = round(100 * mean(is_oa, na.rm = TRUE), 1),
    .groups = "drop"
  ) |>
  dplyr::arrange(year)

oa_labels <- c(
  gold = "Ouro (Gold OA)",
  hybrid = "Híbrido (Hybrid)",
  diamond = "Diamante (Diamond OA)",
  green = "Verde (Repositório)",
  bronze = "Bronze (Leitura gratuita)",
  closed = "Fechado (Acesso restrito)"
)
oa_status_df <- works_alvo |>
  dplyr::filter(!is.na(oa_status) & oa_status != "") |>
  dplyr::count(oa_status, sort = TRUE, name = "n_artigos") |>
  dplyr::mutate(
    status_label = ifelse(oa_status %in% names(oa_labels), unname(oa_labels[oa_status]), oa_status),
    pct = round(100 * n_artigos / sum(n_artigos), 1)
  )

ods_pt <- c(
  "Good health and well-being" = "ODS 3: Saúde e Bem-Estar",
  "Quality education" = "ODS 4: Educação de Qualidade",
  "Clean water and sanitation" = "ODS 6: Água Potável e Saneamento",
  "Affordable and clean energy" = "ODS 7: Energia Limpa e Acessível",
  "Industry, innovation and infrastructure" = "ODS 9: Indústria, Inovação e Infraestrutura",
  "Sustainable cities and communities" = "ODS 11: Cidades e Comunidades Sustentáveis",
  "Responsible consumption and production" = "ODS 12: Consumo e Produção Responsáveis",
  "Climate action" = "ODS 13: Ação Contra a Mudança Global do Clima",
  "Life below water" = "ODS 14: Vida na Água",
  "Life on land" = "ODS 15: Vida Terrestre",
  "Zero hunger" = "ODS 2: Fome Zero e Agricultura Sustentável",
  "No poverty" = "ODS 1: Erradicação da Pobreza"
)
ods_df <- tryCatch({
  if ("sustainable_development_goals" %in% names(works_alvo)) {
    sdg_list <- lapply(seq_len(nrow(works_alvo)), function(i) {
      sdg <- works_alvo$sustainable_development_goals[[i]]
      if (is.null(sdg) || !is.data.frame(sdg) || nrow(sdg) == 0) return(NULL)
      sdg <- sdg[sdg$score >= 0.4, , drop = FALSE]
      if (nrow(sdg) == 0) return(NULL)
      data.frame(ods_en = unique(as.character(sdg$display_name)), stringsAsFactors = FALSE)
    })
    dplyr::bind_rows(sdg_list) |>
      dplyr::count(ods_en, sort = TRUE, name = "n_artigos") |>
      dplyr::mutate(ods = ifelse(ods_en %in% names(ods_pt), unname(ods_pt[ods_en]), ods_en)) |>
      utils::head(10)
  } else {
    data.frame(ods = character(), n_artigos = integer())
  }
}, error = function(e) {
  data.frame(ods = character(), n_artigos = integer())
})

# Top periódicos enriquecidos com métricas do endpoint sources do OpenAlex
fontes_base <- works_alvo |>
  dplyr::filter(!is.na(source_display_name) & source_display_name != "") |>
  dplyr::group_by(source_id, Periodico = source_display_name) |>
  dplyr::summarise(
    Artigos = dplyr::n(),
    Citacoes_INCT = sum(cited_by_count, na.rm = TRUE),
    FWCI_Medio = round(mean(fwci, na.rm = TRUE), 2),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(Artigos), dplyr::desc(Citacoes_INCT)) |>
  utils::head(20)

sources_oa <- enriquecer_sources_openalex(fontes_base$source_id, cache_path = "local_only/cache_openalex_sources.rds")
fontes_df <- fontes_base |>
  dplyr::left_join(
    sources_oa |> dplyr::select(source_id, IF_2yr = mean_citedness_2yr, H_Index_Periodico = h_index, Acesso_Aberto = is_oa),
    by = "source_id"
  ) |>
  dplyr::mutate(IF_2yr = round(IF_2yr, 2)) |>
  dplyr::select(Periodico, Artigos, Citacoes_INCT, FWCI_Medio, IF_2yr, H_Index_Periodico, Acesso_Aberto)

resultado$resumo_impacto <- resumo_impacto
resultado$citacoes_anuais_df <- citacoes_anuais_df
resultado$impacto_por_ano_df <- impacto_por_ano_df
resultado$oa_status_df <- oa_status_df
resultado$ods_df <- ods_df
resultado$conceitos_df <- conceitos_df
resultado$conceitos_anual <- conceitos_anual
resultado$fontes_df <- fontes_df
resultado$atualizado_em <- format(Sys.time(), "%Y-%m-%d %H:%M")

# Remover auth_enr bruto para manter o .rds enxuto para o Quarto
resultado$auth_enr <- NULL

saveRDS(resultado, "scripts/dados_bibliometria.rds")
cat("\nConcluído! Arquivo salvo em scripts/dados_bibliometria.rds\n")
cat("Resumo Geral:\n")
print(resultado$resumo_geral)
cat("\nSérie Anual:\n")
print(resultado$serie_anual)
