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
works_oa <- oa_res$works_oa
cat(sprintf("Obras recuperadas no OpenAlex: %d\n", nrow(works_oa)))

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
      yr <- works_oa$publication_year[i]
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

fontes_df <- tryCatch({
  if (!has_bibliometrix) stop("bibliometrix não instalado (requer libpoppler-cpp-dev)")
  M_bib <- bibliometrix::oa2bibliometrix(works_oa)
  res_bib <- bibliometrix::biblioAnalysis(M_bib)
  sr <- as.data.frame(res_bib$Sources[1:min(15, length(res_bib$Sources))])
  names(sr) <- c("Periodico", "Artigos")
  sr$Periodico <- as.character(sr$Periodico)
  sr$Artigos <- as.integer(sr$Artigos)
  sr
}, error = function(e) {
  warning("Fallback em fontes_df (oa2bibliometrix): ", e$message)
  bib_df |>
    dplyr::filter(!is.na(journal) & journal != "") |>
    dplyr::count(journal, sort = TRUE, name = "Artigos") |>
    dplyr::rename(Periodico = journal) |>
    utils::head(15)
})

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
