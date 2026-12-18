source("scripts/R/enriquecer_openalex.R")

# 1. Testar normalizar_doi vetorizada
dois_vec <- c("https://doi.org/10.1000/ABC", "http://dx.doi.org/10.1000/def", NA, "", " 10.1000/XYZ ")
norm_vec <- normalizar_doi(dois_vec)
stopifnot(
  length(norm_vec) == 5L,
  norm_vec[1] == "10.1000/abc",
  norm_vec[2] == "10.1000/def",
  is.na(norm_vec[3]),
  is.na(norm_vec[4]),
  norm_vec[5] == "10.1000/xyz"
)

# 2. Testar ler_bib_dois
bib_df <- ler_bib_dois("INTERAS_atualizado.bib")
stopifnot(is.data.frame(bib_df))
if (nrow(bib_df) < 830) stop("Esperado >= 830 registros no .bib, encontrado: ", nrow(bib_df))
if (sum(!is.na(bib_df$doi) & bib_df$doi != "") < 820) stop("Esperado >= 820 DOIs no .bib")
if (any(is.na(bib_df$year) | bib_df$year < 2020 | bib_df$year > 2030)) {
  stop("Anos inválidos encontrados: ", paste(unique(bib_df$year), collapse = ", "))
}

# 3. Testar reexecução incremental com cache existente em arquivo temporário
tmp_cache <- tempfile(fileext = ".rds")
fake_oa <- data.frame(id = "W1", doi = bib_df$doi[1], publication_year = 2024L, stringsAsFactors = FALSE)
saveRDS(list(works_oa = fake_oa, not_found = c("10.9999/nao-existe")), tmp_cache)
sub_bib <- data.frame(
  bibkey = c("k1", "k2"),
  doi = c(bib_df$doi[1], "10.9999/nao-existe"),
  year = c(2024L, 2024L),
  stringsAsFactors = FALSE
)
res_cache <- enriquecer_openalex(sub_bib, cache_path = tmp_cache)
stopifnot(nrow(res_cache$works_oa) == 1L, res_cache$works_oa$doi[1] == bib_df$doi[1])
unlink(tmp_cache)

cat(sprintf(
  "PASS test_enriquecer_openalex: normalizar_doi vetorizada, %d registros no .bib (%d DOIs) e cache incremental validado.\n",
  nrow(bib_df),
  sum(!is.na(bib_df$doi) & bib_df$doi != "")
))
