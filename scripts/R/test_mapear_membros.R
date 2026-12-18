source("scripts/R/mapear_membros.R")

membros <- mapear_membros_interas()

stopifnot(is.data.frame(membros))
cols_req <- c("nome", "nome_norm", "orcid", "categoria", "instituicao", "grupo", "arquivo")
missing_cols <- setdiff(cols_req, names(membros))
if (length(missing_cols) > 0) {
  stop("Colunas faltantes: ", paste(missing_cols, collapse = ", "))
}
if (nrow(membros) < 30) {
  stop("Esperado >= 30 membros, encontrado: ", nrow(membros))
}
if (any(is.na(membros$nome) | trimws(membros$nome) == "")) {
  stop("Há membros com nome vazio")
}
orcids_validos <- na.omit(membros$orcid)
if (length(orcids_validos) == 0) {
  stop("Nenhum ORCID extraído dos perfis")
}
if (!all(grepl("^\\d{4}-\\d{4}-\\d{4}-\\d{3}[0-9X]$", orcids_validos))) {
  stop("ORCID em formato inválido detectado")
}

cat(sprintf(
  "PASS test_mapear_membros: %d membros mapeados (%d com ORCID, %d com grupo).\n",
  nrow(membros),
  length(orcids_validos),
  sum(!is.na(membros$grupo) & membros$grupo != "")
))
