required_pkgs <- c(
  "openalexR", "bibliometrix", "igraph", "visNetwork",
  "plotly", "yaml", "dplyr", "tidyr", "stringr", "DT", "jsonlite"
)

missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  cat("Instalando pacotes faltantes:", paste(missing_pkgs, collapse = ", "), "\n")
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}

loaded <- vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)
print(loaded)
if (!all(loaded)) {
  stop("Pacotes faltantes após instalação: ", paste(names(loaded)[!loaded], collapse = ", "))
}
cat("Todos os pacotes R necessários estão instalados.\n")
