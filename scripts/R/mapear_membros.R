normalizar_texto <- function(x) {
  x <- ifelse(is.na(x), "", x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  x <- gsub("\\s+", " ", trimws(x))
  x
}

extrair_frontmatter_yaml <- function(linhas) {
  delim <- which(trimws(linhas) == "---")
  if (length(delim) < 2) return(list(meta = list(), body = linhas))
  yaml_txt <- paste(linhas[(delim[1] + 1):(delim[2] - 1)], collapse = "\n")
  meta <- tryCatch(yaml::yaml.load(yaml_txt), error = function(e) list())
  body <- if (delim[2] < length(linhas)) linhas[(delim[2] + 1):length(linhas)] else character(0)
  list(meta = meta, body = body)
}

extrair_instituicao_body <- function(body) {
  idx <- grep("^###\\s*Institui", body, ignore.case = TRUE)
  if (length(idx) == 0 || idx[1] >= length(body)) return(NA_character_)
  after <- body[(idx[1] + 1):length(body)]
  after <- trimws(after)
  after <- after[after != ""]
  if (length(after) == 0) return(NA_character_)
  linha <- after[1]
  # Remove markdown link [Texto](url) -> Texto
  linha <- sub("^\\[([^\\]]+)\\]\\([^\\)]+\\).*$", "\\1", linha)
  trimws(linha)
}

extrair_orcid_links <- function(meta) {
  links <- meta$about$links
  if (is.null(links) || length(links) == 0) return(NA_character_)
  for (lk in links) {
    txt <- tolower(ifelse(is.null(lk$text), "", as.character(lk$text)))
    href <- ifelse(is.null(lk$href), "", as.character(lk$href))
    if (grepl("orcid", txt) || grepl("orcid\\.org", href)) {
      m <- regmatches(href, regexpr("\\d{4}-\\d{4}-\\d{4}-\\d{3}[0-9X]", href, perl = TRUE))
      if (length(m) == 1 && nchar(m) > 0) return(m)
    }
  }
  NA_character_
}

mapear_membros_interas <- function(pessoas_dir = "pessoas",
                                   grupos_json = "scripts/grupos_membros.json") {
  arqs <- list.files(pessoas_dir, pattern = "\\.qmd$", recursive = TRUE, full.names = TRUE)
  # Manter apenas perfis dentro de subpastas (pessoas/<categoria>/<nome>.qmd)
  rel_arqs <- sub(paste0("^", pessoas_dir, "/"), "", arqs)
  keep <- grepl("/", rel_arqs)
  arqs <- arqs[keep]
  rel_arqs <- rel_arqs[keep]

  grupos_map <- if (file.exists(grupos_json)) {
    jsonlite::fromJSON(grupos_json, simplifyVector = FALSE)
  } else {
    list()
  }

  registros <- lapply(seq_along(arqs), function(i) {
    arq <- arqs[i]
    rel <- rel_arqs[i]
    categoria <- strsplit(rel, "/")[[1]][1]
    linhas <- readLines(arq, encoding = "UTF-8", warn = FALSE)
    parsed <- extrair_frontmatter_yaml(linhas)
    meta <- parsed$meta

    nome <- if (!is.null(meta$title)) trimws(as.character(meta$title)) else tools::file_path_sans_ext(basename(arq))
    orcid <- extrair_orcid_links(meta)
    inst <- extrair_instituicao_body(parsed$body)

    chave_json <- file.path(pessoas_dir, rel)
    grupo_val <- NA_character_
    if (!is.null(grupos_map[[chave_json]]) && length(grupos_map[[chave_json]]) > 0) {
      titulos <- vapply(grupos_map[[chave_json]], function(g) as.character(g$title), character(1))
      grupo_val <- paste(titulos, collapse = "; ")
    }

    data.frame(
      nome = nome,
      nome_norm = normalizar_texto(nome),
      orcid = orcid,
      categoria = categoria,
      instituicao = inst,
      grupo = grupo_val,
      arquivo = chave_json,
      stringsAsFactors = FALSE
    )
  })

  df <- do.call(rbind, registros)
  rownames(df) <- NULL
  df
}
