# --- Carregar bibliotecas necessárias ---
library(biblio)
library(glue)

# --- Configurações ---
args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1 && file.exists(args[1])) {
  bib_file_path <- args[1]
} else if (file.exists("INTERAS_atualizado.bib")) {
  bib_file_path <- "INTERAS_atualizado.bib"
} else {
  bib_file_path <- "INTERAS_20260415_ate202604.bib"
}
output_dir <- "publicacoes/artigos"

# --- Lógica do Script ---

# 1. Criar diretório de saída
if (!dir.exists(output_dir)) {
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  cat("Diretório '", output_dir, "' criado com sucesso.\n")
}
created_count <- 0
updated_count <- 0
unchanged_count <- 0

# 2. Ler arquivo .bib
cat("Lendo o arquivo de bibliografia:", bib_file_path, "\n")
tryCatch({
  pubs_df <- read_bib(bib_file_path)
}, error = function(e) {
  stop("Erro ao ler o arquivo .bib. Detalhes: ", e$message)
})

names(pubs_df) <- toupper(names(pubs_df))

cat("Arquivo lido com sucesso. Total de", nrow(pubs_df), "publicações encontradas.\n")
cat("Iniciando o processamento...\n\n")

# 3. Iterar sobre cada publicação
for (i in 1:nrow(pubs_df)) {
  
  pub <- pubs_df[i, ]
  filename_key <- pub$BIBTEXKEY
  
  if (is.na(filename_key) || nchar(filename_key) == 0) {
    cat("AVISO: Publicação na linha", i, "sem BIBTEXKEY. Pulando.\n")
    next
  }
  
  output_qmd_path <- file.path(output_dir, paste0(filename_key, ".qmd"))
  
  # --- Função de Limpeza e Conversão de LaTeX para HTML ---
  sanitize_for_yaml <- function(text) {
    if (is.na(text) || nchar(text) == 0) return("")
    
    # Etapa 1: Conversões específicas de LaTeX para HTML
    text <- gsub("\\$\\^\\{(?:\\\\textrm\\{)?(.*?)\\}?\\}\\$", "<sup>\\1</sup>", text, perl = TRUE)
    text <- gsub("\\$\\_\\{(?:\\\\textrm\\{)?(.*?)\\}?\\}\\$", "<sub>\\1</sub>", text, perl = TRUE)
    text <- gsub("\\\\textit\\{(.*?)\\}", "<i>\\1</i>", text, perl = TRUE)
    text <- gsub("\\\\textbf\\{(.*?)\\}", "<b>\\1</b>", text, perl = TRUE)
    
    # Etapa 2: Tratamento de comandos LaTeX e caracteres de escape comuns
    text <- gsub("\\\\textless\\s*\\{?\\}?", "<", text)
    text <- gsub("\\\\textgreater\\s*\\{?\\}?", ">", text)
    text <- gsub("\\\\&", "&", text)
    text <- gsub("\\\\%", "%", text)
    
    # Etapa 3: Limpeza geral de caracteres BibTeX remanescentes
    text <- gsub("\\{|\\}", "", text)      # Remove chaves órfãs (Resolve o problema do {McGrail})
    text <- gsub("\\\\", "", text)         # Remove barras órfãs
    text <- gsub("\"", "'", text)          # Padroniza aspas para não quebrar o YAML
    text <- gsub("\\s+", " ", trimws(text)) # Normaliza espaços e quebras de linha múltiplas
    
    return(text)
  }
  
  # --- Preparação dos Metadados ---
  
  title <- sanitize_for_yaml(pub$TITLE)
  has_abstract <- "ABSTRACT" %in% names(pub) && !is.na(pub$ABSTRACT) && nchar(trimws(pub$ABSTRACT)) > 0
  abstract <- ifelse(has_abstract, sanitize_for_yaml(pub$ABSTRACT), "")
  abstract_yaml <- ifelse(nchar(abstract) > 0, paste0("abstract: >\n  ", abstract, "\n"), "")
  
  # Normaliza autores "Sobrenome, Nome" -> "Nome Sobrenome" para evitar reinversão no BibTeX do Quarto
  raw_author <- ifelse("AUTHOR" %in% names(pub) && !is.na(pub$AUTHOR), pub$AUTHOR, "Autor Desconhecido")
  authors_list <- unlist(strsplit(raw_author, " and "))
  authors_list <- sapply(authors_list, function(a) {
    a_clean <- sanitize_for_yaml(a)
    if (grepl("^[^,]+,\\s*.+$", a_clean)) {
      a_clean <- sub("^([^,]+),\\s*(.+)$", "\\2 \\1", a_clean)
    }
    trimws(a_clean)
  }, USE.NAMES = FALSE)
  authors_yaml <- paste0('  - name: "', authors_list, '"', collapse = "\n")
  
  date_formatted <- NA
  if ("DATE" %in% names(pub) && !is.na(pub$DATE)) {
    date_field <- pub$DATE
    if (grepl("^\\d{4}-\\d{2}-\\d{2}$", date_field)) date_formatted <- date_field
    else if (grepl("^\\d{4}-\\d{2}$", date_field)) date_formatted <- paste0(date_field, "-01")
    else if (grepl("^\\d{4}$", date_field)) date_formatted <- paste0(date_field, "-01-01")
  }
  if (is.na(date_formatted)) {
    date_formatted <- ifelse("YEAR" %in% names(pub) && !is.na(pub$YEAR), paste0(pub$YEAR, "-01-01"), as.character(Sys.Date()))
  }
  
  bibtype_raw <- ifelse("BIBTYPE" %in% names(pub) && !is.na(pub$BIBTYPE), tolower(pub$BIBTYPE), "misc")
  bibtype <- switch(bibtype_raw,
    "article" = "Artigo",
    "inproceedings" = "Anais de Evento",
    "incollection" = "Capítulo de Livro",
    "book" = "Livro",
    "Outros"
  )
  
  iniciohtml <- "{=html}"
  
  # --- Construção Dinâmica do Bloco 'citation' ---
  
  citation_parts <- list()
  
  container_title <- sanitize_for_yaml(ifelse("JOURNALTITLE" %in% names(pub) && !is.na(pub$JOURNALTITLE), pub$JOURNALTITLE, ""))
  if(nchar(container_title) > 0) {
    citation_parts$container <- glue('  container-title: "{container_title}"')
  }
  
  volume <- ifelse("VOLUME" %in% names(pub) && !is.na(pub$VOLUME), sanitize_for_yaml(pub$VOLUME), "")
  if(nchar(volume) > 0) {
    citation_parts$volume <- glue('  volume: "{volume}"')
  }
  
  issue <- ifelse("NUMBER" %in% names(pub) && !is.na(pub$NUMBER), sanitize_for_yaml(pub$NUMBER), "")
  if(nchar(issue) > 0) {
    citation_parts$issue <- glue('  issue: "{issue}"')
  }
  
  doi <- ifelse("DOI" %in% names(pub) && !is.na(pub$DOI), sanitize_for_yaml(pub$DOI), "")
  if(nchar(doi) > 0) {
    citation_parts$doi <- glue('  doi: "{doi}"')
  }
  
  citation_yaml <- ""
  if (length(citation_parts) > 0) {
    citation_content <- paste(unlist(citation_parts), collapse = "\n")
    citation_yaml <- paste0("citation: \n", citation_content)
  }
  
  # --- Template YAML Final ---
  
  qmd_content <- glue::glue('---
title: "{title}"
date: {date_formatted}
author:
{authors_yaml}
{abstract_yaml}categories: [{bibtype}]
{citation_yaml}
---

```{iniciohtml}
<nav aria-label="breadcrumb">
  <ol class="breadcrumb">
    <li class="breadcrumb-item"><a href="../../index.html">Home</a></li>
    <li class="breadcrumb-item"><a href="../index.html">Publicações</a></li>
    <li class="breadcrumb-item active" aria-current="page">{title}</li>
  </ol>
</nav>
```
')
  
  # 4. Escrever o conteúdo no arquivo .qmd apenas se for novo ou alterado (modo incremental)
  new_text <- paste0(paste(qmd_content, collapse = "\n"), "\n")
  if (file.exists(output_qmd_path)) {
    old_text <- paste(readLines(output_qmd_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    old_text <- paste0(old_text, "\n")
    if (identical(old_text, new_text)) {
      unchanged_count <- unchanged_count + 1
      next
    }
    updated_count <- updated_count + 1
  } else {
    created_count <- created_count + 1
  }
  con <- file(output_qmd_path, "w", encoding = "UTF-8")
  writeLines(qmd_content, con, useBytes = TRUE)
  close(con)
}

cat(sprintf("\nProcessamento concluído. Criados: %d | Atualizados: %d | Inalterados: %d\n",
            created_count, updated_count, unchanged_count))

# Remover .qmd órfãos que não existem mais no .bib
valid_keys <- pubs_df$BIBTEXKEY[!is.na(pubs_df$BIBTEXKEY) & nchar(pubs_df$BIBTEXKEY) > 0]
expected_files <- paste0(valid_keys, ".qmd")
existing_files <- list.files(output_dir, pattern = "\\.qmd$", full.names = FALSE)
orphans <- setdiff(existing_files, expected_files)
if (length(orphans) > 0) {
  unlink(file.path(output_dir, orphans))
  cat("Removidos", length(orphans), "arquivos .qmd órfãos.\n")
}
