extrair_campo_bib <- function(bloco, campo) {
  padrao <- paste0("(?im)^\\s*", campo, "\\s*=\\s*\\{")
  m <- regexpr(padrao, bloco, perl = TRUE)
  if (m == -1) return(NA_character_)
  inicio <- m + attr(m, "match.length")
  chars <- strsplit(substr(bloco, inicio, nchar(bloco)), "")[[1]]
  prof <- 1L
  pos <- 0L
  for (i in seq_along(chars)) {
    if (chars[i] == "{") prof <- prof + 1L
    else if (chars[i] == "}") prof <- prof - 1L
    if (prof == 0L) {
      pos <- i - 1L
      break
    }
  }
  if (pos <= 0L) return(NA_character_)
  val <- substr(bloco, inicio, inicio + pos - 1L)
  val <- gsub("\\s+", " ", trimws(val))
  val <- gsub("\\{|\\}", "", val)
  if (nchar(val) == 0) NA_character_ else val
}

normalizar_doi <- function(doi) {
  if (length(doi) == 0) return(character(0))
  d <- as.character(doi)
  d[is.na(d)] <- ""
  d <- tolower(trimws(d))
  d <- sub("^https?://(dx\\.)?doi\\.org/", "", d)
  d[d == ""] <- NA_character_
  d
}

ler_bib_dois <- function(bib_path = "INTERAS_atualizado.bib") {
  txt <- paste(readLines(bib_path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  starts <- gregexpr("(?m)^@[a-zA-Z]+\\{", txt, perl = TRUE)[[1]]
  if (starts[1] == -1) stop("Nenhuma entrada BibTeX encontrada em ", bib_path)

  n <- length(starts)
  regs <- lapply(seq_len(n), function(i) {
    ini <- starts[i]
    fim <- if (i < n) starts[i + 1] - 1L else nchar(txt)
    bloco <- substr(txt, ini, fim)

    key_m <- regmatches(bloco, regexpr("^@[a-zA-Z]+\\{([^,]+),", bloco, perl = TRUE))
    bibtype <- tolower(sub("^@([a-zA-Z]+)\\{.*$", "\\1", key_m))
    bibkey <- sub("^@[a-zA-Z]+\\{([^,]+),$", "\\1", key_m)

    date_val <- extrair_campo_bib(bloco, "date")
    year_val <- extrair_campo_bib(bloco, "year")
    ano_str <- if (!is.na(date_val)) date_val else year_val
    ano <- NA_integer_
    if (!is.na(ano_str)) {
      ym <- regmatches(ano_str, regexpr("\\d{4}", ano_str))
      if (length(ym) == 1) ano <- as.integer(ym)
    }

    doi_raw <- extrair_campo_bib(bloco, "doi")
    journal <- extrair_campo_bib(bloco, "journaltitle")
    if (is.na(journal)) journal <- extrair_campo_bib(bloco, "journal")

    data.frame(
      bibkey = trimws(bibkey),
      bibtype = trimws(bibtype),
      title = extrair_campo_bib(bloco, "title"),
      year = ano,
      doi = normalizar_doi(doi_raw),
      journal = journal,
      abstract = extrair_campo_bib(bloco, "abstract"),
      author_raw = extrair_campo_bib(bloco, "author"),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, regs)
}

enriquecer_openalex <- function(bib_df,
                                cache_path = "local_only/cache_openalex_bibliometria.rds",
                                batch_size = 50L) {
  dois_alvo <- unique(na.omit(bib_df$doi))
  cache_dir <- dirname(cache_path)
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

  cache_raw <- if (file.exists(cache_path)) readRDS(cache_path) else NULL
  if (is.data.frame(cache_raw)) {
    cache_df <- cache_raw
    not_found_dois <- character(0)
  } else if (is.list(cache_raw) && "works_oa" %in% names(cache_raw)) {
    cache_df <- cache_raw$works_oa
    not_found_dois <- if (!is.null(cache_raw$not_found)) cache_raw$not_found else character(0)
  } else {
    cache_df <- NULL
    not_found_dois <- character(0)
  }

  dois_cached <- if (!is.null(cache_df) && nrow(cache_df) > 0 && "doi" %in% names(cache_df)) {
    unique(normalizar_doi(na.omit(cache_df$doi)))
  } else {
    character(0)
  }

  dois_conhecidos <- union(dois_cached, not_found_dois)
  dois_faltantes <- setdiff(dois_alvo, dois_conhecidos)
  cat(sprintf("DOIs no .bib: %d | Em cache: %d | Sem retorno anterior: %d | A buscar: %d\n",
              length(dois_alvo), length(dois_cached), length(not_found_dois), length(dois_faltantes)))

  salvar_cache <- function() {
    saveRDS(list(works_oa = cache_df, not_found = unique(not_found_dois)), cache_path)
  }

  if (length(dois_faltantes) > 0) {
    batches <- split(dois_faltantes, ceiling(seq_along(dois_faltantes) / batch_size))
    for (b_idx in seq_along(batches)) {
      b_dois <- batches[[b_idx]]
      cat(sprintf("  Lote %d/%d (%d DOIs)...\n", b_idx, length(batches), length(b_dois)))
      res <- tryCatch({
        openalexR::oa_fetch(
          entity = "works",
          doi = b_dois,
          verbose = FALSE
        )
      }, error = function(e) {
        warning("Erro no lote ", b_idx, ": ", e$message)
        NULL
      })
      if (!is.null(res) && nrow(res) > 0) {
        res$doi <- normalizar_doi(res$doi)
        # Buscar individualmente obras com lista de autores truncada (>100 autores)
        if ("is_authors_truncated" %in% names(res)) {
          trunc_ids <- res$id[!is.na(res$is_authors_truncated) & res$is_authors_truncated]
          if (length(trunc_ids) > 0) {
            cat(sprintf("    Buscando lista completa de autores para %d obra(s) truncada(s)...\n", length(trunc_ids)))
            for (tid in trunc_ids) {
              full_w <- tryCatch(openalexR::oa_fetch(identifier = tid, verbose = FALSE), error = function(e) NULL)
              if (!is.null(full_w) && nrow(full_w) == 1) {
                full_w$doi <- normalizar_doi(full_w$doi)
                res <- dplyr::bind_rows(res[res$id != tid, , drop = FALSE], full_w)
              }
              Sys.sleep(0.15)
            }
          }
        }
        encontrados <- unique(na.omit(res$doi))
        not_found_dois <- union(not_found_dois, setdiff(b_dois, encontrados))
        cache_df <- if (is.null(cache_df)) {
          res
        } else {
          dplyr::bind_rows(cache_df, res) |>
            dplyr::distinct(id, .keep_all = TRUE)
        }
      } else {
        not_found_dois <- union(not_found_dois, b_dois)
      }
      salvar_cache()
      Sys.sleep(0.2)
    }
  }

  list(works_oa = cache_df, bib_df = bib_df)
}

enriquecer_sources_openalex <- function(source_ids,
                                        cache_path = "local_only/cache_openalex_sources.rds",
                                        batch_size = 50L) {
  sids <- unique(na.omit(as.character(source_ids)))
  sids <- sids[sids != ""]
  if (length(sids) == 0) {
    return(data.frame(
      source_id = character(), display_name = character(),
      mean_citedness_2yr = numeric(), h_index = integer(),
      i10_index = integer(), is_oa = logical(),
      stringsAsFactors = FALSE
    ))
  }

  cache_dir <- dirname(cache_path)
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  cache_df <- if (file.exists(cache_path)) readRDS(cache_path) else NULL

  cached_ids <- if (!is.null(cache_df) && nrow(cache_df) > 0) cache_df$source_id else character(0)
  faltantes <- setdiff(sids, cached_ids)

  if (length(faltantes) > 0) {
    batches <- split(faltantes, ceiling(seq_along(faltantes) / batch_size))
    for (b_idx in seq_along(batches)) {
      b_ids <- batches[[b_idx]]
      cat(sprintf("  Sources OpenAlex lote %d/%d (%d periódicos)...\n", b_idx, length(batches), length(b_ids)))
      res <- tryCatch(
        openalexR::oa_fetch(entity = "sources", identifier = b_ids, verbose = FALSE),
        error = function(e) { warning("Erro ao buscar sources: ", e$message); NULL }
      )
      if (!is.null(res) && nrow(res) > 0) {
        parsed <- lapply(seq_len(nrow(res)), function(i) {
          ss <- res$summary_stats[[i]]
          mc2 <- if (!is.null(ss) && "2yr_mean_citedness" %in% names(ss)) as.numeric(ss[["2yr_mean_citedness"]]) else NA_real_
          hind <- if (!is.null(ss) && "h_index" %in% names(ss)) as.integer(ss[["h_index"]]) else NA_integer_
          i10 <- if (!is.null(ss) && "i10_index" %in% names(ss)) as.integer(ss[["i10_index"]]) else NA_integer_
          data.frame(
            source_id = as.character(res$id[i]),
            display_name = as.character(res$display_name[i]),
            mean_citedness_2yr = mc2,
            h_index = hind,
            i10_index = i10,
            is_oa = isTRUE(res$is_oa[i]),
            stringsAsFactors = FALSE
          )
        })
        novos <- dplyr::bind_rows(parsed)
        cache_df <- if (is.null(cache_df)) {
          novos
        } else {
          dplyr::bind_rows(cache_df, novos) |> dplyr::distinct(source_id, .keep_all = TRUE)
        }
        saveRDS(cache_df, cache_path)
      }
      Sys.sleep(0.15)
    }
  }

  if (is.null(cache_df)) {
    return(data.frame(
      source_id = character(), display_name = character(),
      mean_citedness_2yr = numeric(), h_index = integer(),
      i10_index = integer(), is_oa = logical(),
      stringsAsFactors = FALSE
    ))
  }
  cache_df[cache_df$source_id %in% sids, , drop = FALSE]
}
