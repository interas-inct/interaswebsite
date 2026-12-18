normalizar_ict_interas <- function(inst) {
  if (is.na(inst) || trimws(inst) == "") return("Outra ICT")
  s <- tolower(iconv(inst, from = "UTF-8", to = "ASCII//TRANSLIT"))
  if (grepl("\\bipen\\b|energeticas e nucleares", s)) return("IPEN")
  if (grepl("\\bufabc\\b|federal do abc", s)) return("UFABC")
  if (grepl("\\bufrj\\b|universidade federal do rio de janeiro", s)) return("UFRJ")
  if (grepl("\\bufs\\b|federal de sergipe", s)) return("UFS")
  if (grepl("\\bufu\\b|federal de uberlandia", s)) return("UFU")
  if (grepl("\\bunifesp\\b|federal de sao paulo", s)) return("UNIFESP")
  if (grepl("\\bicesp\\b|cancer do estado", s)) return("ICESP")
  if (grepl("\\bcrcn\\b|centro regional de ciencias nucleares", s)) return("CRCN-NE")
  if (grepl("\\busp\\b|universidade de sao paulo|\\bfousp\\b|\\bffclrp\\b", s)) return("USP")
  "Outra ICT"
}

extrair_autorias_oa <- function(works_oa, bib_df) {
  if (is.null(works_oa) || nrow(works_oa) == 0) {
    return(data.frame(
      work_id = character(), doi = character(), year = integer(),
      author_id = character(), author_name = character(), orcid = character(),
      inst_name = character(), country_code = character(),
      stringsAsFactors = FALSE
    ))
  }

  # Mapa auxiliar de ano a partir do bib_df por DOI
  doi_year_map <- stats::setNames(bib_df$year, bib_df$doi)

  linhas <- lapply(seq_len(nrow(works_oa)), function(i) {
    w <- works_oa[i, ]
    wid <- as.character(w$id)
    wdoi <- if ("doi" %in% names(w)) normalizar_doi(as.character(w$doi)) else NA_character_
    yr <- if (!is.na(wdoi) && wdoi %in% names(doi_year_map) && !is.na(doi_year_map[[wdoi]])) {
      as.integer(doi_year_map[[wdoi]])
    } else if ("publication_year" %in% names(w) && !is.na(w$publication_year)) {
      as.integer(w$publication_year)
    } else {
      NA_integer_
    }

    au_tbl <- NULL
    if ("authorships" %in% names(w)) au_tbl <- w$authorships[[1]]
    else if ("author" %in% names(w)) au_tbl <- w$author[[1]]

    if (is.null(au_tbl) || !is.data.frame(au_tbl) || nrow(au_tbl) == 0) return(NULL)

    au_id <- if ("au_id" %in% names(au_tbl)) as.character(au_tbl$au_id) else if ("id" %in% names(au_tbl)) as.character(au_tbl$id) else rep(NA_character_, nrow(au_tbl))
    au_name <- if ("au_display_name" %in% names(au_tbl)) as.character(au_tbl$au_display_name) else if ("display_name" %in% names(au_tbl)) as.character(au_tbl$display_name) else rep(NA_character_, nrow(au_tbl))
    au_orcid_raw <- if ("au_orcid" %in% names(au_tbl)) as.character(au_tbl$au_orcid) else if ("orcid" %in% names(au_tbl)) as.character(au_tbl$orcid) else rep(NA_character_, nrow(au_tbl))
    au_orcid <- sub("^https?://orcid\\.org/", "", au_orcid_raw)
    au_orcid[au_orcid == "" | is.na(au_orcid)] <- NA_character_

    if ("affiliations" %in% names(au_tbl)) {
      rows_au <- lapply(seq_len(nrow(au_tbl)), function(j) {
        af <- au_tbl$affiliations[[j]]
        if (is.data.frame(af) && nrow(af) > 0) {
          inst_v <- if ("display_name" %in% names(af)) as.character(af$display_name) else rep(NA_character_, nrow(af))
          ctry_v <- if ("country_code" %in% names(af)) as.character(af$country_code) else rep(NA_character_, nrow(af))
        } else {
          inst_v <- NA_character_
          ctry_v <- NA_character_
        }
        k <- length(inst_v)
        data.frame(
          work_id = rep(wid, k),
          doi = rep(wdoi, k),
          year = rep(yr, k),
          author_id = rep(au_id[j], k),
          author_name = rep(au_name[j], k),
          orcid = rep(au_orcid[j], k),
          inst_name = inst_v,
          country_code = ctry_v,
          stringsAsFactors = FALSE
        )
      })
      return(dplyr::bind_rows(rows_au))
    }

    inst_name <- if ("institution_display_name" %in% names(au_tbl)) as.character(au_tbl$institution_display_name) else rep(NA_character_, nrow(au_tbl))
    country_code <- if ("institution_country_code" %in% names(au_tbl)) as.character(au_tbl$institution_country_code) else rep(NA_character_, nrow(au_tbl))

    data.frame(
      work_id = rep(wid, nrow(au_tbl)),
      doi = rep(wdoi, nrow(au_tbl)),
      year = rep(yr, nrow(au_tbl)),
      author_id = au_id,
      author_name = au_name,
      orcid = au_orcid,
      inst_name = inst_name,
      country_code = country_code,
      stringsAsFactors = FALSE
    )
  })

  res <- dplyr::bind_rows(linhas)
  res
}

casar_membros_interas <- function(auth_df, members_df) {
  members_df$ict <- vapply(members_df$instituicao, normalizar_ict_interas, character(1))

  auth_df$author_norm <- normalizar_texto(auth_df$author_name)
  auth_df$membro_idx <- NA_integer_

  # 1. Match exato por ORCID
  orcid_map <- stats::setNames(seq_len(nrow(members_df)), members_df$orcid)
  orcid_map <- orcid_map[!is.na(names(orcid_map))]
  has_orcid <- !is.na(auth_df$orcid) & auth_df$orcid %in% names(orcid_map)
  auth_df$membro_idx[has_orcid] <- unname(orcid_map[auth_df$orcid[has_orcid]])

  # 2. Match exato por nome normalizado
  sem_match <- which(is.na(auth_df$membro_idx) & (is.na(auth_df$country_code) | auth_df$country_code == "BR"))
  if (length(sem_match) > 0) {
    nome_map <- stats::setNames(seq_len(nrow(members_df)), members_df$nome_norm)
    hit <- auth_df$author_norm[sem_match] %in% names(nome_map)
    auth_df$membro_idx[sem_match[hit]] <- unname(nome_map[auth_df$author_norm[sem_match[hit]]])
  }

  # 3. Match por primeiro + último sobrenome quando único em members_df
  first_last <- function(s) {
    toks <- strsplit(s, " ")[[1]]
    toks <- toks[nchar(toks) > 1]
    if (length(toks) < 2) return(NA_character_)
    paste(toks[1], toks[length(toks)])
  }
  m_fl <- vapply(members_df$nome_norm, first_last, character(1))
  fl_counts <- table(m_fl)
  unicos_fl <- names(fl_counts[fl_counts == 1])
  fl_map <- stats::setNames(match(unicos_fl, m_fl), unicos_fl)

  sem_match <- which(is.na(auth_df$membro_idx) & (is.na(auth_df$country_code) | auth_df$country_code == "BR"))
  if (length(sem_match) > 0) {
    a_fl <- vapply(auth_df$author_norm[sem_match], first_last, character(1))
    hit <- !is.na(a_fl) & a_fl %in% names(fl_map)
    auth_df$membro_idx[sem_match[hit]] <- unname(fl_map[a_fl[hit]])
  }

  auth_df$is_interas <- !is.na(auth_df$membro_idx)
  auth_df$interas_nome <- ifelse(auth_df$is_interas, members_df$nome[auth_df$membro_idx], auth_df$author_name)
  auth_df$interas_ict <- ifelse(auth_df$is_interas, members_df$ict[auth_df$membro_idx], NA_character_)
  auth_df$interas_categoria <- ifelse(auth_df$is_interas, members_df$categoria[auth_df$membro_idx], NA_character_)
  auth_df$interas_grupo <- ifelse(auth_df$is_interas, members_df$grupo[auth_df$membro_idx], NA_character_)
  auth_df
}

construir_rede_periodo <- function(auth_interas, anos_filtro = NULL) {
  sub_df <- if (is.null(anos_filtro)) {
    auth_interas
  } else {
    auth_interas[auth_interas$year %in% anos_filtro, , drop = FALSE]
  }

  sub_df <- sub_df[sub_df$is_interas, , drop = FALSE]
  sub_df <- sub_df[!duplicated(sub_df[, c("work_id", "interas_nome")]), , drop = FALSE]

  if (nrow(sub_df) == 0) {
    return(list(
      nodes = data.frame(id = character(), label = character(), group = character(), value = numeric(), degree = integer(), betweenness = numeric(), n_artigos = integer(), title = character()),
      edges = data.frame(from = character(), to = character(), weight = integer(), width = numeric(), title = character()),
      metricas = list(n_nos = 0L, n_arestas = 0L, densidade = 0, n_componentes = 0L, maior_componente = 0L),
      hubs_df = data.frame(Pesquisador = character(), ICT = character(), Artigos = integer(), Conexoes = integer(), Intermediacao = numeric())
    ))
  }

  art_counts <- sub_df |>
    dplyr::group_by(interas_nome, interas_ict, interas_categoria) |>
    dplyr::summarise(n_artigos = dplyr::n_distinct(work_id), .groups = "drop")

  # Pares de coautoria por artigo
  por_artigo <- split(sub_df$interas_nome, sub_df$work_id)
  pares_list <- lapply(por_artigo, function(auts) {
    auts <- sort(unique(auts))
    if (length(auts) < 2) return(NULL)
    comb <- utils::combn(auts, 2)
    data.frame(from = comb[1, ], to = comb[2, ], stringsAsFactors = FALSE)
  })
  pares_raw <- dplyr::bind_rows(pares_list)

  if (is.null(pares_raw) || nrow(pares_raw) == 0) {
    nodes_df <- data.frame(
      id = art_counts$interas_nome,
      label = art_counts$interas_nome,
      group = art_counts$interas_ict,
      value = art_counts$n_artigos,
      degree = 0L,
      betweenness = 0,
      n_artigos = art_counts$n_artigos,
      title = paste0("<b>", art_counts$interas_nome, "</b><br>ICT: ", art_counts$interas_ict, "<br>Artigos: ", art_counts$n_artigos, "<br>Conexões: 0"),
      stringsAsFactors = FALSE
    )
    return(list(
      nodes = nodes_df,
      edges = data.frame(from = character(), to = character(), weight = integer(), width = numeric(), title = character()),
      metricas = list(n_nos = nrow(nodes_df), n_arestas = 0L, densidade = 0, n_componentes = nrow(nodes_df), maior_componente = 1L),
      hubs_df = data.frame(Pesquisador = nodes_df$id, ICT = nodes_df$group, Artigos = nodes_df$n_artigos, Conexoes = 0L, Intermediacao = 0)
    ))
  }

  edges_df <- pares_raw |>
    dplyr::group_by(from, to) |>
    dplyr::summarise(weight = dplyr::n(), .groups = "drop")

  g <- igraph::graph_from_data_frame(d = edges_df, directed = FALSE, vertices = art_counts$interas_nome)
  deg <- igraph::degree(g)
  bet <- igraph::betweenness(g, normalized = TRUE, weights = NA)
  bet[is.nan(bet)] <- 0
  comp <- igraph::components(g)

  nodes_df <- art_counts |>
    dplyr::mutate(
      id = interas_nome,
      label = interas_nome,
      group = interas_ict,
      degree = as.integer(deg[interas_nome]),
      betweenness = round(as.numeric(bet[interas_nome]), 4),
      value = pmax(1, degree) + 2,
      title = paste0(
        "<b>", interas_nome, "</b><br>",
        "ICT: ", interas_ict, "<br>",
        "Artigos no período: ", n_artigos, "<br>",
        "Coautores INTERAS (grau): ", degree, "<br>",
        "Intermediação (ponte): ", round(as.numeric(bet[interas_nome]), 3)
      )
    ) |>
    dplyr::select(id, label, group, value, degree, betweenness, n_artigos, title)

  edges_vis <- edges_df |>
    dplyr::mutate(
      width = pmin(8, 1 + log1p(weight) * 1.5),
      title = paste0(from, " ↔ ", to, "<br>Artigos em coautoria: ", weight)
    )

  hubs_df <- nodes_df |>
    dplyr::arrange(dplyr::desc(degree), dplyr::desc(betweenness)) |>
    dplyr::transmute(
      Pesquisador = id,
      ICT = group,
      Artigos = n_artigos,
      Conexoes = degree,
      Intermediacao = betweenness
    )

  list(
    nodes = nodes_df,
    edges = edges_vis,
    metricas = list(
      n_nos = igraph::vcount(g),
      n_arestas = igraph::ecount(g),
      densidade = round(igraph::edge_density(g), 4),
      n_componentes = comp$no,
      maior_componente = max(comp$csize)
    ),
    hubs_df = hubs_df
  )
}

calcular_metricas_e_redes <- function(auth_df, bib_df, members_df, anos_alvo = NULL) {
  if (is.null(anos_alvo)) {
    anos_alvo <- sort(unique(na.omit(bib_df$year[bib_df$year >= 2022L])))
  }
  auth_enr <- casar_membros_interas(auth_df, members_df)

  # Resumo por artigo (apenas dos presentes no OpenAlex)
  art_oa_summary <- auth_enr |>
    dplyr::group_by(work_id, year) |>
    dplyr::summarise(
      n_interas = dplyr::n_distinct(interas_nome[is_interas]),
      n_icts_interas = dplyr::n_distinct(interas_ict[is_interas]),
      is_intra_inct = n_icts_interas >= 2,
      has_br = any(country_code == "BR", na.rm = TRUE),
      has_ext = any(!is.na(country_code) & country_code != "BR"),
      is_internacional = has_br & has_ext,
      .groups = "drop"
    )

  # Série anual combinando contagem total do .bib + métricas de rede
  serie_list <- lapply(anos_alvo, function(yr) {
    n_bib <- sum(bib_df$year == yr, na.rm = TRUE)
    oa_yr <- art_oa_summary[art_oa_summary$year == yr, , drop = FALSE]
    n_oa <- nrow(oa_yr)
    n_intra <- sum(oa_yr$is_intra_inct, na.rm = TRUE)
    n_intl <- sum(oa_yr$is_internacional, na.rm = TRUE)
    rede_yr <- construir_rede_periodo(auth_enr, anos_filtro = yr)

    data.frame(
      year = yr,
      n_artigos = n_bib,
      n_oa = n_oa,
      n_intra_inct = n_intra,
      pct_intra_inct = if (n_oa > 0) round(100 * n_intra / n_oa, 1) else 0,
      n_internacional = n_intl,
      pct_internacional = if (n_oa > 0) round(100 * n_intl / n_oa, 1) else 0,
      n_nos = rede_yr$metricas$n_nos,
      n_arestas = rede_yr$metricas$n_arestas,
      densidade = rede_yr$metricas$densidade,
      n_componentes = rede_yr$metricas$n_componentes,
      maior_componente = rede_yr$metricas$maior_componente,
      stringsAsFactors = FALSE
    )
  })
  serie_anual <- dplyr::bind_rows(serie_list)

  redes_por_periodo <- list()
  redes_por_periodo[["acumulada"]] <- construir_rede_periodo(auth_enr, anos_filtro = anos_alvo)
  for (yr in anos_alvo) {
    redes_por_periodo[[as.character(yr)]] <- construir_rede_periodo(auth_enr, anos_filtro = yr)
  }

  # Top instituições parceiras e países (OpenAlex)
  inst_df <- auth_enr |>
    dplyr::filter(!is.na(inst_name) & inst_name != "") |>
    dplyr::group_by(inst_name, country_code) |>
    dplyr::summarise(n_artigos = dplyr::n_distinct(work_id), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(n_artigos))

  paises_df <- auth_enr |>
    dplyr::filter(!is.na(country_code) & country_code != "") |>
    dplyr::group_by(country_code) |>
    dplyr::summarise(n_artigos = dplyr::n_distinct(work_id), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(n_artigos))

  bib_alvo <- bib_df[bib_df$year %in% anos_alvo, , drop = FALSE]
  art_oa_alvo <- art_oa_summary[art_oa_summary$year %in% anos_alvo, , drop = FALSE]
  n_artigos_bib <- if ("bibtype" %in% names(bib_alvo)) sum(bib_alvo$bibtype == "article", na.rm = TRUE) else nrow(bib_alvo)
  n_outros_bib <- nrow(bib_alvo) - n_artigos_bib
  periodo_label <- if (length(anos_alvo) > 0) paste0(min(anos_alvo), "–", max(anos_alvo)) else ""

  resumo_geral <- list(
    periodo_label = periodo_label,
    total_artigos_bib = nrow(bib_alvo),
    n_artigos_bib = n_artigos_bib,
    n_outros_bib = n_outros_bib,
    total_artigos_oa = dplyr::n_distinct(art_oa_alvo$work_id),
    membros_interas_conectados = nrow(redes_por_periodo[["acumulada"]]$nodes),
    total_membros_cadastrados = nrow(members_df),
    n_intra_inct_total = sum(art_oa_alvo$is_intra_inct, na.rm = TRUE),
    pct_intra_inct_total = if (nrow(art_oa_alvo) > 0) round(100 * mean(art_oa_alvo$is_intra_inct, na.rm = TRUE), 1) else 0,
    n_internacional_total = sum(art_oa_alvo$is_internacional, na.rm = TRUE),
    pct_internacional_total = if (nrow(art_oa_alvo) > 0) round(100 * mean(art_oa_alvo$is_internacional, na.rm = TRUE), 1) else 0,
    total_paises_parceiros = sum(paises_df$country_code != "BR", na.rm = TRUE),
    total_instituicoes = nrow(inst_df)
  )

  list(
    resumo_geral = resumo_geral,
    serie_anual = serie_anual,
    redes_por_periodo = redes_por_periodo,
    instituicoes_df = inst_df,
    paises_df = paises_df,
    auth_enr = auth_enr
  )
}
