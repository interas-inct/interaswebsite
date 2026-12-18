source("scripts/R/mapear_membros.R")
source("scripts/R/calcular_redes.R")

# Conjunto sintético mínimo para testar cálculo de métricas e caso de 0 arestas em 2022
members_test <- data.frame(
  nome = c("Ana Silva", "Bruno Costa", "Carla Souza", "Diego Lima"),
  nome_norm = c("ana silva", "bruno costa", "carla souza", "diego lima"),
  orcid = c("0000-0001-0000-0001", "0000-0001-0000-0002", "0000-0001-0000-0003", "0000-0001-0000-0004"),
  categoria = c("pesquisador", "pesquisador", "lider-de-laboratorio-associado", "bolsista"),
  instituicao = c("IPEN", "USP", "UFABC", "IPEN"),
  grupo = c(NA, NA, NA, NA),
  arquivo = c("a.qmd", "b.qmd", "c.qmd", "d.qmd"),
  stringsAsFactors = FALSE
)

auth_test <- data.frame(
  work_id = c("W1", "W2", "W2", "W3", "W3", "W3"),
  year = c(2022L, 2023L, 2023L, 2023L, 2023L, 2023L),
  author_id = c("A1", "A1", "A2", "A2", "A3", "A4"),
  author_name = c("Ana Silva", "Ana Silva", "Bruno Costa", "Bruno Costa", "Carla Souza", "Diego Lima"),
  orcid = c("0000-0001-0000-0001", "0000-0001-0000-0001", "0000-0001-0000-0002", "0000-0001-0000-0002", "0000-0001-0000-0003", "0000-0001-0000-0004"),
  inst_name = c("IPEN", "IPEN", "USP", "USP", "UFABC", "IPEN"),
  country_code = c("BR", "BR", "BR", "BR", "BR", "US"),
  stringsAsFactors = FALSE
)

bib_test <- data.frame(
  bibkey = c("k1", "k2", "k3", "k4"),
  title = c("T1", "T2", "T3", "T4 sem DOI"),
  year = c(2022L, 2023L, 2023L, 2023L),
  doi = c("10.1/1", "10.1/2", "10.1/3", NA_character_),
  journal = c("J1", "J2", "J3", "J4"),
  abstract = c(NA, NA, NA, NA),
  author_raw = c("Ana Silva", "Ana Silva and Bruno Costa", "Bruno Costa and Carla Souza", "Diego Lima"),
  stringsAsFactors = FALSE
)

res <- calcular_metricas_e_redes(auth_test, bib_test, members_test, anos_alvo = c(2022L, 2023L))

stopifnot(nrow(res$serie_anual) == 2)
# 2022 tem 1 artigo com 1 autor (0 arestas) -> não deve quebrar
r2022 <- res$serie_anual[res$serie_anual$year == 2022L, ]
stopifnot(r2022$n_artigos == 1L, r2022$n_arestas == 0L, r2022$densidade == 0)

# 2023 tem W2 (IPEN+USP) e W3 (USP+UFABC+IPEN + US) -> 2 intra-INCT, 1 internacional
r2023 <- res$serie_anual[res$serie_anual$year == 2023L, ]
stopifnot(r2023$n_artigos == 3L, r2023$n_intra_inct == 2L, r2023$n_internacional == 1L)
stopifnot(r2023$n_arestas >= 3L, r2023$maior_componente == 4L)

cat("PASS test_calcular_redes: todas as asserções passaram (incluindo ano esparso sem arestas).\n")
