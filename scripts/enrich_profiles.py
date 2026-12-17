#!/usr/bin/env python3
"""Enriquece os perfis em pessoas/**/*.qmd com:
  1. Link para o grupo de pesquisa em grupos/*.qmd
  2. Indicadores do OpenAlex (Índice h, Índice i10, Citações, Obras) via ORCID
  3. Lista de publicações do pesquisador em publicacoes/artigos/*.qmd

Usa marcadores <!-- INTERAS:AUTO-START --> ... <!-- INTERAS:AUTO-END --> para atualização idempotente.
"""

import argparse
import concurrent.futures
import glob
import json
import os
import re
import time
import unicodedata
import urllib.error
import urllib.request
import yaml


ORCID_RE = re.compile(r"orcid\.org/(\d{4}-\d{4}-\d{4}-\d{3}[\dX])", re.I)
AUTO_START = "<!-- INTERAS:AUTO-START -->"
AUTO_END = "<!-- INTERAS:AUTO-END -->"
STOP_PARTICLES = {"da", "de", "do", "das", "dos", "e", "van", "von", "del", "la"}
NAME_SUFFIXES = {"junior", "filho", "neto", "sobrinho", "ii", "iii", "iv"}


def norm(s: str) -> str:
    s = unicodedata.normalize("NFKD", s or "").encode("ascii", "ignore").decode("ascii")
    return re.sub(r"[^a-z0-9]+", " ", s.lower()).strip()


def extract_yaml_frontmatter(path: str) -> tuple[dict, str]:
    with open(path, encoding="utf-8") as f:
        txt = f.read()
    m = re.match(r"^---\n(.*?)\n---\n(.*)$", txt, re.S)
    if not m:
        return {}, txt
    meta = yaml.safe_load(m.group(1)) or {}
    return meta, txt


def discover_groups(grupos_dir: str, extra_map_path: str | None) -> dict[str, list[tuple[str, str]]]:
    """Mapeia caminho relativo do perfil (ex: pessoas/pesquisador/foo.qmd) -> [(titulo_grupo, url_grupo)]."""
    mapping: dict[str, list[tuple[str, str]]] = {}
    for gpath in sorted(glob.glob(os.path.join(grupos_dir, "*.qmd"))):
        meta, txt = extract_yaml_frontmatter(gpath)
        gtitle = meta.get("title") or os.path.basename(gpath)
        gurl = "/" + gpath.replace(os.sep, "/")
        for link in re.findall(r"/(pessoas/[^)\s]+\.qmd)", txt):
            mapping.setdefault(link, [])
            if (gtitle, gurl) not in mapping[link]:
                mapping[link].append((gtitle, gurl))

    if extra_map_path and os.path.exists(extra_map_path):
        with open(extra_map_path, encoding="utf-8") as f:
            extra = json.load(f)
        for person_rel, groups in extra.items():
            for g in groups:
                item = (g["title"], g["url"])
                mapping.setdefault(person_rel, [])
                if item not in mapping[person_rel]:
                    mapping[person_rel].append(item)
    return mapping


def parse_person_tokens(full_name: str) -> tuple[str, str, list[str]]:
    """Retorna (first_name, last_surname, significant_tokens)."""
    tokens = [t for t in norm(full_name).split() if t not in STOP_PARTICLES]
    if not tokens:
        return "", "", []
    first = tokens[0]
    if len(tokens) >= 3 and tokens[-1] in NAME_SUFFIXES:
        last = tokens[-2]
    else:
        last = tokens[-1]
    return first, last, tokens


def author_matches_person(author_str: str, first: str, last: str, person_tokens: list[str]) -> bool:
    if not first or not last:
        return False
    a_norm = norm(author_str)
    a_tokens = [t for t in a_norm.split() if t not in STOP_PARTICLES]
    if last not in a_tokens:
        return False
    # Correspondência forte: primeiro nome completo e último sobrenome
    if first in a_tokens:
        return True
    # Correspondência por iniciais quando há pelo menos 2 iniciais compatíveis
    initials_person = [t[0] for t in person_tokens[:-1] if t]
    if len(initials_person) >= 2:
        other_tokens = [t for t in a_tokens if t != last]
        if len(other_tokens) >= 2 and other_tokens[0].startswith(initials_person[0]) and other_tokens[1].startswith(initials_person[1]):
            return True
    return False


def load_articles(artigos_dir: str) -> list[dict]:
    articles = []
    for path in sorted(glob.glob(os.path.join(artigos_dir, "*.qmd"))):
        meta, _ = extract_yaml_frontmatter(path)
        if not meta:
            continue
        authors = []
        for a in meta.get("author") or []:
            if isinstance(a, dict) and a.get("name"):
                authors.append(str(a["name"]))
            elif isinstance(a, str):
                authors.append(a)
        cit = meta.get("citation") or {}
        date_str = str(meta.get("date") or "")
        year = date_str[:4] if len(date_str) >= 4 else ""
        articles.append({
            "title": str(meta.get("title") or "Sem título"),
            "date": date_str,
            "year": year,
            "authors": authors,
            "journal": str(cit.get("container-title") or ""),
            "url": "/" + path.replace(os.sep, "/"),
        })
    articles.sort(key=lambda x: (x["date"], x["title"]), reverse=True)
    return articles


def fetch_openalex_author(orcid: str) -> dict | None:
    url = f"https://api.openalex.org/authors/https://orcid.org/{orcid}"
    req = urllib.request.Request(url, headers={"User-Agent": "INTERAS-Enrich/1.0 (mailto:interas@ipen.br)"})
    for attempt in range(3):
        try:
            with urllib.request.urlopen(req, timeout=20) as resp:
                data = json.loads(resp.read().decode("utf-8"))
            stats = data.get("summary_stats") or {}
            return {
                "h_index": stats.get("h_index"),
                "i10_index": stats.get("i10_index"),
                "cited_by_count": data.get("cited_by_count"),
                "works_count": data.get("works_count"),
            }
        except urllib.error.HTTPError as e:
            if e.code == 404:
                return None
            if e.code in (429, 500, 502, 503, 504) and attempt < 2:
                time.sleep(1.5 * (2 ** attempt))
                continue
            return None
        except (urllib.error.URLError, TimeoutError, json.JSONDecodeError):
            if attempt < 2:
                time.sleep(1.5 * (2 ** attempt))
                continue
            return None
    return None


def build_auto_section(groups: list[tuple[str, str]], metrics: dict | None, pubs: list[dict]) -> str:
    parts = []
    if groups:
        parts.append("### Grupo de Pesquisa no INTERAS\n")
        for gtitle, gurl in groups:
            parts.append(f"- [{gtitle}]({gurl})")
        parts.append("")

    if metrics and any(metrics.get(k) is not None for k in ("h_index", "i10_index", "cited_by_count")):
        h = metrics.get("h_index", "—")
        i10 = metrics.get("i10_index", "—")
        cit = metrics.get("cited_by_count", "—")
        works = metrics.get("works_count", "—")
        parts.append("### Indicadores Bibliométricos (OpenAlex)\n")
        parts.append(f"- **Índice h:** {h} | **Índice i10:** {i10} | **Citações:** {cit} | **Obras indexadas:** {works}\n")

    if pubs:
        parts.append(f"### Publicações no INTERAS ({len(pubs)})\n")
        for p in pubs:
            year_lbl = f"**{p['year']}** — " if p["year"] else ""
            journal_lbl = f" (*{p['journal']}*)" if p["journal"] else ""
            parts.append(f"- {year_lbl}[{p['title']}]({p['url']}){journal_lbl}")
        parts.append("")

    if not parts:
        return ""
    return f"\n{AUTO_START}\n" + "\n".join(parts).rstrip() + f"\n{AUTO_END}\n"


def update_profile_file(path: str, auto_block: str) -> bool:
    with open(path, encoding="utf-8") as f:
        original = f.read()

    # Remove bloco anterior se existir
    cleaned = re.sub(
        rf"\n*{re.escape(AUTO_START)}.*?{re.escape(AUTO_END)}\n*",
        "\n",
        original,
        flags=re.S,
    ).rstrip() + "\n"

    new_content = cleaned + auto_block if auto_block else cleaned
    if new_content == original:
        return False
    with open(path, "w", encoding="utf-8") as f:
        f.write(new_content)
    return True


def main():
    parser = argparse.ArgumentParser(description="Enriquece perfis em pessoas/ com grupos, métricas OpenAlex e publicações.")
    parser.add_argument("--pessoas-dir", default="pessoas")
    parser.add_argument("--grupos-dir", default="grupos")
    parser.add_argument("--artigos-dir", default="publicacoes/artigos")
    parser.add_argument("--extra-grupos", default="scripts/grupos_membros.json")
    parser.add_argument("--skip-openalex", action="store_true", help="Não consulta métricas na API do OpenAlex")
    args = parser.parse_args()

    group_map = discover_groups(args.grupos_dir, args.extra_grupos)
    articles = load_articles(args.artigos_dir)
    print(f"Artigos carregados: {len(articles)} | Membros vinculados a grupos: {len(group_map)}")

    profile_paths = [
        p for p in sorted(glob.glob(os.path.join(args.pessoas_dir, "**", "*.qmd"), recursive=True))
        if os.path.basename(p) != "coord-equipe.qmd"
    ]

    # Coletar ORCIDs para consulta paralela ao OpenAlex
    orcids_by_path = {}
    for p in profile_paths:
        with open(p, encoding="utf-8") as f:
            txt = f.read()
        m = ORCID_RE.search(txt)
        if m:
            orcids_by_path[p] = m.group(1).upper()

    metrics_by_path = {}
    if not args.skip_openalex and orcids_by_path:
        print(f"Consultando OpenAlex para {len(orcids_by_path)} ORCIDs...")
        with concurrent.futures.ThreadPoolExecutor(max_workers=6) as ex:
            future_map = {ex.submit(fetch_openalex_author, orcid): p for p, orcid in orcids_by_path.items()}
            for fut in concurrent.futures.as_completed(future_map):
                p = future_map[fut]
                metrics_by_path[p] = fut.result()

    updated = 0
    with_pubs = 0
    with_metrics = 0
    with_groups = 0

    for p in profile_paths:
        meta, _ = extract_yaml_frontmatter(p)
        name = str(meta.get("title") or "")
        first, last, tokens = parse_person_tokens(name)
        matched_pubs = [
            a for a in articles
            if any(author_matches_person(au, first, last, tokens) for au in a["authors"])
        ]
        rel_p = p.replace(os.sep, "/")
        groups = group_map.get(rel_p, [])
        metrics = metrics_by_path.get(p)

        if matched_pubs:
            with_pubs += 1
        if metrics and metrics.get("h_index") is not None:
            with_metrics += 1
        if groups:
            with_groups += 1

        block = build_auto_section(groups, metrics, matched_pubs)
        if update_profile_file(p, block):
            updated += 1

    print(
        f"Perfis processados: {len(profile_paths)} | Atualizados: {updated} | "
        f"Com métricas OpenAlex: {with_metrics} | Com publicações: {with_pubs} | Com grupo: {with_groups}"
    )


if __name__ == "__main__":
    main()
