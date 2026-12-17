#!/usr/bin/env python3
"""Sincroniza artigos do OpenAlex a partir dos ORCIDs cadastrados em pessoas/**/*.qmd.

Gera:
  1. Um arquivo .bib apenas com os artigos inéditos (para importação no Zotero).
  2. Um arquivo .bib mestre consolidado (base existente + artigos inéditos).
"""

import argparse
import datetime
import glob
import json
import os
import re
import sys
import time
import unicodedata
import urllib.error
import urllib.parse
import urllib.request


ORCID_RE = re.compile(r"orcid\.org/(\d{4}-\d{4}-\d{4}-\d{3}[\dX])", re.I)


def norm_text(s: str) -> str:
    s = unicodedata.normalize("NFKD", s or "").encode("ascii", "ignore").decode("ascii")
    s = re.sub(r"[^a-z0-9]+", " ", s.lower())
    return s.strip()


def norm_doi(doi: str) -> str:
    if not doi:
        return ""
    doi = doi.strip().lower()
    doi = re.sub(r"^https?://(dx\.)?doi\.org/", "", doi)
    return doi.strip()


def discover_orcids(pessoas_dir: str) -> list[tuple[str, str]]:
    """Extrai (nome, orcid) dos arquivos .qmd em pessoas/."""
    found = {}
    for path in sorted(glob.glob(os.path.join(pessoas_dir, "**", "*.qmd"), recursive=True)):
        if os.path.basename(path) == "coord-equipe.qmd":
            continue
        with open(path, encoding="utf-8") as f:
            txt = f.read()
        m_orcid = ORCID_RE.search(txt)
        if not m_orcid:
            continue
        orcid = m_orcid.group(1).upper()
        m_title = re.search(r'^title:\s*["\']?(.*?)["\']?\s*$', txt, re.M)
        name = m_title.group(1).strip().strip('"').strip("'") if m_title else path
        found[orcid] = name
    return [(name, orcid) for orcid, name in sorted(found.items(), key=lambda x: x[1])]


def load_exclude_dois(path: str) -> set[str]:
    if not path or not os.path.exists(path):
        return set()
    excluded = set()
    with open(path, encoding="utf-8") as f:
        for line in f:
            line = line.split("#", 1)[0].strip()
            if line:
                excluded.add(norm_doi(line))
    return excluded


def extract_bib_titles(raw: str) -> set[str]:
    """Extrai títulos de entradas BibTeX respeitando chaves aninhadas."""
    titles = set()
    for m in re.finditer(r"\btitle\s*=\s*([\{\"])", raw, re.I):
        opener = m.group(1)
        pos = m.end()
        if opener == '"':
            end = raw.find('"', pos)
            if end != -1:
                titles.add(norm_text(raw[pos:end]))
        else:
            depth = 1
            i = pos
            while i < len(raw) and depth > 0:
                if raw[i] == "{" and (i == 0 or raw[i - 1] != "\\"):
                    depth += 1
                elif raw[i] == "}" and (i == 0 or raw[i - 1] != "\\"):
                    depth -= 1
                i += 1
            if depth == 0:
                titles.add(norm_text(raw[pos : i - 1]))
    return titles


def parse_existing_bib(bib_path: str) -> tuple[set[str], set[str], set[str], str]:
    """Extrai DOIs, títulos normalizados, chaves BibTeX e conteúdo bruto de um .bib."""
    if not bib_path or not os.path.exists(bib_path):
        return set(), set(), set(), ""

    with open(bib_path, encoding="utf-8", errors="replace") as f:
        raw = f.read()

    keys = set(re.findall(r"@\w+\s*\{\s*([^,\s]+)\s*,", raw))
    dois = {norm_doi(d) for d in re.findall(r"\bdoi\s*=\s*[\{\"]([^\}\"]+)[\}\"]", raw, re.I)}
    titles = extract_bib_titles(raw)
    return dois, titles, keys, raw


def reconstruct_abstract(inv_idx: dict | None) -> str:
    if not inv_idx:
        return ""
    words = []
    for token, positions in inv_idx.items():
        for pos in positions:
            words.append((pos, token))
    words.sort(key=lambda x: x[0])
    return " ".join(w for _, w in words)


def escape_bibtex(text: str) -> str:
    if not text:
        return ""
    text = re.sub(r"\s+", " ", text).strip()
    text = text.replace("\\", "\\textbackslash{}")
    text = text.replace("{", "\\{").replace("}", "\\}")
    for ch in ("%", "&", "#", "_", "$"):
        text = text.replace(ch, f"\\{ch}")
    text = text.replace("~", "\\textasciitilde{}").replace("^", "\\textasciicircum{}")
    return text


NAME_SUFFIXES = {"junior", "júnior", "filho", "neto", "sobrinho", "ii", "iii", "iv"}


def split_surname(display_name: str) -> tuple[str, str]:
    parts = display_name.strip().split()
    if len(parts) <= 1:
        return display_name.strip(), ""
    if len(parts) >= 3 and parts[-1].lower().strip(".") in NAME_SUFFIXES:
        surname = f"{parts[-2]} {parts[-1]}"
        given = " ".join(parts[:-2])
        return surname, given
    return parts[-1], " ".join(parts[:-1])


def format_author_bibtex(display_name: str) -> str:
    surname, given = split_surname(display_name)
    return f"{surname}, {given}" if given else surname


def make_bib_key(work: dict, used_keys: set[str]) -> str:
    authorships = work.get("authorships") or []
    first_author = "unknown"
    if authorships:
        dn = (authorships[0].get("author") or {}).get("display_name") or "unknown"
        surname, _ = split_surname(dn)
        first_author = norm_text(surname).replace(" ", "_") or "unknown"
    year = str(work.get("publication_year") or "0000")
    title_words = [w for w in norm_text(work.get("title") or "").split() if len(w) > 3]
    slug = title_words[0] if title_words else "work"
    base = f"{first_author}_{slug}_{year}"
    key = base
    idx = 0
    while key in used_keys:
        suffix = chr(ord("a") + idx) if idx < 26 else str(idx - 25)
        key = f"{base}_{suffix}"
        idx += 1
    used_keys.add(key)
    return key


def fetch_openalex_works(orcids: list[str], since: str, types: str, email: str | None, api_key: str | None = None) -> list[dict]:
    works_by_id = {}
    batch_size = 20
    for i in range(0, len(orcids), batch_size):
        batch = orcids[i : i + batch_size]
        orcid_filter = "|".join(f"https://orcid.org/{o}" for o in batch)
        filter_str = f"author.orcid:{orcid_filter},from_publication_date:{since},type:{types}"
        page = 1
        while True:
            params = {
                "filter": filter_str,
                "per-page": "200",
                "page": str(page),
            }
            if email:
                params["mailto"] = email
            if api_key:
                params["api_key"] = api_key
            url = "https://api.openalex.org/works?" + urllib.parse.urlencode(params)
            req = urllib.request.Request(
                url,
                headers={"User-Agent": f"INTERAS-Sync/1.0 ({email or 'mailto:interas@ipen.br'})"},
            )
            data = None
            for attempt in range(4):
                try:
                    with urllib.request.urlopen(req, timeout=30) as resp:
                        data = json.loads(resp.read().decode("utf-8"))
                    break
                except urllib.error.HTTPError as e:
                    body = e.read().decode("utf-8", "replace")
                    if e.code in (429, 500, 502, 503, 504) and attempt < 3:
                        retry_after = e.headers.get("Retry-After") if e.headers else None
                        wait = float(retry_after) if retry_after and retry_after.isdigit() else 1.5 * (2 ** attempt)
                        print(f"Aviso HTTP {e.code} no OpenAlex, tentando novamente em {wait:.1f}s...", file=sys.stderr)
                        time.sleep(wait)
                        continue
                    raise RuntimeError(f"Erro HTTP {e.code} no OpenAlex: {body[:300]}") from e
                except (urllib.error.URLError, TimeoutError, json.JSONDecodeError) as e:
                    if attempt < 3:
                        wait = 1.5 * (2 ** attempt)
                        print(f"Aviso de rede/JSON ({e}), tentando novamente em {wait:.1f}s...", file=sys.stderr)
                        time.sleep(wait)
                        continue
                    raise RuntimeError(f"Falha na consulta ao OpenAlex após 4 tentativas: {e}") from e
            results = data.get("results") or []
            for w in results:
                wid = w.get("id")
                if wid:
                    works_by_id[wid] = w
            total_count = (data.get("meta") or {}).get("count") or 0
            if page * 200 >= total_count or not results:
                break
            page += 1
            time.sleep(0.25)
    return list(works_by_id.values())


def work_to_bibtex(work: dict, used_keys: set[str]) -> str:
    key = make_bib_key(work, used_keys)
    title = escape_bibtex(work.get("title") or "Sem título")
    authors = " and ".join(
        format_author_bibtex((a.get("author") or {}).get("display_name") or "")
        for a in (work.get("authorships") or [])
        if (a.get("author") or {}).get("display_name")
    ) or "Autor Desconhecido"

    loc = work.get("primary_location") or {}
    source = (loc.get("source") or {}).get("display_name") or ""
    biblio = work.get("biblio") or {}
    volume = biblio.get("volume") or ""
    issue = biblio.get("issue") or ""
    fp = biblio.get("first_page") or ""
    lp = biblio.get("last_page") or ""
    pages = f"{fp}--{lp}" if fp and lp else (fp or "")

    doi = norm_doi(work.get("doi") or "")
    url = loc.get("landing_page_url") or (f"https://doi.org/{doi}" if doi else work.get("id") or "")
    pub_date = work.get("publication_date") or str(work.get("publication_year") or "")
    abstract = escape_bibtex(reconstruct_abstract(work.get("abstract_inverted_index")))

    fields = [
        f"\ttitle = {{{title}}}",
        f"\tauthor = {{{escape_bibtex(authors)}}}",
    ]
    if source:
        fields.append(f"\tjournaltitle = {{{escape_bibtex(source)}}}")
    if volume:
        fields.append(f"\tvolume = {{{escape_bibtex(str(volume))}}}")
    if issue:
        fields.append(f"\tnumber = {{{escape_bibtex(str(issue))}}}")
    if pages:
        fields.append(f"\tpages = {{{pages}}}")
    if doi:
        fields.append(f"\tdoi = {{{doi.replace('{', '').replace('}', '')}}}")
    if url:
        fields.append(f"\turl = {{{url.replace('{', '').replace('}', '')}}}")
    if pub_date:
        fields.append(f"\tdate = {{{pub_date}}}")
    if abstract:
        fields.append(f"\tabstract = {{{abstract}}}")

    return f"@article{{{key},\n" + ",\n".join(fields) + ",\n}\n"


def main():
    parser = argparse.ArgumentParser(description="Sincroniza artigos do INTERAS via OpenAlex/ORCID.")
    parser.add_argument("--pessoas-dir", default="pessoas", help="Diretório de perfis .qmd")
    parser.add_argument("--base-bib", default="INTERAS_20260415_ate202604.bib", help="Arquivo .bib de referência")
    parser.add_argument("--master-out", default="INTERAS_atualizado.bib", help="Saída .bib consolidada")
    parser.add_argument("--new-out", default="", help="Saída .bib apenas com novos artigos (padrão: local_only/novos_artigos_YYYYMMDD.bib)")
    parser.add_argument("--exclude-file", default="scripts/exclude_dois.txt", help="Arquivo com DOIs a ignorar")
    parser.add_argument("--since", default="2022-12-01", help="Data inicial (YYYY-MM-DD)")
    parser.add_argument("--types", default="article|review", help="Tipos OpenAlex separados por |")
    parser.add_argument("--email", default=None, help="Email para polite pool do OpenAlex")
    parser.add_argument("--api-key", default=os.environ.get("OPENALEX_API_KEY"), help="Chave de API OpenAlex (ou env OPENALEX_API_KEY)")
    parser.add_argument("--dry-run", action="store_true", help="Apenas exibe estatísticas sem gravar arquivos")
    args = parser.parse_args()

    members = discover_orcids(args.pessoas_dir)
    if not members:
        print("Nenhum ORCID encontrado em", args.pessoas_dir, file=sys.stderr)
        sys.exit(1)

    orcids = [o for _, o in members]
    print(f"ORCIDs descobertos: {len(orcids)}")

    excluded_dois = load_exclude_dois(args.exclude_file)
    existing_dois, existing_titles, used_keys, base_raw = parse_existing_bib(args.base_bib)
    print(f"Base existente ({args.base_bib}): {len(used_keys)} chaves, {len(existing_dois)} DOIs")

    works = fetch_openalex_works(orcids, args.since, args.types, args.email, args.api_key)
    print(f"Trabalhos retornados pelo OpenAlex (>= {args.since}): {len(works)}")

    new_entries = []
    skipped_dup = 0
    skipped_excl = 0

    works.sort(key=lambda w: (w.get("publication_date") or "", w.get("title") or ""), reverse=True)
    for w in works:
        doi = norm_doi(w.get("doi") or "")
        title_n = norm_text(w.get("title") or "")
        if doi and doi in excluded_dois:
            skipped_excl += 1
            continue
        if (doi and doi in existing_dois) or (title_n and title_n in existing_titles):
            skipped_dup += 1
            continue
        if doi:
            existing_dois.add(doi)
        if title_n:
            existing_titles.add(title_n)
        new_entries.append((w, work_to_bibtex(w, used_keys)))

    print(f"Novos artigos inéditos: {len(new_entries)} (duplicados ignorados: {skipped_dup}, excluídos: {skipped_excl})")

    if args.dry_run:
        for w, _ in new_entries[:10]:
            print(f"  + [{w.get('publication_date')}] {w.get('title')} ({norm_doi(w.get('doi') or '')})")
        if len(new_entries) > 10:
            print(f"  ... e mais {len(new_entries) - 10} artigos.")
        return

    if not new_entries:
        print("Nenhum artigo inédito encontrado; arquivos .bib não foram alterados.")
        return

    today_str = datetime.date.today().strftime("%Y%m%d")
    new_out = args.new_out or os.path.join("local_only", f"novos_artigos_{today_str}.bib")
    os.makedirs(os.path.dirname(new_out) or ".", exist_ok=True)

    new_bib_text = "\n".join(entry for _, entry in new_entries)
    with open(new_out, "w", encoding="utf-8") as f:
        f.write(new_bib_text)
    print(f"Arquivo para importação no Zotero gravado em: {new_out}")

    merged_text = (base_raw.rstrip() + "\n\n" + new_bib_text) if base_raw.strip() else new_bib_text
    with open(args.master_out, "w", encoding="utf-8") as f:
        f.write(merged_text)
    print(f"Arquivo .bib consolidado gravado em: {args.master_out}")


if __name__ == "__main__":
    main()
