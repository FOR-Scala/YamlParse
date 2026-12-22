#!/usr/bin/env python3
"""Collect a real-world YAML corpus for the Benchmark.

Discovery uses GitHub code search, sliced per path and extension so each query
stays under the API's 1000-result cap. Candidates are grouped by repository,
filtered to permissively licensed repositories (allowlist), ordered by most
recently pushed first, downloaded from raw.githubusercontent.com and
deduplicated by normalized content hash, up to --limit unique files.

The corpus is embedded in the repository so the benchmark stays offline:
  src/test/resources/real-corpus/<class>/<owner>__<repo>__<name>-<sha8>.yaml
  src/test/resources/real-corpus/MANIFEST.md

Benchmark-side filtering: the Benchmark only times documents that both
YamlParse and SnakeYAML accept, so exotic files that slip through are
harmless. If PyYAML is installed the collector also drops documents PyYAML
cannot load.

Usage:
  GITHUB_TOKEN=... python3 bench/collect_corpus.py
  GITHUB_TOKEN=... python3 bench/collect_corpus.py --limit 100 --clean
  python3 bench/collect_corpus.py --dry-run          # print the query plan

No third-party dependency (urllib only).
"""

import argparse
import hashlib
import json
import os
import shutil
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from datetime import datetime, timezone

API = "https://api.github.com"
RAW = "https://raw.githubusercontent.com"
OUT = os.path.join("src", "test", "resources", "real-corpus")
CANDIDATES_CACHE = os.path.join("target", "real-corpus-candidates.json")
REPOSITORIES_CACHE = os.path.join("target", "real-corpus-repos.json")

LIMIT = 2000
MAX_REPOS = 2000  # metadata lookups (one API call per repo); keeps the run inside the hourly quota
MIN_BYTES, MAX_BYTES = 1024, 250 * 1024
LICENSES = {"MIT", "Apache-2.0", "BSD-2-Clause", "BSD-3-Clause", "ISC", "CC0-1.0"}
EXTENSIONS = ("yaml", "yml")
SLICES = (
    "",
    ".github/workflows",
    ".github/actions",
    "k8s",
    "kubernetes",
    "helm",
    "charts",
    "deploy",
    "docker-compose",
    "compose",
    "config",
    "configs",
    ".gitlab",
    "ansible",
    "playbooks",
    "terraform",
)
SEARCH_PAUSE = 2.2  # authenticated code search allows 30 requests/minute
CORE_PAUSE = 0.1  # pace the core API calls to avoid the secondary rate limit

TOKEN = os.environ.get("GITHUB_TOKEN", "")

_last_call = [0.0]

try:
    import yaml as _pyyaml
except ImportError:  # optional validation only
    _pyyaml = None


def api(path, params=None, retries=5):
    url = API + path
    if params:
        url += "?" + urllib.parse.urlencode(params)
    for attempt in range(retries):
        # Stay under the secondary (abuse) rate limit: one request every 100ms.
        wait = CORE_PAUSE - (time.monotonic() - _last_call[0])
        if wait > 0:
            time.sleep(wait)
        _last_call[0] = time.monotonic()
        request = urllib.request.Request(
            url,
            headers={
                "Authorization": f"Bearer {TOKEN}",
                "Accept": "application/vnd.github+json",
                "X-GitHub-Api-Version": "2022-11-28",
                "User-Agent": "yamlparse-bench-corpus",
            },
        )
        try:
            with urllib.request.urlopen(request, timeout=60) as response:
                return json.load(response)
        except urllib.error.HTTPError as error:
            if error.code in (403, 429):
                retry_after = error.headers.get("Retry-After")
                reset = int(error.headers.get("X-RateLimit-Reset") or 0)
                remaining = error.headers.get("X-RateLimit-Remaining")
                if retry_after:
                    wait = int(retry_after)
                elif remaining == "0" and reset:
                    wait = max(1, reset - int(time.time()))
                else:
                    wait = 30  # secondary limit: a short backoff is enough
                wait = min(wait, 120)
                print(f"  rate limited, sleeping {wait}s", file=sys.stderr)
                time.sleep(wait)
                continue
            if error.code >= 500:
                time.sleep(2**attempt)
                continue
            raise
        except (urllib.error.URLError, TimeoutError, OSError) as error:
            # Flaky network or a slow server: retry with exponential backoff.
            print(f"  network error ({error}), retrying", file=sys.stderr)
            time.sleep(2**attempt)
            continue
    raise RuntimeError(f"giving up on {url}")


_last_search = [0.0]


def search_pause():
    wait = SEARCH_PAUSE - (time.monotonic() - _last_search[0])
    if wait > 0:
        time.sleep(wait)
    _last_search[0] = time.monotonic()


def search_code(query, max_pages=10):
    items = []
    for page in range(1, max_pages + 1):
        search_pause()
        data = api("/search/code", {"q": query, "per_page": 100, "page": page})
        batch = data.get("items", [])
        items.extend(batch)
        if len(batch) < 100 or len(items) >= data.get("total_count", 0):
            break
    return items


_repos = {}


def repo_info(full_name):
    if full_name not in _repos:
        data = api(f"/repos/{full_name}")
        _repos[full_name] = {
            "pushed_at": data.get("pushed_at") or "",
            "license": ((data.get("license") or {}).get("spdx_id") or "NOASSERTION"),
            "branch": data.get("default_branch") or "main",
            "archived": bool(data.get("archived")),
        }
    return _repos[full_name]


def classify(path):
    lowered = path.lower()
    name = os.path.basename(lowered)
    if ".github/workflows" in lowered or "/workflows/" in lowered:
        return "workflows"
    if any(k in lowered for k in ("k8s", "kubernetes", "helm", "chart", "deploy")):
        return "k8s"
    if "compose" in lowered or name in ("docker-compose.yml", "docker-compose.yaml"):
        return "compose"
    if any(k in lowered for k in ("config", "settings", "application", "values")):
        return "config"
    return "other"


def normalize(text):
    """Line-ending and trailing-whitespace insensitive form, for dedup."""
    return "\n".join(line.rstrip() for line in text.replace("\r\n", "\n").split("\n")).strip()


def loadable(text):
    if _pyyaml is None:
        return True
    try:
        list(_pyyaml.safe_load_all(text))
        return True
    except Exception:
        return False


def query_plan():
    for extension in EXTENSIONS:
        for slice_path in SLICES:
            query = f"extension:{extension}"
            if slice_path:
                query += f" path:{slice_path}"
            yield query


def load_cache():
    try:
        with open(CANDIDATES_CACHE, encoding="utf-8") as handle:
            return {(repo, path): None for repo, path in json.load(handle)}
    except (OSError, ValueError):
        return None


def save_cache(candidates):
    os.makedirs(os.path.dirname(CANDIDATES_CACHE), exist_ok=True)
    with open(CANDIDATES_CACHE, "w", encoding="utf-8") as handle:
        json.dump(sorted([list(key) for key in candidates]), handle)


def load_repo_cache():
    try:
        with open(REPOSITORIES_CACHE, encoding="utf-8") as handle:
            return json.load(handle)
    except (OSError, ValueError):
        return {}


def save_repo_cache():
    os.makedirs(os.path.dirname(REPOSITORIES_CACHE), exist_ok=True)
    with open(REPOSITORIES_CACHE, "w", encoding="utf-8") as handle:
        json.dump(_repos, handle)


def collect(limit, max_repos, clean, refresh):
    if clean and os.path.isdir(OUT):
        for entry in os.listdir(OUT):
            target = os.path.join(OUT, entry)
            if os.path.isdir(target):
                shutil.rmtree(target)
            else:
                os.remove(target)

    candidates = {} if refresh else (load_cache() or {})
    if candidates:
        print(f"  {len(candidates)} candidates from cache ({CANDIDATES_CACHE})", file=sys.stderr)
    else:
        for query in query_plan():
            try:
                items = search_code(query)
            except urllib.error.HTTPError as error:
                if error.code == 422:
                    print(f"  skip (unsearchable query): {query}", file=sys.stderr)
                    continue
                raise
            print(f"  {query}: {len(items)} candidates", file=sys.stderr)
            for item in items:
                repo = item["repository"]["full_name"]
                candidates.setdefault((repo, item["path"]), None)
            save_cache(candidates)  # keep partial progress across failures
            if len(candidates) >= limit * 20:
                break
        save_cache(candidates)

    print(f"  {len(candidates)} unique candidate files", file=sys.stderr)

    rows = []
    _repos.update(load_repo_cache())
    if _repos:
        print(f"  {len(_repos)} repositories from cache ({REPOSITORIES_CACHE})", file=sys.stderr)
    for (repo, path) in candidates:
        if len(_repos) >= max_repos and repo not in _repos:
            continue
        known = len(_repos)
        info = repo_info(repo)
        if len(_repos) != known and len(_repos) % 100 == 0:
            print(f"  {len(_repos)} repositories queried", file=sys.stderr)
            save_repo_cache()
        if info["archived"] or info["license"] not in LICENSES:
            continue
        rows.append((info["pushed_at"], repo, path, info))
    save_repo_cache()
    # Most recently pushed repositories first: the priority the corpus is built on.
    rows.sort(key=lambda row: (row[0], row[1], row[2]), reverse=True)
    print(f"  {len(rows)} candidates from permissively licensed repos", file=sys.stderr)

    seen = set()
    manifest = []
    for pushed_at, repo, path, info in rows:
        if len(manifest) >= limit:
            break
        url = f"{RAW}/{repo}/{urllib.parse.quote(info['branch'])}/{urllib.parse.quote(path)}"
        raw = None
        for attempt in range(3):
            try:
                with urllib.request.urlopen(url, timeout=60) as response:
                    raw = response.read(MAX_BYTES + 1)
                break
            except urllib.error.HTTPError as error:
                print(f"  skip {repo}/{path}: {error}", file=sys.stderr)
                break
            except Exception as error:  # noqa: BLE001 - a single file must never abort the run
                if attempt == 2:
                    print(f"  skip {repo}/{path}: {error}", file=sys.stderr)
                else:
                    time.sleep(2**attempt)
        if raw is None:
            continue
        if not (MIN_BYTES <= len(raw) <= MAX_BYTES):
            continue
        text = raw.decode("utf-8", errors="replace")
        if not loadable(text):
            continue
        digest = hashlib.sha256(normalize(text).encode()).hexdigest()
        if digest in seen:
            continue
        seen.add(digest)

        _, _, extension = os.path.basename(path).rpartition(".")
        extension = extension.lower()
        if extension not in EXTENSIONS:
            extension = "yaml"
        # Content-addressed name: the dedup hash itself, so the name is the identity
        # (provenance lives in MANIFEST.md).
        name = f"{digest[:32]}.{extension}"
        kind = classify(path)
        directory = os.path.join(OUT, kind)
        os.makedirs(directory, exist_ok=True)
        with open(os.path.join(directory, name), "w", encoding="utf-8") as handle:
            handle.write(text)
        manifest.append((kind, name, repo, path, info["license"], pushed_at, len(raw)))
        print(f"  [{len(manifest)}/{limit}] {kind}: {repo}/{path}", file=sys.stderr)

    write_manifest(manifest, limit)
    by_class = {}
    for row in manifest:
        by_class[row[0]] = by_class.get(row[0], 0) + 1
    print(
        f"  collected {len(manifest)} files "
        f"({', '.join(f'{k}={v}' for k, v in sorted(by_class.items()))}) -> {OUT}",
        file=sys.stderr,
    )


def write_manifest(manifest, limit):
    os.makedirs(OUT, exist_ok=True)
    lines = [
        "# Real-world YAML corpus",
        "",
        f"Collected by `bench/collect_corpus.py` on {datetime.now(timezone.utc).strftime('%Y-%m-%d')} "
        f"(limit {limit}, unique files: {len(manifest)}).",
        "",
        "Only repositories with a permissive license are included; every file records its",
        "source repository, path and license. Files are deduplicated by content hash.",
        "",
        "File names are `<32 hex digits>.<ext>`: the SHA-256 of the normalized content",
        "(line endings and trailing whitespace normalized) - the same hash used for",
        "deduplication - so the name is the identity and this manifest carries the provenance.",
        "",
        "Files are listed in repository-update order: the most recently pushed repository",
        "comes first (the `repo pushed_at` column, descending; ties are broken by",
        "repository name and path).",
        "",
        "| class | file | repository | path | license | repo pushed_at | bytes |",
        "|---|---|---|---|---|---|---:|",
    ]
    for kind, name, repo, path, license_id, pushed_at, size in manifest:
        lines.append(f"| {kind} | {name} | {repo} | {path} | {license_id} | {pushed_at} | {size} |")
    lines.append("")
    with open(os.path.join(OUT, "MANIFEST.md"), "w", encoding="utf-8") as handle:
        handle.write("\n".join(lines))


def main():
    parser = argparse.ArgumentParser(description="Collect a real-world YAML corpus from GitHub.")
    parser.add_argument("--limit", type=int, default=LIMIT, help=f"max unique files (default {LIMIT})")
    parser.add_argument("--max-repos", type=int, default=MAX_REPOS, help="max repository metadata lookups")
    parser.add_argument("--clean", action="store_true", help="remove the existing corpus before collecting")
    parser.add_argument("--refresh", action="store_true", help="ignore the cached search results")
    parser.add_argument("--dry-run", action="store_true", help="print the query plan and exit")
    args = parser.parse_args()

    if args.dry_run:
        for query in query_plan():
            print(query)
        print(f"output: {OUT} (limit {args.limit}, max repos {args.max_repos})")
        print(f"license allowlist: {', '.join(sorted(LICENSES))}")
        return
    if not TOKEN:
        sys.exit("GITHUB_TOKEN is not set")
    collect(args.limit, args.max_repos, args.clean, args.refresh)


if __name__ == "__main__":
    main()
