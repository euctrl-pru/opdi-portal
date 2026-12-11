#!/usr/bin/env python3
"""Write the "In the code" tables of the algorithm pages from assets/algorithms/code_refs.yml.

The YAML names, for each algorithm page, the source files of the OPDI
software and the functions, classes or settings in them that carry out the
algorithm. This script checks that every one of them is defined in that file
at the pinned commit, finds its line, and writes one table per page to
content/algorithms/_generated/code_<page>.md, which the page includes under
"## In the code". Each row links the definition on GitHub (a permalink at the
commit, so the line stays right) and, when the OPDI code documentation
(https://euctrl-pru.github.io/OPDI/) documents it, its entry there.

  python tools/gen_code_refs.py --opdi ../OPDI_OSN_DEV/opdi   # read the files from a clone (git show)
  python tools/gen_code_refs.py                                # read them from GitHub
  python tools/gen_code_refs.py --check                        # exit 1 when a table is out of date

To move to a newer commit, change `commit` in the YAML and run the script:
it fails on any name that no longer exists there.
"""
from __future__ import annotations

import argparse
import re
import subprocess
import sys
import urllib.request
import zlib
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import algorithm_groups  # noqa: E402  (which algorithm is on which page)

import yaml

ROOT = Path(__file__).resolve().parent.parent
SOURCE = Path("assets/algorithms/code_refs.yml")
OUT_DIR = Path("content/algorithms/_generated")
HEADER = "<!-- Written by tools/gen_code_refs.py from assets/algorithms/code_refs.yml; do not edit. -->\n\n"


def module_of(path: str) -> str:
    """src/opdi/pipeline/flights.py -> opdi.pipeline.flights"""
    p = re.sub(r"^src/", "", path)
    p = re.sub(r"(/__init__)?\.py$", "", p)
    return p.replace("/", ".")


def find_line(text: str, symbol: str) -> int | None:
    """The line (1-based) where `symbol` is defined in `text`: a function, a class,
    a method (Class.method, inside that class) or a module-level assignment."""
    lines = text.splitlines()
    if "." in symbol:
        cls, meth = symbol.split(".", 1)
        start = find_line(text, cls)
        if start is None:
            return None
        indent = len(lines[start - 1]) - len(lines[start - 1].lstrip())
        for i in range(start, len(lines)):
            line = lines[i]
            if line.strip() and (len(line) - len(line.lstrip())) <= indent and not line.lstrip().startswith(("#", "@", ")")):
                break  # left the class
            if re.match(rf"\s+(async\s+)?def {re.escape(meth)}\b", line):
                return i + 1
        return None
    pattern = re.compile(rf"^(async\s+)?(def|class)\s+{re.escape(symbol)}\b|^{re.escape(symbol)}\s*[:=]")
    for i, line in enumerate(lines):
        if pattern.match(line):
            return i + 1
    return None


def read_file(path: str, commit: str, repo: str, clone: Path | None) -> str:
    if clone is not None:
        return subprocess.run(["git", "-C", str(clone), "show", f"{commit}:{path}"],
                              check=True, capture_output=True, text=True).stdout
    owner_repo = repo.rstrip("/").split("github.com/")[1]
    url = f"https://raw.githubusercontent.com/{owner_repo}/{commit}/{path}"
    with urllib.request.urlopen(url, timeout=60) as r:
        return r.read().decode("utf-8")


def docs_inventory(docs: str) -> dict[str, str]:
    """{qualified name: URL} of the Python objects the Sphinx documentation lists (objects.inv)."""
    try:
        with urllib.request.urlopen(docs.rstrip("/") + "/objects.inv", timeout=60) as r:
            raw = r.read()
    except OSError as e:
        print(f"note: no documentation inventory ({e}); the tables link GitHub only", file=sys.stderr)
        return {}
    i = 0
    for _ in range(4):
        i = raw.index(b"\n", i) + 1
    out = {}
    for line in zlib.decompress(raw[i:]).decode("utf-8").splitlines():
        m = re.match(r"(\S+)\s+(py:\w+)\s+-?\d+\s+(\S+)", line)
        if not m:
            continue
        name, _, uri = m.groups()
        if uri.endswith("$"):
            uri = uri[:-1] + name
        out[name] = docs.rstrip("/") + "/" + uri
    return out


def table(page: str, entries: list[dict], commit: str, repo: str, lines: dict, inventory: dict) -> str:
    base = repo.rstrip("/")
    rows = []
    for e in entries:
        path, symbol = e["path"], e["symbol"]
        line = lines[(path, symbol)]
        code = (f"[`{symbol}`]({base}/blob/{commit}/{path}#L{line})<br>"
                f"<span class=\"code-ref-file\">[{path.removeprefix('src/opdi/')}]({base}/blob/{commit}/{path})</span>")
        doc = inventory.get(f"{module_of(path)}.{symbol}")
        rows.append(f"| {code} | {e['role']} | {f'[documentation]({doc})' if doc else '—'} |")
    return (HEADER
            + f"The code on the `main` branch of [OPDI]({base}), at commit "
              f"[`{commit[:7]}`]({base}/tree/{commit}). A name opens its definition.\n\n"
            + "| Code, and its file | What it does | Documentation |\n|---|---|---|\n"
            + "\n".join(rows) + "\n\n"
            + f": The code of this algorithm. {{.striped .code-refs}}\n")


def build(root: Path, clone: Path | None) -> dict[Path, str]:
    spec = yaml.safe_load((root / SOURCE).read_text(encoding="utf-8"))
    commit, repo, docs = spec["commit"], spec["repository"], spec["documentation"]
    inventory = docs_inventory(docs)
    texts, lines, missing = {}, {}, []
    for page, entries in spec["pages"].items():
        if not (root / "content/algorithms" / algorithm_groups.part_file(page)).exists():
            missing.append(f"{page}: no file content/algorithms/{algorithm_groups.part_file(page)}")
        for e in entries:
            path, symbol = e["path"], e["symbol"]
            if path not in texts:
                texts[path] = read_file(path, commit, repo, clone)
            line = find_line(texts[path], symbol)
            if line is None:
                missing.append(f"{page}: {symbol} is not defined in {path} at {commit[:7]}")
            lines[(path, symbol)] = line
    if missing:
        raise SystemExit("code_refs.yml does not match the code:\n  " + "\n  ".join(missing))
    return {root / OUT_DIR / f"code_{page}.md": table(page, entries, commit, repo, lines, inventory)
            for page, entries in spec["pages"].items()}


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument("--opdi", type=Path, help="a clone of the OPDI repository, read with git show")
    parser.add_argument("--check", action="store_true", help="only report whether files are out of date")
    args = parser.parse_args(argv)
    wanted = build(args.root, args.opdi)
    stale = [p for p, t in wanted.items() if not p.is_file() or p.read_text(encoding="utf-8") != t]
    if args.check:
        for p in stale:
            print(f"out of date: {p.relative_to(args.root)}")
        return 1 if stale else 0
    for path, content in wanted.items():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
    print(f"wrote {len(wanted)} tables under {OUT_DIR}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
