"""The commands of the accuracy calculation.

Run from the repository root::

    python3 -m tools.accuracy fetch   --from 2026-08-01 --to 2026-08-31
    python3 -m tools.accuracy extract --days 2026-06-14
    python3 -m tools.accuracy tables  --days 2026-06-14 --out assets/accuracy
    python3 -m tools.accuracy run     --from 2026-08-01 --to 2026-08-31

``fetch`` downloads the published flight list and flight events of the days
into the store (``data/opdi-store``). ``extract`` turns each day into small
tables under ``data/accuracy-work/<release>/<day>/``; a day already extracted
from the same files is skipped, so a month can be resumed. ``tables``
combines the extracts of the days into the CSV files of ``assets/accuracy``
and writes ``_manifest.json`` beside them. ``run`` does all three.
"""

from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import json
import subprocess
import sys
from pathlib import Path

from . import TOOL_VERSION, extract, references, scoring, store

PACKAGE = Path(__file__).resolve().parent
DEFAULT_OUT = store.REPO / "assets" / "accuracy"


def days_of(args) -> list[dt.date]:
    """The days named by ``--days`` and/or ``--from``/``--to`` (both ends included)."""
    days = {dt.date.fromisoformat(d) for d in (args.days or [])}
    if args.date_from or args.date_to:
        if not (args.date_from and args.date_to):
            raise SystemExit("give both --from and --to")
        d, end = dt.date.fromisoformat(args.date_from), dt.date.fromisoformat(args.date_to)
        if end < d:
            raise SystemExit("--to is before --from")
        while d <= end:
            days.add(d)
            d += dt.timedelta(days=1)
    if not days:
        raise SystemExit("name the days with --days or --from/--to")
    return sorted(days)


# --------------------------------------------------------------------------
# fetch and extract
# --------------------------------------------------------------------------


def cmd_fetch(args) -> int:
    got = store.fetch(days_of(args), args.release)
    missing = [d for d in days_of(args) if not all((k, d) in got for k in store.KINDS)]
    print(f"{len(days_of(args)) - len(missing)} day(s) stored, {len(missing)} missing")
    return 0


def cmd_extract(args) -> int:
    failed = []
    for day in days_of(args):
        try:
            extract.extract_day(
                day,
                args.release,
                Path(args.work) if args.work else None,
                force=args.force,
                allow_no_reference=args.allow_no_reference,
                refresh_ourairports=args.refresh_ourairports,
            )
        except FileNotFoundError as e:
            print(f"  {e}", file=sys.stderr)
            failed.append(day)
    if failed:
        print(f"{len(failed)} day(s) not extracted: {', '.join(map(str, failed))}", file=sys.stderr)
        return 1
    return 0


# --------------------------------------------------------------------------
# tables and the manifest
# --------------------------------------------------------------------------


def _git(*cmd) -> str:
    try:
        return subprocess.run(
            ["git", *cmd], cwd=store.REPO, capture_output=True, text=True, check=True
        ).stdout.strip()
    except (OSError, subprocess.CalledProcessError):
        return ""


def code_fingerprint() -> str:
    """The first 16 hex digits of the SHA-256 of the tool's own files."""
    h = hashlib.sha256()
    for p in sorted(PACKAGE.glob("*.py")) + [scoring.COUNTRY_CONTINENT_CSV]:
        h.update(p.name.encode())
        h.update(p.read_bytes())
    return h.hexdigest()[:16]


def _file_sha16(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()[:16]


def manifest(out: Path, days, metas: dict, oa: Path, built: dict, release: str) -> dict:
    """What the tables were made from and with: enough to make them again."""
    refs = {}
    for d in days:
        inp = metas[d]["inputs"]
        refs[d[:4] + d[5:7]] = {"apdf": inp.get("apdf"), "flights": inp.get("flights")}
    dirty = _git("status", "--porcelain", "--", "tools/accuracy")
    m = {
        "tool": "tools/accuracy (python3 -m tools.accuracy)",
        "tool_version": TOOL_VERSION,
        "code_fingerprint": code_fingerprint(),
        "git_commit": _git("rev-parse", "HEAD"),
        "git_tool_code_dirty": bool(dirty),
        "command": ["python3", "-m", "tools.accuracy", *sys.argv[1:]],
        "produced_utc": dt.datetime.now(dt.timezone.utc).isoformat(timespec="seconds"),
        "release": release,
        "days": list(days),
        "pooled_label": scoring.pooled_label(len(days)),
        "opdi_files": {
            d: {
                "flight_list": metas[d]["inputs"]["flight_list"],
                "flight_events": metas[d]["inputs"]["flight_events"],
                "opdi_version": metas[d].get("opdi_version"),
                "flights": metas[d]["flights"],
                "events": metas[d]["events"],
                "extract_tool_version": metas[d].get("tool_version"),
                "extracted_utc": metas[d].get("produced_utc"),
                "references_missing": metas[d].get("references_missing", []),
            }
            for d in days
        },
        "source_bucket": f"{store.BUCKET_URL}/{store.RELEASE_PREFIX}/{release}/",
        "references": refs,
        "ourairports": {
            "copy": oa.name,
            "url": references.OURAIRPORTS_URL,
            "files": {
                f: {"bytes": (oa / f).stat().st_size, "sha256": references.sha256(oa / f)}
                for f in references.OURAIRPORTS_FILES
            },
        },
        "country_continent_sha256_16": _file_sha16(scoring.COUNTRY_CONTINENT_CSV),
        "files": {
            written_name(name): {
                "rows": int(len(frame)),
                "bytes": (out / written_name(name)).stat().st_size,
                "sha256_16": _file_sha16(out / written_name(name)),
            }
            for name, frame in built.items()
        },
    }
    # Entries of an earlier manifest for files this tool does not write (for
    # example offblock_causes.csv) are kept, so their provenance is not lost.
    old_path = out / "_manifest.json"
    if old_path.exists():
        try:
            old = json.loads(old_path.read_text())
        except json.JSONDecodeError:
            old = {}
        others = dict(old.get("other_files", {}))
        for k, v in old.items():
            if k.endswith(".csv") and isinstance(v, dict):
                others[k] = v
        written = {written_name(n) for n in built}
        others = {k: v for k, v in others.items() if k not in written and (out / k).exists()}
        if others:
            m["other_files"] = others
    return m


#: Tables written gzip-compressed, to keep them small enough for the repository.
COMPRESSED = {"airport_accuracy_all.csv"}


def written_name(name: str) -> str:
    """The file name a table is written under: with .gz when it is compressed."""
    return name + ".gz" if name in COMPRESSED else name


def gzip_bytes(text: str) -> bytes:
    import gzip
    return gzip.compress(text.encode("utf-8"), compresslevel=9, mtime=0)


def exact_counts(frame):
    """Columns that hold whole numbers only (counts) as integers, so that they are
    written in full; the other numbers keep four significant figures."""
    frame = frame.copy()
    for col in frame.columns:
        s = frame[col]
        if s.dtype.kind == "f":
            v = s.dropna()
            if len(v) and (v == v.round()).all() and v.abs().max() < 2**53:
                frame[col] = s.round().astype("Int64")
    return frame


def cmd_tables(args) -> int:
    days = [f"{d}" for d in days_of(args)]
    folder = Path(args.work) if args.work else extract.work_dir(args.release)
    missing = [d for d in days if not (folder / d / "meta.json").exists()]
    if missing:
        raise SystemExit(f"not extracted yet: {', '.join(missing)} (run `extract` first)")
    metas = {d: json.loads((folder / d / "meta.json").read_text()) for d in days}
    for d in days:  # an extract made from files the store has since replaced
        for kind in ("flight_list", "flight_events"):
            now = store.local_path(kind, dt.date.fromisoformat(d), args.release)
            used = metas[d]["inputs"][kind]
            if now is not None and used and now.name != used["file"]:
                print(f"  warning: {d} was extracted from {used['file']}; the store now has "
                      f"{now.name} (extract again with --force)", file=sys.stderr)
        if metas[d].get("references_missing"):
            print(f"  warning: {d} was extracted without "
                  f"{', '.join(metas[d]['references_missing'])}: availability only", file=sys.stderr)
    copies = sorted({metas[d]["inputs"]["ourairports"] for d in days})
    if len(copies) > 1:
        print(f"  note: the days used OurAirports copies {', '.join(copies)}; names from {copies[-1]}",
              file=sys.stderr)
    oa = references.ourairports_root() / copies[-1]
    x = scoring.load_extracts(days, folder, references.ourairports_airports(oa))
    built = scoring.build_tables(x)
    out = Path(args.out)
    out.mkdir(parents=True, exist_ok=True)
    for name, frame in built.items():
        text = exact_counts(frame).to_csv(index=False, float_format="%.4g")
        if name in COMPRESSED:  # no file name and time in the header: the same table gives the same bytes
            (out / written_name(name)).write_bytes(gzip_bytes(text))
        else:
            (out / name).write_text(text, encoding="utf-8")
        print(f"  {name}: {len(frame):,} rows")
    m = manifest(out, days, metas, oa, built, args.release)
    (out / "_manifest.json").write_text(json.dumps(m, indent=1, sort_keys=False) + "\n")
    print(f"  _manifest.json written to {out}")
    return 0


def cmd_run(args) -> int:
    cmd_fetch(args)
    rc = cmd_extract(args)
    if rc and not args.keep_going:
        return rc
    if rc:  # tables of the days that could be extracted
        folder = Path(args.work) if args.work else extract.work_dir(args.release)
        args.days = [f"{d}" for d in days_of(args) if (folder / f"{d}" / "meta.json").exists()]
        args.date_from = args.date_to = None
    return cmd_tables(args)


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(
        prog="python3 -m tools.accuracy",
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    sub = ap.add_subparsers(dest="command", required=True)

    def common(p):
        p.add_argument("--days", nargs="+", metavar="YYYY-MM-DD", help="days, one or more")
        p.add_argument("--from", dest="date_from", metavar="YYYY-MM-DD", help="first day")
        p.add_argument("--to", dest="date_to", metavar="YYYY-MM-DD", help="last day (included)")
        p.add_argument("--release", default=store.DEFAULT_RELEASE)
        return p

    def extracting(p):
        p.add_argument("--work", help="folder of the extracts (default data/accuracy-work/<release>)")
        p.add_argument("--force", action="store_true", help="extract days again even if done")
        p.add_argument("--allow-no-reference", action="store_true",
                       help="extract a day whose month has no reference files (availability only)")
        p.add_argument("--refresh-ourairports", action="store_true",
                       help="download a new copy of OurAirports (older copies are kept)")

    common(sub.add_parser("fetch", help="download days into the store"))
    extracting(common(sub.add_parser("extract", help="one day at a time into small tables")))
    t = common(sub.add_parser("tables", help="the CSV files and _manifest.json from the extracts"))
    t.add_argument("--work", help="folder of the extracts (default data/accuracy-work/<release>)")
    t.add_argument("--out", default=str(DEFAULT_OUT), help="output folder (default assets/accuracy)")
    r = common(sub.add_parser("run", help="fetch, extract and tables"))
    extracting(r)
    r.add_argument("--out", default=str(DEFAULT_OUT), help="output folder (default assets/accuracy)")
    r.add_argument("--keep-going", action="store_true",
                   help="write the tables of the days that could be extracted")
    args = ap.parse_args(argv)
    return {"fetch": cmd_fetch, "extract": cmd_extract, "tables": cmd_tables, "run": cmd_run}[
        args.command
    ](args)
