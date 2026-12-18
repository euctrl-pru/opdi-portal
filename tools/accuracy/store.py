"""The local store of published OPDI files, filled from the public bucket.

The published files of a release are public, without a key, at
https://s3.opensky-network.org/eurocontrol-public/opdi/<release>/ (the File
Browser at https://opensky-network.org/prc/opdi shows the same bucket). The
bucket keeps the last few months only, so a day downloaded once may be the
only copy left later. The store therefore only ever adds files:

- a day already stored with the size the bucket gives is used as it is;
- when the bucket's file has changed since, the new copy is stored beside the
  old one, named with the date the bucket gives it, and the old one is kept;
- a stored day that the bucket no longer holds is kept and still used;
- nothing in the store is ever deleted or overwritten.

Layout::

    <store>/<release>/flight_list/flight_list_YYYYMMDD.parquet
    <store>/<release>/flight_events/flight_events_YYYYMMDD.parquet
    <store>/<release>/flight_events/flight_events_YYYYMMDD.20261204.parquet   (a later copy)

The store is ``OPDI_STORE_DIR`` from the environment or ``.env``, else
``data/opdi-store`` in this repository (ignored by git).
"""

from __future__ import annotations

import datetime as dt
import os
import re
import shutil
import urllib.parse
import urllib.request
from dataclasses import dataclass
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]

#: The public bucket and the folder of the releases in it.
BUCKET_URL = "https://s3.opensky-network.org/eurocontrol-public"
RELEASE_PREFIX = "opdi"
DEFAULT_RELEASE = "v2.0.0"

#: The two daily files.
KINDS = ("flight_list", "flight_events")

_DAY = re.compile(r"_(\d{8})(?:\.(\d{8}))?\.parquet$")


def read_env(path: Path = REPO / ".env") -> None:
    """Load ``NAME=value`` lines of .env into the environment (existing values win)."""
    if not path.exists():
        return
    for line in path.read_text().splitlines():
        line = line.strip()
        if not line or line.startswith("#") or "=" not in line:
            continue
        key, value = line.split("=", 1)
        value = value.strip().strip('"').strip("'")
        if value and not os.environ.get(key.strip()):
            os.environ[key.strip()] = value


def store_dir() -> Path:
    """The store: OPDI_STORE_DIR, else data/opdi-store in this repository."""
    read_env()
    d = os.environ.get("OPDI_STORE_DIR") or str(REPO / "data" / "opdi-store")
    return Path(d).expanduser().resolve()


@dataclass(frozen=True)
class Remote:
    """A file in the bucket."""

    kind: str
    day: dt.date
    key: str
    size: int
    modified: dt.datetime


def _get(url: str, timeout: int = 120) -> bytes:
    req = urllib.request.Request(url, headers={"User-Agent": "opdi-portal accuracy tool"})
    with urllib.request.urlopen(req, timeout=timeout) as r:
        return r.read()


def list_remote(kind: str, release: str = DEFAULT_RELEASE) -> list[Remote]:
    """The daily files of one kind in the bucket, oldest day first."""
    prefix = f"{RELEASE_PREFIX}/{release}/{kind}/"
    out, token = [], None
    while True:
        q = {"list-type": "2", "prefix": prefix}
        if token:
            q["continuation-token"] = token
        xml = _get(f"{BUCKET_URL}?{urllib.parse.urlencode(q)}").decode()
        for block in re.findall(r"<Contents>(.*?)</Contents>", xml, re.S):
            key = re.search(r"<Key>([^<]*)</Key>", block).group(1)
            m = _DAY.search(key)
            if not m or not key.endswith(".parquet"):
                continue
            size = int(re.search(r"<Size>(\d+)</Size>", block).group(1))
            modified = dt.datetime.fromisoformat(
                re.search(r"<LastModified>([^<]*)</LastModified>", block).group(1).replace("Z", "+00:00")
            )
            out.append(Remote(kind, dt.datetime.strptime(m.group(1), "%Y%m%d").date(), key, size, modified))
        m = re.search(r"<NextContinuationToken>([^<]*)</NextContinuationToken>", xml)
        if not m:
            break
        token = m.group(1)
    return sorted(out, key=lambda r: r.day)


def _folder(kind: str, release: str) -> Path:
    return store_dir() / release / kind


def stored(kind: str, day: dt.date, release: str = DEFAULT_RELEASE) -> list[Path]:
    """The stored copies of one day, oldest first (the plain name, then dated copies)."""
    folder = _folder(kind, release)
    base = f"{kind}_{day:%Y%m%d}"
    copies = [p for p in folder.glob(f"{base}*.parquet")] if folder.exists() else []

    def order(p: Path):
        m = _DAY.search(p.name)
        return m.group(2) or ""

    return sorted(copies, key=order)


def local_path(kind: str, day: dt.date, release: str = DEFAULT_RELEASE) -> Path | None:
    """The copy of a day to use: the newest stored copy, or None."""
    copies = stored(kind, day, release)
    return copies[-1] if copies else None


def _download(url: str, target: Path) -> None:
    target.parent.mkdir(parents=True, exist_ok=True)
    part = target.with_name(target.name + ".part")
    req = urllib.request.Request(url, headers={"User-Agent": "opdi-portal accuracy tool"})
    with urllib.request.urlopen(req, timeout=600) as r, open(part, "wb") as f:
        shutil.copyfileobj(r, f, length=8 * 1024 * 1024)
    part.rename(target)  # a complete file only ever appears under its own name


def fetch(days, release: str = DEFAULT_RELEASE, log=print) -> dict:
    """Bring the flight list and flight events of ``days`` into the store.

    Returns ``{(kind, day): path}`` for every day that is stored afterwards,
    and logs what was downloaded, kept or missing. Never deletes a file.
    """
    days = sorted(set(days))
    remote = {(r.kind, r.day): r for kind in KINDS for r in list_remote(kind, release)}
    out = {}
    for day in days:
        for kind in KINDS:
            r = remote.get((kind, day))
            copies = stored(kind, day, release)
            newest = copies[-1] if copies else None
            if r is None:
                if newest:
                    log(f"kept    {newest.name} (no longer in the bucket)")
                    out[(kind, day)] = newest
                else:
                    log(f"missing {kind} {day} (not in the bucket, not stored)")
                continue
            if newest is not None and newest.stat().st_size == r.size:
                out[(kind, day)] = newest
                continue
            name = f"{kind}_{day:%Y%m%d}.parquet"
            if newest is not None:  # changed in the bucket: keep the old copy, add the new one
                name = f"{kind}_{day:%Y%m%d}.{r.modified:%Y%m%d}.parquet"
            target = _folder(kind, release) / name
            if target.exists():  # same bucket date stored under that name already
                out[(kind, day)] = target
                continue
            log(f"fetch   {name} ({r.size / 1e6:.0f} MB)")
            _download(f"{BUCKET_URL}/{r.key}", target)
            out[(kind, day)] = target
    return out


def available_days(release: str = DEFAULT_RELEASE) -> list[dt.date]:
    """Days with both files in the bucket or in the store."""
    days = None
    for kind in KINDS:
        have = {r.day for r in list_remote(kind, release)}
        folder = _folder(kind, release)
        if folder.exists():
            have |= {
                dt.datetime.strptime(_DAY.search(p.name).group(1), "%Y%m%d").date()
                for p in folder.glob("*.parquet")
            }
        days = have if days is None else days & have
    return sorted(days or [])
