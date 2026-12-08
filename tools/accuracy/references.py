"""Where the accuracy calculation finds what it compares OPDI with.

Two kinds of input besides the published OPDI files:

- **EUROCONTROL reference files**, one pair per calendar month, in the folder
  ``OPDI_REFERENCE_DIR`` (from the environment or ``.env``; outside this
  repository, never copied into it):

  - ``apdf_<YYYYMM>.parquet``: the airport operators' movement records (APDF):
    off-block, take-off, landing and in-block times, runway, stand, and the
    times the flight crossed 40 and 100 NM from the airport;
  - ``flights_<YYYYMM>.parquet``: the Network Manager flights: departure and
    destination airport, aircraft type, route length, off-block time, taxi
    time and arrival time.

  ``tools/accuracy/extract_references.R`` writes them.

- **OurAirports** (public, https://ourairports.com/data/): the airports
  (name, country) and the runways (to check the runway a record names). The
  files are downloaded once into ``<store>/ourairports/<YYYY-MM-DD>/`` and the
  newest copy is used from then on; copies are never deleted, so an earlier
  calculation can be repeated with the copy its manifest names.
"""

from __future__ import annotations

import datetime as dt
import hashlib
import os
from pathlib import Path

import pandas as pd

from . import store

OURAIRPORTS_URL = "https://raw.githubusercontent.com/davidmegginson/ourairports-data/main"
OURAIRPORTS_FILES = ("airports.csv", "runways.csv")


# --------------------------------------------------------------------------
# EUROCONTROL reference files
# --------------------------------------------------------------------------


def reference_dir() -> Path:
    """The folder of the reference files: OPDI_REFERENCE_DIR, else ../opdi/reference."""
    store.read_env()
    d = os.environ.get("OPDI_REFERENCE_DIR") or str(store.REPO.parent / "opdi" / "reference")
    return Path(d).expanduser().resolve()


def month_of(day: dt.date) -> str:
    """``YYYYMM`` of a day: the month whose reference files cover it."""
    return f"{day:%Y%m}"


def reference_files(day: dt.date) -> dict:
    """``{"apdf": path, "flights": path}`` for the month of ``day``; a missing file is None."""
    d = reference_dir()
    out = {}
    for kind in ("apdf", "flights"):
        p = d / f"{kind}_{month_of(day)}.parquet"
        out[kind] = p if p.exists() else None
    return out


def sha256(path: Path) -> str:
    """The SHA-256 of a file, read in pieces."""
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for block in iter(lambda: f.read(8 * 1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def describe(path: Path | None, with_hash: bool = True) -> dict | None:
    """Name, size and (optionally) SHA-256 of a file, for the manifests."""
    if path is None:
        return None
    out = {"file": path.name, "bytes": path.stat().st_size}
    if with_hash:
        out["sha256"] = sha256(path)
    return out


# --------------------------------------------------------------------------
# OurAirports
# --------------------------------------------------------------------------


def ourairports_root() -> Path:
    return store.store_dir() / "ourairports"


def ourairports_copies() -> list[Path]:
    """The cached copies, oldest first (folders named by download date)."""
    root = ourairports_root()
    if not root.exists():
        return []
    return sorted(
        p for p in root.iterdir() if p.is_dir() and all((p / f).exists() for f in OURAIRPORTS_FILES)
    )


def ourairports_copy(refresh: bool = False, log=print) -> Path:
    """The OurAirports copy to use: the newest cached one, downloaded if there is none.

    With ``refresh`` a new copy is downloaded under today's date (unless one
    of today already exists); older copies are kept.
    """
    copies = ourairports_copies()
    if copies and not refresh:
        return copies[-1]
    target = ourairports_root() / f"{dt.date.today():%Y-%m-%d}"
    if target in copies:
        return target
    for name in OURAIRPORTS_FILES:
        if (target / name).exists():
            continue
        log(f"fetch   ourairports/{target.name}/{name}")
        store._download(f"{OURAIRPORTS_URL}/{name}", target / name)
    return target


def ourairports_airports(copy: Path) -> pd.DataFrame:
    """``airport`` (OurAirports ``ident``), ``name``, ``iso_country``: one row per code.

    The benchmark used ``ident``. An ICAO code that is no ``ident`` of
    OurAirports but is the ``icao_code`` of one airport is added too, so that
    such an airport still gets a name and a country.
    """
    a = pd.read_csv(copy / "airports.csv", keep_default_na=False, na_values=[""], low_memory=False)
    by_ident = a[["ident", "name", "iso_country"]].rename(columns={"ident": "airport"})
    by_ident = by_ident.dropna(subset=["airport"]).drop_duplicates("airport")
    extra = a[a["icao_code"].notna() & ~a["icao_code"].isin(by_ident["airport"])]
    extra = extra[["icao_code", "name", "iso_country"]].rename(columns={"icao_code": "airport"})
    extra = extra.drop_duplicates("airport", keep=False)
    return pd.concat([by_ident, extra], ignore_index=True)


def ourairports_runways(copy: Path) -> pd.DataFrame:
    """``airport_ident``, ``le_ident``, ``he_ident``, ``closed`` (bool): the runway ends."""
    r = pd.read_csv(copy / "runways.csv", keep_default_na=False, na_values=[""], low_memory=False)
    r = r[["airport_ident", "le_ident", "he_ident", "closed"]].copy()
    r["closed"] = r["closed"].fillna(0).astype(int).astype(bool)
    return r
