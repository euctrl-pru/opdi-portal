"""The pages of OPDI Algorithms and the algorithms each one holds.

The algorithms are grouped on three pages: the flight list, the flight events
and the flight measurements. Each algorithm is written in its own file,
content/algorithms/_<slug>.qmd, which the page of its group includes; on the
page the reader picks one algorithm at a time from a menu. An algorithm is
linked as <page>.qmd#<slug>, and a section of it as <page>.qmd#<slug>-<section>.

This module is the one place that says which algorithm is on which page: the
generators (gen_accuracy_tables.py, gen_code_refs.py) and check_site.py read
it.
"""
from __future__ import annotations

#: Page -> (title, [(menu group or "", [algorithm slugs])]), in menu order.
PAGES: dict[str, tuple[str, list[tuple[str, list[str]]]]] = {
    "flight-list": ("Flight list", [
        ("", ["tracks", "cleaning", "airports", "aircraft", "first-last-seen",
              "flight-list-milestones", "movements"]),
    ]),
    "flight-events": ("Flight events", [
        ("Runway and stands", ["take-off-landing", "line-up-take-off-roll", "xing-runway-threshold",
                               "runway-vacated", "go-around", "runway-crossings", "block-times",
                               "surface-events"]),
        ("Vertical profile", ["tops", "level-segments", "level-offs", "flight-level-crossings"]),
        ("Airspace and terminal area", ["distance-rings", "fir-crossings", "holding", "point-merge"]),
    ]),
    "flight-measurements": ("Flight measurements", [
        ("", ["distance-flown", "time-passed"]),
    ]),
}

#: Algorithm slug -> the page that holds it.
PAGE_OF: dict[str, str] = {slug: page for page, (_, groups) in PAGES.items()
                           for _, slugs in groups for slug in slugs}

#: Every algorithm slug, in menu order.
ALGORITHMS: tuple[str, ...] = tuple(PAGE_OF)


def part_file(slug: str) -> str:
    """The file an algorithm is written in, under content/algorithms/."""
    return f"_{slug}.qmd"


def link(slug: str, prefix: str = "", section: str = "") -> str:
    """The link to an algorithm, or to one of its sections, from a page in `prefix`."""
    anchor = f"{slug}-{section}" if section else slug
    return f"{prefix}{PAGE_OF[slug]}.qmd#{anchor}"
