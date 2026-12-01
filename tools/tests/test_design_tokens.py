"""The colours of the site theme are readable on white (WCAG 2 contrast)."""
import re
from pathlib import Path

THEME = Path(__file__).resolve().parents[2] / "assets" / "css" / "opdi.scss"


def tokens() -> dict[str, str]:
    text = THEME.read_text(encoding="utf-8")
    return dict(re.findall(r"--opdi-([a-z]+):\s*(#[0-9a-fA-F]{6})", text))


def luminance(hex_colour: str) -> float:
    channels = [int(hex_colour[i:i + 2], 16) / 255 for i in (1, 3, 5)]
    linear = [c / 12.92 if c <= 0.03928 else ((c + 0.055) / 1.055) ** 2.4 for c in channels]
    return 0.2126 * linear[0] + 0.7152 * linear[1] + 0.0722 * linear[2]


def contrast_on_white(hex_colour: str) -> float:
    return 1.05 / (luminance(hex_colour) + 0.05)


def test_text_colours_reach_aa_on_white():
    t = tokens()
    for name in ("navy", "teal", "amber", "ink", "muted"):
        assert contrast_on_white(t[name]) >= 4.5, (name, t[name], round(contrast_on_white(t[name]), 2))


def test_sky_is_visible_as_a_mark():
    assert contrast_on_white(tokens()["sky"]) >= 3.0


def test_callout_colours_come_from_the_palette():
    text = THEME.read_text(encoding="utf-8")
    for kind in ("tip", "warning", "caution", "important"):
        assert re.search(rf"\$callout-color-{kind}:\s*\$opdi-", text), kind
