#!/usr/bin/env python3
"""Inline Generix CADR Mono WOFF2 fonts into mockups/simulator.html for Switchyard publishing."""

import base64
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SRC = ROOT / "mockups" / "simulator.html"
OUT = ROOT / "build" / "cadrlet-simulator.html"
FONT_DIR = ROOT.parent / "generix-font" / "dist" / "WOFF2"

REGULAR = FONT_DIR / "GenerixCADRMono-Regular.woff2"
BOLD = FONT_DIR / "GenerixCADRMono-Bold.woff2"


def main() -> None:
    html = SRC.read_text(encoding="utf-8")
    font_css = []
    if REGULAR.exists():
        b64 = base64.b64encode(REGULAR.read_bytes()).decode("ascii")
        font_css.append(
            "@font-face { font-family: 'Generix CADR Mono'; font-weight: 400; font-style: normal; "
            f"src: url('data:font/woff2;base64,{b64}') format('woff2'); font-display: swap; }}"
        )
    if BOLD.exists():
        b64 = base64.b64encode(BOLD.read_bytes()).decode("ascii")
        font_css.append(
            "@font-face { font-family: 'Generix CADR Mono'; font-weight: 700; font-style: normal; "
            f"src: url('data:font/woff2;base64,{b64}') format('woff2'); font-display: swap; }}"
        )
    marker = "/* __INLINED_FONTS__ */"
    if marker not in html:
        raise SystemExit(f"Marker {marker!r} not found in {SRC}")
    bundled = html.replace(marker, "\n".join(font_css), 1)
    OUT.parent.mkdir(parents=True, exist_ok=True)
    OUT.write_text(bundled, encoding="utf-8")
    print(f"Wrote {OUT} ({OUT.stat().st_size / 1024:.1f} KiB, {len(font_css)} font faces inlined)")


if __name__ == "__main__":
    main()
