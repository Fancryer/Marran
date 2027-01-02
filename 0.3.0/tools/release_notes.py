#!/usr/bin/env python3
"""Build docs/release-notes.md from CHANGELOG.md.

The site and the GitHub release pages share CHANGELOG.md as their source.  The
GitHub workflow extracts one section for a release; this script turns the whole
file into the site page.  Run it after editing CHANGELOG.md; ``--check``
verifies that the checked-in page is current.
"""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHANGELOG = ROOT / "CHANGELOG.md"
OUTPUT = ROOT / "docs" / "release-notes.md"

HEADER = """# Release notes

This page is generated from [`CHANGELOG.md`](https://github.com/Fancryer/Marran/blob/0.3/CHANGELOG.md)
by `docs/tools/release_notes.py`, so the site and the GitHub release pages share
one source.  Each release heading below corresponds to one published release.

"""


def render() -> str:
    text = CHANGELOG.read_text(encoding="utf-8")
    match = re.search(r"^## ", text, re.MULTILINE)
    if match is None:
        raise SystemExit("CHANGELOG.md has no release headings")
    body = text[match.start():]
    # The page lives under docs/, so repository-relative links from the
    # changelog point one directory too high.
    body = body.replace("](docs/", "](")
    return HEADER + body.rstrip() + "\n"


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true",
                        help="fail if docs/release-notes.md is stale")
    args = parser.parse_args()
    expected = render()
    if args.check:
        current = OUTPUT.read_text(encoding="utf-8") if OUTPUT.exists() else ""
        if current != expected:
            print("docs/release-notes.md is stale; run docs/tools/release_notes.py",
                  file=sys.stderr)
            return 1
        return 0
    OUTPUT.write_text(expected, encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
