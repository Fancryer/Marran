# Documentation audit for `0.3.0.4`

Status: audit record, 2026-12-27.  This page records the classification of
every page under `docs/`, the overlaps found against the reference manual, and
the actions taken for `0.3.0.4`.  The reference manual chapters are normative;
the guide teaches, and the remaining companion pages have one distinct role
each.

## Classification

| Page | Role | Overlap and action |
|---|---|---|
| `docs/index.md` | site orientation | Links updated to the normative chapters, the release notes page and the remaining companions. |
| `docs/release-notes.md` | generated release notes | New page; includes `CHANGELOG.md` through a `pymdownx.snippets` include so the site and GitHub Releases share one source. |
| `docs/guide/01-installation.md` … `18-capstone.md` | normative guide | Kept.  Cross-references updated where they pointed at removed companion pages. |
| `docs/reference-manual/01-scope.md` … `15-index.md` | normative reference manual | Kept.  Chapter 10 and chapter 13 updated for `0.3.0.4`; chapter 3 is the single grammar reference. |
| `docs/reference-manual.md` | manual overview | Kept; related-pages list trimmed to pages with a distinct role. |
| `docs/names.md` | descriptive companion (naming conventions) | Kept as a short orientation note; status line now points at chapters 2 and 4 as normative. |
| `docs/morko.md` | descriptive guide (`morko`) | Kept; format links point at chapter 13. |
| `docs/limitations.md` | descriptive companion (limitations and deprecations) | Kept; includes the `0.3.0.4` migration note. |
| `docs/patterns.md` | historical/design note for `0.5` | Kept outside the navigation; design record, not a second reference. |
| `docs/todo.md` | working notes | Excluded from the site; updated for the `length`/`size` and protocol decisions. |
| `docs/syntax.md` | duplicate syntax reference | Removed; covered by chapters 2 (lexical) and 3 (grammar). |
| `docs/names.md` overlap in `docs/syntax.md` | — | Removed with `syntax.md`; `names.md` keeps only the conventions note. |
| `docs/stdlib.md` | near-verbatim copy of chapter 10 | Removed; links point at chapter 10. |
| `docs/cli.md` | near-verbatim copy of chapter 12 | Removed; links and anchors point at chapter 12. |
| `docs/errors.md` | near-verbatim copy of chapter 11 | Removed; foreign-diagnostics text is already in chapter 11 §11.5; links point at chapter 11. |
| `docs/av-profile.md` | duplicate Av profile specification | Removed; chapter 13 §13.1 is normative. |
| `docs/ilyn-schema.md` | duplicate `ilyn` schema specification | Removed; chapter 13 §13.2 is normative. |
| `docs/morko-formats.md` | duplicate package format specification | Removed; chapter 13 §13.4 is normative. |

## Dead links and navigation

After the removals, every relative Markdown link in `docs/` resolves to an
existing file.  `mkdocs.yml` lists only existing pages, adds **Release notes**
next to Home, and keeps `patterns.md` outside the navigation as a design note.
The docs workflow now also runs when `CHANGELOG.md` changes, because the
release-notes page includes it.  `edit_uri` still points at the repository's
`docs/` directory and needed no change.

## Boundary statement

The guide is the ordered introduction and links to the manual for rules.  The
reference manual is the normative specification of the language, formats and
tools.  Companion pages state their role in their status paragraph; none is a
second specification of a chapter.  The release notes page is generated from
the changelog, not maintained separately.
