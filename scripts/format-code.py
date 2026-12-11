#!/usr/bin/env python3
"""Auto-formatter and format verifier for cdd-cobol.

@file format-code.py
@module cdd_cobol_format_code
@brief Deterministically formats (--fix) or verifies (--check) COBOL, Shell,
Python, JSON, Makefile, YAML, Markdown, and dotfile sources while preserving
byte-exact golden test fixtures under tests/fixtures/.
"""

from __future__ import annotations

import argparse
import enum
import json
import pathlib
import re
import subprocess
import sys
from typing import List, Optional, Sequence, Tuple

LF = chr(10)
CR = chr(13)
CRLF = CR + LF
TAB = chr(9)
NUL = bytes([0])


class FormatToolError(enum.IntEnum):
    """Single unified error enum for format-code.py exit statuses."""

    OK = 0
    CHECK_OR_VALIDATION_FAILED = 1


IGNORED_TOP_DIRS = frozenset(
    {
        ".git",
        "bin",
        "build",
        "dist",
        "out",
        "pkg",
        "release",
        "release-assets",
        "stage",
        "target",
        "__pycache__",
        ".mypy_cache",
        ".pytest_cache",
        ".ruff_cache",
        ".pre-commit-cache",
    }
)

COBOL_SUFFIXES = frozenset(
    {".cbl", ".cob", ".CBL", ".COB", ".cpy", ".CPY", ".pco", ".sqb"}
)
COPYBOOK_SUFFIXES = frozenset({".cpy", ".CPY"})
MAKEFILE_NAMES = frozenset({"Makefile", "GNUmakefile", "makefile"})
MARKDOWN_SUFFIXES = frozenset({".md", ".markdown"})
FOUR_SPACE_SUFFIXES = frozenset({".sh", ".bash", ".zsh", ".py"})
FIXTURE_STREAM_SUFFIXES = frozenset({".stdin", ".stdout", ".stderr", ".crlf"})

BINARY_SUFFIXES = frozenset(
    {
        ".a",
        ".o",
        ".obj",
        ".lo",
        ".so",
        ".dylib",
        ".dll",
        ".exe",
        ".lib",
        ".mod",
        ".int",
        ".gnt",
        ".idy",
        ".pdb",
        ".pyc",
        ".gcno",
        ".gcda",
        ".tar",
        ".gz",
        ".tgz",
        ".bz2",
        ".xz",
        ".zst",
        ".zip",
        ".7z",
        ".png",
        ".jpg",
        ".jpeg",
        ".gif",
        ".webp",
        ".ico",
        ".pdf",
    }
)

LEVEL_COLUMNS = {
    "01": 8,
    "05": 12,
    "10": 16,
    "15": 20,
    "20": 24,
    "25": 28,
    "66": 8,
    "77": 8,
}

AREA_A_DIVISIONS = (
    "IDENTIFICATION DIVISION",
    "ID DIVISION",
    "ENVIRONMENT DIVISION",
    "DATA DIVISION",
    "PROCEDURE DIVISION",
)

AREA_A_SECTIONS = (
    "CONFIGURATION SECTION.",
    "INPUT-OUTPUT SECTION.",
    "FILE SECTION.",
    "WORKING-STORAGE SECTION.",
    "LOCAL-STORAGE SECTION.",
    "LINKAGE SECTION.",
)

LEVEL_RE = re.compile("^(01|05|10|15|20|25|66|77|88)[ ]+")


def repo_root() -> pathlib.Path:
    """Return the absolute root directory of the repository.

    Returns:
        Resolved repository root directory path.
    """
    return pathlib.Path(__file__).resolve().parent.parent


def is_ignored_rel_path(rel_path: pathlib.Path) -> bool:
    """Check whether a repository-relative path should be skipped.

    Args:
        rel_path: Candidate repository-relative file path.

    Returns:
        True if the file resides in an ignored directory, is a coverage DB, or
        has a binary extension; False otherwise.
    """
    if not rel_path.parts or any(part in IGNORED_TOP_DIRS for part in rel_path.parts):
        return True
    name = rel_path.name
    if name == ".coverage" or name.startswith(".coverage."):
        return True
    return rel_path.suffix.lower() in BINARY_SUFFIXES


def is_fixture_path(rel_path: pathlib.Path) -> bool:
    """Check whether a path is a byte-exact test fixture or raw stdio stream.

    Args:
        rel_path: Repository-relative file path.

    Returns:
        True if `rel_path` is under `tests/fixtures/` or has a stream suffix.
    """
    return (
        rel_path.parts[:2] == ("tests", "fixtures")
        or rel_path.suffix in FIXTURE_STREAM_SUFFIXES
    )


def is_makefile_path(rel_path: pathlib.Path) -> bool:
    """Check whether a path is a GNU Make file requiring TAB recipes.

    Args:
        rel_path: Repository-relative file path.

    Returns:
        True if `rel_path` is named Makefile/GNUmakefile/makefile or `*.mk`.
    """
    return rel_path.name in MAKEFILE_NAMES or rel_path.suffix == ".mk"


def discover_files(root: pathlib.Path, explicit: Sequence[str]) -> List[pathlib.Path]:
    """Discover sorted repository-relative text files to format or check.

    Args:
        root: Repository root directory.
        explicit: Optional user-supplied file paths; empty means full repo scan.

    Returns:
        Sorted deduplicated list of repository-relative file paths.
    """
    if explicit:
        found: List[pathlib.Path] = []
        resolved_root = root.resolve()
        for raw in explicit:
            candidate = pathlib.Path(raw)
            abs_p = candidate if candidate.is_absolute() else (root / candidate)
            if abs_p.is_file():
                try:
                    rel = abs_p.resolve().relative_to(resolved_root)
                except ValueError:
                    continue
                if not is_ignored_rel_path(rel):
                    found.append(rel)
        return sorted(set(found))

    try:
        out = subprocess.check_output(
            ["git", "ls-files", "-z", "--cached", "--others", "--exclude-standard"],
            cwd=str(root),
            stderr=subprocess.DEVNULL,
        )
        rels: List[pathlib.Path] = []
        for item in out.split(NUL):
            if not item:
                continue
            rel = pathlib.Path(item.decode("utf-8"))
            if not is_ignored_rel_path(rel) and (root / rel).is_file():
                rels.append(rel)
        if rels:
            return sorted(set(rels))
    except (OSError, subprocess.SubprocessError):
        pass

    fallback: List[pathlib.Path] = []
    for p in root.rglob("*"):
        if p.is_file():
            rel = p.relative_to(root)
            if not is_ignored_rel_path(rel):
                fallback.append(rel)
    return sorted(set(fallback))


def normalize_newlines(text: str) -> str:
    """Convert CRLF and lone CR line endings to canonical LF.

    Args:
        text: Input string with arbitrary line endings.

    Returns:
        Normalized string containing only LF line separators.
    """
    return text.replace(CRLF, LF).replace(CR, LF)


def finalize_eof(lines: List[str]) -> str:
    """Join lines with LF and ensure a single trailing LF when non-empty.

    Args:
        lines: Sequence of line strings without trailing newline characters.

    Returns:
        Canonical file body string (empty string if all lines are blank).
    """
    trimmed = list(lines)
    while trimmed and trimmed[-1] == "":
        trimmed.pop()
    if not trimmed:
        return ""
    return LF.join(trimmed) + LF


def format_cobol_text(text: str, is_copybook: bool) -> str:
    """Format fixed-format ANSI COBOL-85 source or copybook content.

    Args:
        text: Raw COBOL or copybook source text.
        is_copybook: True when formatting a `.cpy`/`.CPY` copybook fragment.

    Returns:
        Canonical fixed-format COBOL text preserving indicator/sequence columns.
    """
    norm = normalize_newlines(text)
    in_data_div = is_copybook
    parent_data_col = 8
    out_lines: List[str] = []

    for raw_line in norm.split(LF):
        expanded = raw_line.expandtabs(4).rstrip(" ")
        if expanded == "":
            out_lines.append("")
            continue

        if len(expanded) < 7:
            out_lines.append(expanded)
            continue

        seq = expanded[:6]
        ind = expanded[6]
        rest = expanded[7:]

        if seq == "      " and ind == "d":
            ind = "D"

        if ind in ("*", "/", "-"):
            out_lines.append(seq + ind + rest)
            continue

        if seq == "      " and ind in (" ", "D"):
            stripped = rest.lstrip(" ")
            upper = stripped.upper()

            if any(upper.startswith(div) for div in AREA_A_DIVISIONS):
                if upper.startswith("DATA DIVISION"):
                    in_data_div = True
                    parent_data_col = 8
                elif upper.startswith("PROCEDURE DIVISION"):
                    in_data_div = False
                candidate = seq + ind + stripped
                if len(candidate) <= 72:
                    out_lines.append(candidate)
                    continue

            if upper in AREA_A_SECTIONS:
                if upper in (
                    "FILE SECTION.",
                    "WORKING-STORAGE SECTION.",
                    "LOCAL-STORAGE SECTION.",
                    "LINKAGE SECTION.",
                ):
                    in_data_div = True
                    parent_data_col = 8
                out_lines.append(seq + ind + stripped)
                continue

            if in_data_div:
                m_lvl = LEVEL_RE.match(stripped)
                if m_lvl is not None:
                    lvl = m_lvl.group(1)
                    if lvl == "88":
                        target_col = max(12, parent_data_col + 4)
                    else:
                        target_col = LEVEL_COLUMNS[lvl]
                        if lvl != "66":
                            parent_data_col = target_col
                    pad = " " * (target_col - 8)
                    candidate = seq + ind + pad + stripped
                    if len(candidate) <= 72:
                        out_lines.append(candidate)
                        continue

        out_lines.append(seq + ind + rest)

    return finalize_eof(out_lines)


def format_makefile_text(text: str) -> str:
    """Format Makefile content while preserving literal TAB recipe prefixes.

    Args:
        text: Raw Makefile text.

    Returns:
        Canonical Makefile text with trailing spaces/tabs removed per line.
    """
    norm = normalize_newlines(text)
    out_lines = [line.rstrip(" " + TAB) for line in norm.split(LF)]
    return finalize_eof(out_lines)


def format_markdown_text(text: str) -> str:
    """Format Markdown content while preserving intentional two-space breaks.

    Args:
        text: Raw Markdown text.

    Returns:
        Canonical Markdown text.
    """
    norm = normalize_newlines(text)
    out_lines: List[str] = []
    for raw_line in norm.split(LF):
        expanded = raw_line.expandtabs(2)
        core = expanded.rstrip(" ")
        trailing_spaces = len(expanded) - len(core)
        if core and trailing_spaces == 2:
            out_lines.append(core + "  ")
        else:
            out_lines.append(core)
    return finalize_eof(out_lines)


def format_generic_text(text: str, tab_width: int) -> str:
    """Normalize LF, expand TABs, trim trailing whitespace, and finalize EOF.

    Args:
        text: Raw text file content.
        tab_width: Space count per expanded TAB stop.

    Returns:
        Canonical formatted text.
    """
    norm = normalize_newlines(text)
    out_lines = [line.expandtabs(tab_width).rstrip(" ") for line in norm.split(LF)]
    return finalize_eof(out_lines)


def compute_formatted(
    rel_path: pathlib.Path, raw_bytes: bytes
) -> Tuple[Optional[bytes], List[str]]:
    """Compute canonical formatted bytes and collect validation diagnostics.

    Args:
        rel_path: Repository-relative path determining formatting grammar.
        raw_bytes: Original raw bytes read from disk.

    Returns:
        Tuple of `(formatted_bytes_or_none, validation_error_messages)`.
    """
    errors: List[str] = []
    try:
        text = raw_bytes.decode("utf-8")
    except UnicodeDecodeError:
        errors.append(f"{rel_path}: invalid UTF-8 byte sequence")
        return None, errors

    if is_fixture_path(rel_path):
        if rel_path.suffix == ".json":
            try:
                json.loads(text)
            except ValueError as exc:
                errors.append(f"{rel_path}: invalid JSON ({exc})")
        return raw_bytes, errors

    if rel_path.suffix in COBOL_SUFFIXES:
        formatted = format_cobol_text(text, rel_path.suffix in COPYBOOK_SUFFIXES)
        for lineno, line in enumerate(formatted.splitlines(), 1):
            if len(line) > 72 and line[6] not in ("*", "/"):
                errors.append(
                    f"{rel_path}:{lineno}: COBOL code exceeds column 72 (len={len(line)})"
                )
        return formatted.encode("utf-8"), errors

    if rel_path.suffix == ".json":
        try:
            parsed = json.loads(text)
        except ValueError as exc:
            errors.append(f"{rel_path}: invalid JSON ({exc})")
            return None, errors
        formatted = json.dumps(parsed, indent=2, ensure_ascii=False) + LF
        return formatted.encode("utf-8"), errors

    if is_makefile_path(rel_path):
        formatted = format_makefile_text(text)
        return formatted.encode("utf-8"), errors

    if rel_path.suffix in MARKDOWN_SUFFIXES:
        formatted = format_markdown_text(text)
        return formatted.encode("utf-8"), errors

    tab_size = 4 if rel_path.suffix in FOUR_SPACE_SUFFIXES else 2
    formatted = format_generic_text(text, tab_size)
    return formatted.encode("utf-8"), errors


def run_formatter(
    mode_fix: bool,
    explicit_files: Sequence[str],
    root: Optional[pathlib.Path] = None,
) -> FormatToolError:
    """Execute `--fix` or `--check` across discovered repository files.

    Args:
        mode_fix: True to write formatted changes in-place; False to check only.
        explicit_files: Explicit file arguments, or empty sequence for full scan.
        root: Optional repository root override (defaults to `repo_root()`).

    Returns:
        `FormatToolError.OK` on clean completion, else `CHECK_OR_VALIDATION_FAILED`.
    """
    active_root = repo_root() if root is None else root
    files = discover_files(active_root, explicit_files)

    modified: List[pathlib.Path] = []
    unformatted: List[pathlib.Path] = []
    hard_errors: List[str] = []

    for rel_path in files:
        abs_path = active_root / rel_path
        raw_bytes = abs_path.read_bytes()
        formatted_bytes, errs = compute_formatted(rel_path, raw_bytes)
        hard_errors.extend(errs)
        if formatted_bytes is None:
            continue

        if formatted_bytes != raw_bytes:
            if mode_fix:
                abs_path.write_bytes(formatted_bytes)
                modified.append(rel_path)
            else:
                unformatted.append(rel_path)

    if mode_fix:
        for rel_path in modified:
            print(f"[FMT-FIX] Formatted {rel_path}")
        if hard_errors:
            for err in hard_errors:
                print(f"ERROR: {err}", file=sys.stderr)
            return FormatToolError.CHECK_OR_VALIDATION_FAILED
        print(
            f"[OK] Format fix complete ({len(modified)} updated, {len(files)} inspected)."
        )
        return FormatToolError.OK

    for rel_path in unformatted:
        print(
            f"ERROR: {rel_path}: file is not formatted (run `make fmt`)",
            file=sys.stderr,
        )
    for err in hard_errors:
        print(f"ERROR: {err}", file=sys.stderr)

    if unformatted or hard_errors:
        return FormatToolError.CHECK_OR_VALIDATION_FAILED

    print(f"[OK] Format check passed across {len(files)} file(s).")
    return FormatToolError.OK


def parse_args(argv: Sequence[str]) -> argparse.Namespace:
    """Parse CLI arguments for `format-code.py`.

    Args:
        argv: Command-line argument sequence excluding program name.

    Returns:
        Parsed `argparse.Namespace` with `fix`, `check`, and `files` attributes.
    """
    parser = argparse.ArgumentParser(
        description="Auto-format (--fix) or verify formatting (--check) for cdd-cobol."
    )
    group = parser.add_mutually_exclusive_group(required=True)
    group.add_argument(
        "--fix",
        action="store_true",
        help="Automatically format files in-place.",
    )
    group.add_argument(
        "--check",
        action="store_true",
        help="Check formatting without modifying files; exit non-zero on drift.",
    )
    parser.add_argument(
        "files",
        nargs="*",
        help="Optional explicit file paths (defaults to all repository files).",
    )
    return parser.parse_args(argv)


def main(argv: Optional[Sequence[str]] = None) -> int:
    """Run CLI entry point and return integer process exit code.

    Args:
        argv: Optional argument list override; defaults to `sys.argv[1:]`.

    Returns:
        Integer exit status derived from `FormatToolError`.
    """
    args = parse_args(sys.argv[1:] if argv is None else argv)
    return int(run_formatter(mode_fix=args.fix, explicit_files=args.files))


if __name__ == "__main__":
    sys.exit(main())
