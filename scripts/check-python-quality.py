#!/usr/bin/env python3
"""Enforce 100% Python doc/type/lint quality gates and function coverage.

@file check-python-quality.py
@module cdd_cobol_check_python_quality
@brief Self-contained AST verifier enforcing 100% Python documentation coverage
(file, module, class, function, argument, return), explicit type annotations,
JSON/YAML repository configuration validity, root Markdown link/anchor/CI-badge
integrity, Ruff/mypy checks, and 100% Python function/line/branch test coverage.
"""

from __future__ import annotations

import argparse
import ast
import enum
import importlib
import json
import pathlib
import py_compile
import re
import shutil
import subprocess
import sys
from typing import Callable, Dict, List, Optional, Sequence, Set, Tuple, Union

FuncNode = Union[ast.FunctionDef, ast.AsyncFunctionDef]


class PythonQualityError(enum.IntEnum):
    """Single unified error enum for check-python-quality.py gates."""

    OK = 0
    DOC_OR_TYPE_AST_FAILED = 1
    CONFIG_VALIDATION_FAILED = 2
    RUFF_LINT_FAILED = 3
    MYPY_TYPE_FAILED = 4
    FN_COVERAGE_FAILED = 5
    MARKDOWN_DOCS_FAILED = 6


ROOT_MARKDOWN_FILES: Tuple[str, ...] = (
    "README.md",
    "ARCHITECTURE.md",
    "USAGE.md",
)

README_CI_BADGE: str = (
    "[![CI & Release]"
    "(https://github.com/SamuelMarks/cdd-cobol/actions/workflows/ci.yml/badge.svg)]"
    "(https://github.com/SamuelMarks/cdd-cobol/actions/workflows/ci.yml)"
)


IGNORED_DIRS = frozenset(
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


def repo_root() -> pathlib.Path:
    """Return the absolute root directory of the repository.

    Returns:
        Resolved repository root directory path.
    """
    return pathlib.Path(__file__).resolve().parent.parent


def collect_python_files(root: pathlib.Path) -> List[pathlib.Path]:
    """Collect all Python files under `scripts/` and `tests/python/`.

    Args:
        root: Repository root directory.

    Returns:
        Sorted list of Python source file paths.
    """
    found: List[pathlib.Path] = []
    for sub in ("scripts", "tests/python"):
        base = root / sub
        if not base.is_dir():
            continue
        for p in sorted(base.rglob("*.py")):
            if IGNORED_DIRS.isdisjoint(p.relative_to(root).parts):
                found.append(p)
    return found


def formal_parameters(node: FuncNode) -> List[ast.arg]:
    """Return formal `ast.arg` nodes excluding `self` and `cls`.

    Args:
        node: AST function or async function definition node.

    Returns:
        Ordered list of formal `ast.arg` parameter nodes requiring docs/types.
    """
    raw: List[ast.arg] = list(node.args.posonlyargs) + list(node.args.args)
    if node.args.vararg is not None:
        raw.append(node.args.vararg)
    raw.extend(node.args.kwonlyargs)
    if node.args.kwarg is not None:
        raw.append(node.args.kwarg)
    return [arg for arg in raw if arg.arg not in ("self", "cls")]


def param_is_documented(docstring: str, param_name: str) -> bool:
    """Check whether `param_name` is documented inside `docstring`.

    Args:
        docstring: Function or method docstring text.
        param_name: Formal parameter identifier.

    Returns:
        True if `param_name` appears in an `Args:` entry or `:param`/`@param`.
    """
    escaped = re.escape(param_name)
    patterns = (
        rf"(?m)^[ \t]*\*{{0,2}}{escaped}[ \t]*(?:\([^)]*\))?[ \t]*:",
        rf":param[ \t]+{escaped}\b",
        rf"@param(?:\[[a-z,]+\])?[ \t]+{escaped}\b",
    )
    for pat in patterns:
        if re.search(pat, docstring) is not None:
            return True
    return False


def return_needs_doc(node: FuncNode) -> bool:
    """Determine whether `node` has a non-None return type requiring `Returns:`.

    Args:
        node: AST function or async function definition node.

    Returns:
        True when `node.returns` is present and is not `None`.
    """
    if node.returns is None:
        return False
    return not (isinstance(node.returns, ast.Constant) and node.returns.value is None)


def audit_python_ast(root: pathlib.Path) -> Tuple[PythonQualityError, int, int]:
    """Verify 100% Python doc coverage and explicit type annotations via AST.

    Args:
        root: Repository root directory.

    Returns:
        Tuple of `(PythonQualityError, file_count, documented_item_count)`.
    """
    py_files = collect_python_files(root)
    errors: List[str] = []
    items = 0

    for py_path in py_files:
        rel = py_path.relative_to(root).as_posix()
        try:
            py_compile.compile(str(py_path), doraise=True)
            source = py_path.read_text(encoding="utf-8")
            tree = ast.parse(source, filename=rel)
        except (SyntaxError, py_compile.PyCompileError, OSError) as exc:
            errors.append(f"{rel}: syntax/compile error: {exc}")
            continue

        items += 2
        mod_doc = ast.get_docstring(tree)
        if not mod_doc:
            errors.append(f"{rel}:1: missing file/module docstring")
        else:
            for tag in ("@file", "@module", "@brief"):
                if tag not in mod_doc:
                    errors.append(f"{rel}:1: module docstring missing '{tag}' tag")

        for node in ast.walk(tree):
            if isinstance(node, ast.ClassDef):
                items += 1
                if not ast.get_docstring(node):
                    errors.append(
                        f"{rel}:{node.lineno}: missing class docstring on '{node.name}'"
                    )
            elif isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
                items += 1
                fn_doc = ast.get_docstring(node)
                if not fn_doc:
                    errors.append(
                        f"{rel}:{node.lineno}: missing function docstring on '{node.name}'"
                    )
                if node.returns is None:
                    errors.append(
                        f"{rel}:{node.lineno}: missing return type annotation on '{node.name}'"
                    )
                elif fn_doc and return_needs_doc(node):
                    if "Returns:" not in fn_doc and "@return" not in fn_doc:
                        errors.append(
                            f"{rel}:{node.lineno}: missing Returns documentation on '{node.name}'"
                        )
                for arg in formal_parameters(node):
                    items += 1
                    if arg.annotation is None:
                        errors.append(
                            f"{rel}:{arg.lineno}: missing type annotation for arg '{arg.arg}' in '{node.name}'"
                        )
                    if not fn_doc or not param_is_documented(fn_doc, arg.arg):
                        errors.append(
                            f"{rel}:{node.lineno}: undocumented arg '{arg.arg}' in '{node.name}'"
                        )

    if errors:
        for err in errors:
            print(f"ERROR: {err}", file=sys.stderr)
        return PythonQualityError.DOC_OR_TYPE_AST_FAILED, len(py_files), items

    print(
        f"[PY-DOC-CHECK] Files: {len(py_files)} Items: {items} (100.00% Python doc & annotation coverage)"
    )
    return PythonQualityError.OK, len(py_files), items


def validate_configs(root: pathlib.Path) -> PythonQualityError:
    """Validate all non-ignored JSON and YAML files under `root`.

    Args:
        root: Repository root directory.

    Returns:
        `PythonQualityError.OK` if all files parse cleanly, else
        `CONFIG_VALIDATION_FAILED`.
    """
    json_count = 0
    yaml_files: List[pathlib.Path] = []
    errors: List[str] = []

    for p in sorted(root.rglob("*")):
        if not p.is_file():
            continue
        rel = p.relative_to(root)
        if not IGNORED_DIRS.isdisjoint(rel.parts):
            continue
        if rel.suffix == ".json":
            try:
                json.loads(p.read_text(encoding="utf-8"))
                json_count += 1
            except (ValueError, OSError) as exc:
                errors.append(f"{rel}: invalid JSON ({exc})")
        elif rel.suffix in (".yml", ".yaml"):
            yaml_files.append(p)

    yaml_validated = 0
    safe_load: Optional[Callable[[str], object]]
    try:
        yaml_mod = importlib.import_module("yaml")
        safe_load = yaml_mod.safe_load
    except (ImportError, AttributeError):
        safe_load = None

    if safe_load is not None:
        for yp in yaml_files:
            rel = yp.relative_to(root)
            try:
                safe_load(yp.read_text(encoding="utf-8"))
                yaml_validated += 1
            except Exception as exc:
                errors.append(f"{rel}: invalid YAML ({exc})")

    if errors:
        for err in errors:
            print(f"ERROR: {err}", file=sys.stderr)
        return PythonQualityError.CONFIG_VALIDATION_FAILED

    if safe_load is not None:
        print(
            f"[OK] Validated {json_count} JSON file(s) and {yaml_validated} YAML file(s)."
        )
    else:
        print(f"[OK] Validated {json_count} JSON file(s).")
    return PythonQualityError.OK


def gh_slug(text: str) -> str:
    """Compute a GitHub-compatible Markdown heading anchor slug.

    Args:
        text: Raw Markdown heading text without leading `#` markers.

    Returns:
        Lowercase hyphenated GitHub heading slug.
    """
    cleaned = re.sub(r"`", "", text.strip())
    cleaned = re.sub(r"\[([^\]]+)\]\([^)]+\)", r"\1", cleaned).lower()
    cleaned = re.sub(r"[^\w\s-]", "", cleaned)
    return re.sub(r" ", "-", cleaned)


def verify_markdown_docs(root: pathlib.Path) -> PythonQualityError:
    """Verify root Markdown files, CI badge, code fences, links, and anchors.

    Args:
        root: Repository root directory.

    Returns:
        `PythonQualityError.OK` when all root Markdown checks pass, else
        `PythonQualityError.MARKDOWN_DOCS_FAILED`.
    """
    errors: List[str] = []
    for fname in ROOT_MARKDOWN_FILES:
        fpath = root / fname
        if not fpath.is_file():
            errors.append(f"{fname}: missing root documentation file")
            continue
        content = fpath.read_text(encoding="utf-8")
        if fname == "README.md" and README_CI_BADGE not in content:
            errors.append(f"{fname}: missing CI & Release workflow badge")
        lines = content.splitlines()
        slugs: Set[str] = set()
        in_code = False
        for line in lines:
            if line.strip().startswith("```"):
                in_code = not in_code
                continue
            if not in_code:
                heading = re.match(r"^#{1,6}\s+(.+)$", line)
                if heading is not None:
                    slugs.add(gh_slug(heading.group(1)))
        if in_code:
            errors.append(f"{fname}: unclosed fenced code block")
        in_code = False
        for idx, line in enumerate(lines, 1):
            if line.strip().startswith("```"):
                in_code = not in_code
                continue
            if in_code:
                continue
            for match in re.finditer(r"!?\[([^\]]*)\]\(([^)]+)\)", line):
                target = match.group(2).strip()
                if target.startswith(("http://", "https://", "mailto:")):
                    continue
                if target.startswith("#"):
                    if target[1:] not in slugs:
                        errors.append(f"{fname}:{idx}: broken anchor {target}")
                else:
                    path_part = target.partition("#")[0]
                    if not (root / path_part).exists():
                        errors.append(f"{fname}:{idx}: missing path {target}")
    if errors:
        for err in errors:
            print(f"ERROR: {err}", file=sys.stderr)
        return PythonQualityError.MARKDOWN_DOCS_FAILED
    print(
        f"[OK] Verified Markdown links, anchors, and CI badge across {len(ROOT_MARKDOWN_FILES)} file(s)."
    )
    return PythonQualityError.OK


def run_external_python_linters(root: pathlib.Path) -> PythonQualityError:
    """Run Ruff and strict mypy across Python directories when installed.

    Args:
        root: Repository root directory.

    Returns:
        `PythonQualityError.OK` on success, or `RUFF_LINT_FAILED` /
        `MYPY_TYPE_FAILED` on tool failure.
    """
    targets = [sub for sub in ("scripts", "tests/python") if (root / sub).is_dir()]
    if not targets:
        return PythonQualityError.OK

    ruff_bin = shutil.which("ruff")
    if ruff_bin is not None:
        chk = subprocess.run(
            [
                ruff_bin,
                "check",
                "--select=E,F,W,I,B",
                "--ignore=E501",
                *targets,
            ],
            cwd=str(root),
            check=False,
        )
        if chk.returncode != 0:
            return PythonQualityError.RUFF_LINT_FAILED
        fmt = subprocess.run(
            [ruff_bin, "format", "--check", *targets],
            cwd=str(root),
            check=False,
        )
        if fmt.returncode != 0:
            return PythonQualityError.RUFF_LINT_FAILED
        print(f"[OK] Ruff lint & format verified on {', '.join(targets)}.")

    mypy_bin = shutil.which("mypy")
    if mypy_bin is not None:
        mp = subprocess.run(
            [mypy_bin, "--strict", *targets],
            cwd=str(root),
            check=False,
        )
        if mp.returncode != 0:
            return PythonQualityError.MYPY_TYPE_FAILED
        print(f"[OK] mypy --strict verified on {', '.join(targets)}.")

    return PythonQualityError.OK


def first_executable_body_line(node: FuncNode) -> Optional[int]:
    """Return the line number of the first non-docstring statement in `node`.

    Args:
        node: AST function or async function definition node.

    Returns:
        1-based line number of the first executable body statement, or None if
        the body consists solely of a docstring literal.
    """
    body = node.body
    start_idx = 0
    if (
        body
        and isinstance(body[0], ast.Expr)
        and isinstance(body[0].value, ast.Constant)
        and isinstance(body[0].value.value, str)
    ):
        start_idx = 1
    if start_idx >= len(body):
        return None
    return body[start_idx].lineno


def verify_function_coverage(
    root: pathlib.Path, pycov_json_path: pathlib.Path
) -> PythonQualityError:
    """Verify 100% Python function, line, and branch coverage from JSON report.

    Args:
        root: Repository root directory.
        pycov_json_path: Path to `coverage json` output file.

    Returns:
        `PythonQualityError.OK` if 100% of functions, lines, and branches were
        hit; otherwise `FN_COVERAGE_FAILED`.
    """
    if not pycov_json_path.is_file():
        print(f"ERROR: missing coverage JSON {pycov_json_path}", file=sys.stderr)
        return PythonQualityError.FN_COVERAGE_FAILED

    try:
        payload = json.loads(pycov_json_path.read_text(encoding="utf-8"))
    except (ValueError, OSError) as exc:
        print(f"ERROR: invalid coverage JSON ({exc})", file=sys.stderr)
        return PythonQualityError.FN_COVERAGE_FAILED

    files_map: Dict[str, Set[int]] = {}
    raw_files = payload.get("files", {})
    for raw_key, entry in raw_files.items():
        norm_key = pathlib.Path(raw_key)
        abs_key = (norm_key if norm_key.is_absolute() else (root / norm_key)).resolve()
        files_map[str(abs_key)] = set(entry.get("executed_lines", []))

    totals = payload.get("totals", {})
    covered_lines = int(totals.get("covered_lines", 0))
    num_statements = int(totals.get("num_statements", 0))
    covered_branches = int(totals.get("covered_branches", 0))
    num_branches = int(totals.get("num_branches", 0))

    total_fns = 0
    hit_fns = 0
    misses: List[str] = []

    scripts_dir = root / "scripts"
    for py_path in sorted(scripts_dir.glob("*.py")) if scripts_dir.is_dir() else []:
        resolved = str(py_path.resolve())
        executed = files_map.get(resolved, set())
        rel = py_path.relative_to(root).as_posix()
        tree = ast.parse(py_path.read_text(encoding="utf-8"), filename=rel)
        for node in ast.walk(tree):
            if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
                stmt_line = first_executable_body_line(node)
                if stmt_line is None:
                    continue
                total_fns += 1
                if stmt_line in executed:
                    hit_fns += 1
                else:
                    misses.append(f"{rel}:{node.lineno}: unhit function '{node.name}'")

    if (
        misses
        or hit_fns != total_fns
        or covered_lines != num_statements
        or covered_branches != num_branches
    ):
        for miss in misses:
            print(f"ERROR: {miss}", file=sys.stderr)
        print(
            f"[PY-COV-CHECK] FAILED Functions: {hit_fns}/{total_fns} | "
            f"Lines: {covered_lines}/{num_statements} | "
            f"Branches: {covered_branches}/{num_branches}",
            file=sys.stderr,
        )
        return PythonQualityError.FN_COVERAGE_FAILED

    print(
        f"[PY-COV-CHECK] Functions: {hit_fns}/{total_fns} | "
        f"Lines: {covered_lines}/{num_statements} | "
        f"Branches: {covered_branches}/{num_branches} (100.00%)"
    )
    return PythonQualityError.OK


def parse_args(argv: Sequence[str]) -> argparse.Namespace:
    """Parse CLI arguments for `check-python-quality.py`.

    Args:
        argv: Command-line argument sequence excluding program name.

    Returns:
        Parsed `argparse.Namespace`.
    """
    parser = argparse.ArgumentParser(
        description="Enforce 100%% Python doc/type/lint gates and function coverage."
    )
    parser.add_argument(
        "--root",
        default=None,
        help="Optional repository root path override.",
    )
    parser.add_argument(
        "--verify-fn-coverage",
        default=None,
        help="Path to coverage.py JSON file to verify 100%% function/line/branch coverage.",
    )
    return parser.parse_args(argv)


def main(argv: Optional[Sequence[str]] = None) -> int:
    """Run CLI entry point and return integer process exit code.

    Args:
        argv: Optional argument sequence override; defaults to `sys.argv[1:]`.

    Returns:
        Integer exit status derived from `PythonQualityError`.
    """
    args = parse_args(sys.argv[1:] if argv is None else argv)
    active_root = pathlib.Path(args.root).resolve() if args.root else repo_root()

    if args.verify_fn_coverage is not None:
        cov_path = pathlib.Path(args.verify_fn_coverage)
        if not cov_path.is_absolute():
            cov_path = active_root / cov_path
        return int(verify_function_coverage(active_root, cov_path))

    ast_rc, _, _ = audit_python_ast(active_root)
    if ast_rc != PythonQualityError.OK:
        return int(ast_rc)

    cfg_rc = validate_configs(active_root)
    if cfg_rc != PythonQualityError.OK:
        return int(cfg_rc)

    md_rc = verify_markdown_docs(active_root)
    if md_rc != PythonQualityError.OK:
        return int(md_rc)

    lint_rc = run_external_python_linters(active_root)
    return int(lint_rc)


if __name__ == "__main__":
    sys.exit(main())
