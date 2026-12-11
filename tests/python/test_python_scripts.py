"""Unit tests enforcing 100% coverage across cdd-cobol Python scripts.

@file test_python_scripts.py
@module cdd_cobol_test_python_scripts
@brief Exercises 100% of functions, lines, and branches across
scripts/format-code.py, scripts/update-readme-shields.py, and
scripts/check-python-quality.py.
"""

from __future__ import annotations

import ast
import contextlib
import importlib.util
import io
import json
import os
import pathlib
import runpy
import subprocess
import sys
import tempfile
import types
import unittest
from typing import Optional
from unittest import mock

LF = chr(10)
CR = chr(13)
CRLF = CR + LF
TAB = chr(9)
NUL = bytes([0])
BAD_UTF8 = bytes([255, 254])

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent.parent


def load_script_module(module_name: str, rel_script_path: str) -> types.ModuleType:
    """Load a hyphenated Python script from `REPO_ROOT` as an imported module.

    Args:
        module_name: Synthetic `sys.modules` identifier.
        rel_script_path: Repository-relative path to the `.py` file.

    Returns:
        Loaded Python `ModuleType` instance.
    """
    script_path = REPO_ROOT / rel_script_path
    spec = importlib.util.spec_from_file_location(module_name, script_path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[module_name] = module
    spec.loader.exec_module(module)
    return module


FMT_MOD = load_script_module("cdd_fmt_mod", "scripts/format-code.py")
SHIELD_MOD = load_script_module("cdd_shield_mod", "scripts/update-readme-shields.py")
QUAL_MOD = load_script_module("cdd_qual_mod", "scripts/check-python-quality.py")


def make_completed(
    returncode: int = 0, stdout: str = "", stderr: str = ""
) -> subprocess.CompletedProcess[str]:
    """Construct a typed `CompletedProcess[str]` stub for subprocess mocks.

    Args:
        returncode: Simulated child exit code.
        stdout: Simulated standard output string.
        stderr: Simulated standard error string.

    Returns:
        Populated `subprocess.CompletedProcess[str]` instance.
    """
    return subprocess.CompletedProcess(
        args=["stub"], returncode=returncode, stdout=stdout, stderr=stderr
    )


class TestFormatCodeScript(unittest.TestCase):
    """Tests covering 100% of `scripts/format-code.py`."""

    def test_path_predicates_and_repo_root(self) -> None:
        """Verify `repo_root`, `is_ignored_rel_path`, `is_fixture_path`, and `is_makefile_path`."""
        self.assertEqual(FMT_MOD.repo_root(), REPO_ROOT)
        self.assertTrue(FMT_MOD.is_ignored_rel_path(pathlib.Path("")))
        self.assertTrue(FMT_MOD.is_ignored_rel_path(pathlib.Path("build/out.cbl")))
        self.assertTrue(FMT_MOD.is_ignored_rel_path(pathlib.Path(".coverage")))
        self.assertTrue(FMT_MOD.is_ignored_rel_path(pathlib.Path(".coverage.1")))
        self.assertTrue(FMT_MOD.is_ignored_rel_path(pathlib.Path("src/lib.o")))
        self.assertFalse(FMT_MOD.is_ignored_rel_path(pathlib.Path("src/CDDAREN.cbl")))

        self.assertTrue(
            FMT_MOD.is_fixture_path(pathlib.Path("tests/fixtures/cobol85/fixture.cpy"))
        )
        self.assertTrue(FMT_MOD.is_fixture_path(pathlib.Path("tests/TIO.stdin")))
        self.assertFalse(FMT_MOD.is_fixture_path(pathlib.Path("src/CDDAREN.cbl")))

        self.assertTrue(FMT_MOD.is_makefile_path(pathlib.Path("Makefile")))
        self.assertTrue(FMT_MOD.is_makefile_path(pathlib.Path("rules.mk")))
        self.assertFalse(FMT_MOD.is_makefile_path(pathlib.Path("README.md")))

    def test_discover_files_all_modes(self) -> None:
        """Verify explicit file discovery, git ls-files, empty git output, and rglob fallback."""
        with tempfile.TemporaryDirectory() as tmp, tempfile.TemporaryDirectory() as ext:
            root = pathlib.Path(tmp)
            outside = pathlib.Path(ext) / "outside.txt"
            outside.write_text("hi" + LF, encoding="utf-8")
            (root / "src").mkdir()
            (root / "build").mkdir()
            valid = root / "src" / "a.cbl"
            valid.write_text("       ID DIVISION." + LF, encoding="utf-8")
            ignored = root / "build" / "skip.cbl"
            ignored.write_text("skip" + LF, encoding="utf-8")
            (root / ".coverage").write_bytes(b"sqlite")

            explicit = FMT_MOD.discover_files(
                root,
                [
                    "src/a.cbl",
                    str(valid),
                    str(outside),
                    "missing.cbl",
                    "build/skip.cbl",
                ],
            )
            self.assertEqual(explicit, [pathlib.Path("src/a.cbl")])

            git_bytes = (
                b"src/a.cbl" + NUL + NUL + b"build/skip.cbl" + NUL + b"gone.cbl" + NUL
            )
            with mock.patch.object(subprocess, "check_output", return_value=git_bytes):
                via_git = FMT_MOD.discover_files(root, [])
            self.assertEqual(via_git, [pathlib.Path("src/a.cbl")])

            with mock.patch.object(subprocess, "check_output", return_value=NUL):
                via_empty_git = FMT_MOD.discover_files(root, [])
            self.assertEqual(via_empty_git, [pathlib.Path("src/a.cbl")])

            with mock.patch.object(
                subprocess, "check_output", side_effect=OSError("no git")
            ):
                via_fallback = FMT_MOD.discover_files(root, [])
            self.assertEqual(via_fallback, [pathlib.Path("src/a.cbl")])

    def test_cobol_and_text_formatters(self) -> None:
        """Verify COBOL, copybook, Makefile, Markdown, and generic text formatters."""
        self.assertEqual(FMT_MOD.finalize_eof(["", ""]), "")
        self.assertEqual(
            FMT_MOD.normalize_newlines("a" + CRLF + "b" + CR + "c"),
            "a" + LF + "b" + LF + "c",
        )

        long_div = "      " + " " + "IDENTIFICATION DIVISION. " + ("X" * 60)
        long_lvl = "      " + " " + "05  VERY-LONG-FIELD " + ("X" * 60) + "."
        cobol_src = CRLF.join(
            [
                "",
                "0001",
                "      d    DISPLAY 'DBG'",
                "000100d    DISPLAY 'SEQ-D'",
                "      * Comment line",
                "      / Eject line",
                "      -    'CONT'",
                "      !bad-indicator",
                "           IDENTIFICATION DIVISION.",
                long_div,
                "           ENVIRONMENT DIVISION.",
                "           CONFIGURATION SECTION.",
                "           DATA DIVISION.",
                "           WORKING-STORAGE SECTION.",
                "           COPY 'FOO'.",
                "         01  REC-A.",
                "       88  FLAG-TOP VALUE 'Y'.",
                "             05  FLD-A PIC X.",
                "         88  FLAG-A VALUE '1'.",
                "           66  REN-A RENAMES FLD-A.",
                long_lvl,
                "           PROCEDURE DIVISION.",
                "       MAIN-PARA.",
                "           STOP RUN.",
                "",
            ]
        )
        formatted_cob = FMT_MOD.format_cobol_text(cobol_src, is_copybook=False)
        self.assertIn("      D    DISPLAY 'DBG'", formatted_cob)
        self.assertIn("000100d    DISPLAY 'SEQ-D'", formatted_cob)
        self.assertIn("       IDENTIFICATION DIVISION.", formatted_cob)
        self.assertIn("       CONFIGURATION SECTION.", formatted_cob)
        self.assertIn("       WORKING-STORAGE SECTION.", formatted_cob)
        self.assertIn("       01  REC-A.", formatted_cob)
        self.assertIn("           88  FLAG-TOP VALUE 'Y'.", formatted_cob)
        self.assertIn("           05  FLD-A PIC X.", formatted_cob)
        self.assertIn("               88  FLAG-A VALUE '1'.", formatted_cob)
        self.assertIn("       66  REN-A RENAMES FLD-A.", formatted_cob)

        mk = FMT_MOD.format_makefile_text(
            "all:" + CRLF + TAB + "echo ok   " + TAB + LF + LF
        )
        self.assertEqual(mk, "all:" + LF + TAB + "echo ok" + LF)

        md = FMT_MOD.format_markdown_text(
            LF.join(["Linebreak  ", "   ", "Three   ", TAB + "Indented", ""])
        )
        self.assertEqual(md, LF.join(["Linebreak  ", "", "Three", "  Indented", ""]))

        py_txt = FMT_MOD.format_generic_text(TAB + "x = 1   " + CRLF, 4)
        self.assertEqual(py_txt, "    x = 1" + LF)

    def test_compute_formatted_and_run_formatter(self) -> None:
        """Verify `compute_formatted`, `run_formatter`, `main`, and `__main__`."""
        bad_utf8, errs = FMT_MOD.compute_formatted(pathlib.Path("a.txt"), BAD_UTF8)
        self.assertIsNone(bad_utf8)
        self.assertEqual(len(errs), 1)

        fix_ok, errs = FMT_MOD.compute_formatted(
            pathlib.Path("tests/fixtures/cobol85/schema.json"), b'{"a":1}  '
        )
        self.assertEqual(fix_ok, b'{"a":1}  ')
        self.assertEqual(errs, [])

        _, errs = FMT_MOD.compute_formatted(
            pathlib.Path("tests/fixtures/cobol85/schema.json"), b"{bad"
        )
        self.assertEqual(len(errs), 1)

        fix_cpy, errs = FMT_MOD.compute_formatted(
            pathlib.Path("tests/fixtures/cobol85/fixture.cpy"), b"raw  "
        )
        self.assertEqual(fix_cpy, b"raw  ")
        self.assertEqual(errs, [])

        long_cmt = ("      *" + ("X" * 75) + LF).encode("utf-8")
        _, errs = FMT_MOD.compute_formatted(pathlib.Path("a.cpy"), long_cmt)
        self.assertEqual(errs, [])

        long_code = ("       MOVE '" + ("X" * 70) + "' TO Y." + LF).encode("utf-8")
        _, errs = FMT_MOD.compute_formatted(pathlib.Path("a.cbl"), long_code)
        self.assertEqual(len(errs), 1)

        j_ok, errs = FMT_MOD.compute_formatted(pathlib.Path("a.json"), b'{"k":1}')
        self.assertEqual(j_ok, ("{" + LF + '  "k": 1' + LF + "}" + LF).encode("utf-8"))
        self.assertEqual(errs, [])

        j_bad, errs = FMT_MOD.compute_formatted(pathlib.Path("a.json"), b"{bad")
        self.assertIsNone(j_bad)
        self.assertEqual(len(errs), 1)

        mk_b, _ = FMT_MOD.compute_formatted(
            pathlib.Path("Makefile"), ("a:" + LF + TAB + "ls  " + LF).encode("utf-8")
        )
        self.assertEqual(mk_b, ("a:" + LF + TAB + "ls" + LF).encode("utf-8"))

        md_b, _ = FMT_MOD.compute_formatted(
            pathlib.Path("README.md"), ("# Hi  " + LF).encode("utf-8")
        )
        self.assertEqual(md_b, ("# Hi  " + LF).encode("utf-8"))

        yml_b, _ = FMT_MOD.compute_formatted(
            pathlib.Path("a.yaml"), (TAB + "k: v  " + LF).encode("utf-8")
        )
        self.assertEqual(yml_b, ("  k: v" + LF).encode("utf-8"))

        py_b, _ = FMT_MOD.compute_formatted(
            pathlib.Path("a.py"), (TAB + "x = 1  " + LF).encode("utf-8")
        )
        self.assertEqual(py_b, ("    x = 1" + LF).encode("utf-8"))

        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            f_py = root / "sample.py"
            f_py.write_text("x = 1   " + LF, encoding="utf-8")

            with (
                contextlib.redirect_stdout(io.StringIO()),
                contextlib.redirect_stderr(io.StringIO()),
            ):
                rc_chk_fail = FMT_MOD.run_formatter(False, ["sample.py"], root=root)
                self.assertEqual(
                    rc_chk_fail, FMT_MOD.FormatToolError.CHECK_OR_VALIDATION_FAILED
                )

                rc_fix_ok = FMT_MOD.run_formatter(True, ["sample.py"], root=root)
                self.assertEqual(rc_fix_ok, FMT_MOD.FormatToolError.OK)

                rc_chk_ok = FMT_MOD.run_formatter(False, ["sample.py"], root=root)
                self.assertEqual(rc_chk_ok, FMT_MOD.FormatToolError.OK)

                rc_fix_noop = FMT_MOD.run_formatter(True, ["sample.py"], root=root)
                self.assertEqual(rc_fix_noop, FMT_MOD.FormatToolError.OK)

                bad_bin = root / "corrupt.txt"
                bad_bin.write_bytes(BAD_UTF8)
                rc_fix_err = FMT_MOD.run_formatter(True, ["corrupt.txt"], root=root)
                self.assertEqual(
                    rc_fix_err, FMT_MOD.FormatToolError.CHECK_OR_VALIDATION_FAILED
                )
                rc_chk_err = FMT_MOD.run_formatter(False, ["corrupt.txt"], root=root)
                self.assertEqual(
                    rc_chk_err, FMT_MOD.FormatToolError.CHECK_OR_VALIDATION_FAILED
                )

            repo_readme = str(REPO_ROOT / "README.md")
            with contextlib.redirect_stdout(io.StringIO()):
                self.assertEqual(FMT_MOD.main(["--check", repo_readme]), 0)
                with mock.patch.object(
                    sys, "argv", ["format-code.py", "--check", repo_readme]
                ):
                    with self.assertRaises(SystemExit) as cm:
                        runpy.run_path(
                            str(REPO_ROOT / "scripts" / "format-code.py"),
                            run_name="__main__",
                        )
                    self.assertEqual(cm.exception.code, 0)


class TestUpdateReadmeShieldsScript(unittest.TestCase):
    """Tests covering 100% of `scripts/update-readme-shields.py`."""

    def test_helpers_and_colors(self) -> None:
        """Verify `repo_root`, `latest_source_mtime`, `badge_color`, `format_pct_text`, and `make_shield_markdown`."""
        self.assertEqual(SHIELD_MOD.repo_root(), REPO_ROOT)
        self.assertEqual(SHIELD_MOD.badge_color(100.0), "brightgreen")
        self.assertEqual(SHIELD_MOD.badge_color(92.0), "green")
        self.assertEqual(SHIELD_MOD.badge_color(82.0), "yellowgreen")
        self.assertEqual(SHIELD_MOD.badge_color(72.0), "yellow")
        self.assertEqual(SHIELD_MOD.badge_color(55.0), "orange")
        self.assertEqual(SHIELD_MOD.badge_color(10.0), "red")

        self.assertEqual(SHIELD_MOD.format_pct_text(100.0), "100%")
        self.assertEqual(SHIELD_MOD.format_pct_text(98.4), "98.4%")
        self.assertIn(
            "100%25-brightgreen", SHIELD_MOD.make_shield_markdown("doc", 100.0)
        )

        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            src = root / "src"
            src.mkdir()
            (src / "sub").mkdir()
            (src / "note.txt").write_text("ignore" + LF, encoding="utf-8")
            f1 = src / "a.cbl"
            f2 = src / "b.cpy"
            f1.write_text("a" + LF, encoding="utf-8")
            f2.write_text("b" + LF, encoding="utf-8")
            os.utime(f1, (200.0, 200.0))
            os.utime(f2, (100.0, 100.0))
            mtime = SHIELD_MOD.latest_source_mtime(root, ("missing", "src"))
            self.assertEqual(mtime, 200.0)

    def test_ensure_tools_and_doc_coverage(self) -> None:
        """Verify `ensure_tools_built` and all branches of `compute_doc_coverage`."""
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            with mock.patch.object(
                subprocess, "run", return_value=make_completed(returncode=1)
            ):
                self.assertEqual(
                    SHIELD_MOD.compute_doc_coverage(root),
                    (SHIELD_MOD.ShieldToolError.TOOLS_BUILD_FAILED, 0.0),
                )

            bin_dir = root / "bin"
            bin_dir.mkdir()
            doc_bin = bin_dir / "cdd-doc-check"
            cov_bin = bin_dir / "cdd-cov-check"
            doc_bin.write_text("bin" + LF, encoding="utf-8")
            cov_bin.write_text("bin" + LF, encoding="utf-8")

            with mock.patch.object(
                subprocess, "run", return_value=make_completed(returncode=0)
            ):
                os.utime(doc_bin, (50.0, 50.0))
                src_dir = root / "src"
                src_dir.mkdir()
                (src_dir / "nested").mkdir()
                (src_dir / "ignore.txt").write_text("x" + LF, encoding="utf-8")
                cbl = src_dir / "A.cbl"
                cbl.write_text("       ID DIVISION." + LF, encoding="utf-8")
                os.utime(cbl, (100.0, 100.0))
                self.assertEqual(
                    SHIELD_MOD.ensure_tools_built(root), SHIELD_MOD.ShieldToolError.OK
                )

            os.utime(doc_bin, (300.0, 300.0))
            os.utime(cov_bin, (300.0, 300.0))

            with tempfile.TemporaryDirectory() as empty_tmp:
                empty_root = pathlib.Path(empty_tmp)
                (empty_root / "bin").mkdir()
                (empty_root / "bin" / "cdd-doc-check").write_text("x", encoding="utf-8")
                (empty_root / "bin" / "cdd-cov-check").write_text("x", encoding="utf-8")
                self.assertEqual(
                    SHIELD_MOD.compute_doc_coverage(empty_root),
                    (SHIELD_MOD.ShieldToolError.OK, 100.0),
                )

            pass_out = (
                "[DOC-CHECK] Files: 000001 Items: 000010 (100.00% doc coverage)" + LF
            )
            with mock.patch.object(
                subprocess, "run", return_value=make_completed(0, stdout=pass_out)
            ):
                self.assertEqual(
                    SHIELD_MOD.compute_doc_coverage(root),
                    (SHIELD_MOD.ShieldToolError.OK, 100.0),
                )

            with mock.patch.object(
                subprocess, "run", return_value=make_completed(0, stdout="ok" + LF)
            ):
                self.assertEqual(
                    SHIELD_MOD.compute_doc_coverage(root),
                    (SHIELD_MOD.ShieldToolError.OK, 100.0),
                )

            cbl2 = src_dir / "B.cbl"
            cbl2.write_text("       ID DIVISION." + LF, encoding="utf-8")
            os.utime(cbl2, (100.0, 100.0))
            seq = [
                make_completed(1, stderr="src/B.cbl:1: missing @file" + LF),
                make_completed(
                    0,
                    stdout="[DOC-CHECK] Files: 1 Items: 9 (100.00% doc coverage)" + LF,
                ),
                make_completed(
                    1, stderr="src/B.cbl:1: missing @file" + LF + "other" + LF
                ),
            ]
            with mock.patch.object(subprocess, "run", side_effect=seq):
                err, pct = SHIELD_MOD.compute_doc_coverage(root)
                self.assertEqual(err, SHIELD_MOD.ShieldToolError.OK)
                self.assertAlmostEqual(pct, 90.0)

            seq_zero_miss = [
                make_completed(1, stderr="generic error" + LF),
                make_completed(
                    0,
                    stdout="[DOC-CHECK] Files: 1 Items: 5 (100.00% doc coverage)" + LF,
                ),
                make_completed(1, stderr="generic error" + LF),
            ]
            with mock.patch.object(subprocess, "run", side_effect=seq_zero_miss):
                err, pct = SHIELD_MOD.compute_doc_coverage(root)
                self.assertEqual((err, pct), (SHIELD_MOD.ShieldToolError.OK, 100.0))

            seq_empty = [
                make_completed(1, stderr=""),
                make_completed(1, stderr=""),
                make_completed(1, stderr=""),
            ]
            with mock.patch.object(subprocess, "run", side_effect=seq_empty):
                self.assertEqual(
                    SHIELD_MOD.compute_doc_coverage(root),
                    (SHIELD_MOD.ShieldToolError.OK, 0.0),
                )

    def test_compute_test_coverage(self) -> None:
        """Verify all branches of `compute_test_coverage`."""
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            with mock.patch.object(
                subprocess, "run", return_value=make_completed(returncode=1)
            ):
                self.assertEqual(
                    SHIELD_MOD.compute_test_coverage(root),
                    (SHIELD_MOD.ShieldToolError.TOOLS_BUILD_FAILED, 0.0),
                )

            bin_dir = root / "bin"
            bin_dir.mkdir()
            (bin_dir / "cdd-doc-check").write_text("x", encoding="utf-8")
            (bin_dir / "cdd-cov-check").write_text("x", encoding="utf-8")

            with mock.patch.object(
                subprocess, "run", return_value=make_completed(returncode=0)
            ):
                self.assertEqual(
                    SHIELD_MOD.compute_test_coverage(root),
                    (SHIELD_MOD.ShieldToolError.COVERAGE_ARTIFACTS_MISSING, 0.0),
                )

            cov_dir = root / "build" / "cov"
            cov_dir.mkdir(parents=True)
            manifest = cov_dir / "manifest.dat"
            hits = cov_dir / "hits.dat"
            cov_info = cov_dir / "coverage.info"
            manifest.write_text("m" + LF, encoding="utf-8")
            hits.write_text("h" + LF, encoding="utf-8")

            with mock.patch.object(
                subprocess, "run", return_value=make_completed(0, stdout="unrecognized")
            ):
                self.assertEqual(
                    SHIELD_MOD.compute_test_coverage(root),
                    (SHIELD_MOD.ShieldToolError.COV_CHECK_PARSE_FAILED, 0.0),
                )

            cov_info.write_text("TN:" + LF, encoding="utf-8")
            zero_out = "[COV-CHECK] Functions: 0/0 | Lines: 0/0 | Branches: 0/0" + LF
            with mock.patch.object(
                subprocess, "run", return_value=make_completed(0, stdout=zero_out)
            ):
                self.assertEqual(
                    SHIELD_MOD.compute_test_coverage(root),
                    (SHIELD_MOD.ShieldToolError.OK, 0.0),
                )

            full_out = (
                "[COV-CHECK] Functions: 10/10 | Lines: 20/20 | Branches: 5/5" + LF
            )
            with mock.patch.object(
                subprocess, "run", return_value=make_completed(0, stdout=full_out)
            ):
                self.assertEqual(
                    SHIELD_MOD.compute_test_coverage(root),
                    (SHIELD_MOD.ShieldToolError.OK, 100.0),
                )

            part_out = (
                "[COV-CHECK] Functions: 10/10 | Lines: 15/20 | Branches: 5/5" + LF
            )
            with mock.patch.object(
                subprocess, "run", return_value=make_completed(1, stdout=part_out)
            ):
                err, pct = SHIELD_MOD.compute_test_coverage(root)
                self.assertEqual(err, SHIELD_MOD.ShieldToolError.OK)
                self.assertLess(pct, 100.0)

    def test_upsert_and_update_shields_and_cli(self) -> None:
        """Verify `upsert_shield_in_text`, `update_shields`, `parse_args`, `main`, and `__main__`."""
        doc_b = SHIELD_MOD.make_shield_markdown("doc", 100.0)
        test_b = SHIELD_MOD.make_shield_markdown("test", 95.0)

        t0 = SHIELD_MOD.upsert_shield_in_text("", "doc", doc_b)
        self.assertTrue(t0.startswith("# cdd-cobol" + LF))

        t1 = SHIELD_MOD.upsert_shield_in_text(t0, "test", test_b)
        self.assertIn(test_b, t1)

        only_test = LF.join(["# Title", "", test_b, ""])
        both = SHIELD_MOD.upsert_shield_in_text(only_test, "doc", doc_b)
        self.assertIn(f"{doc_b} {test_b}", both)

        replaced = SHIELD_MOD.upsert_shield_in_text(
            both, "doc", SHIELD_MOD.make_shield_markdown("doc", 80.0)
        )
        self.assertIn("80.0%25", replaced)

        h_blank = SHIELD_MOD.upsert_shield_in_text(
            LF.join(["# Heading", "", "Body", ""]), "doc", doc_b
        )
        self.assertIn(doc_b, h_blank)

        h_tight = SHIELD_MOD.upsert_shield_in_text(
            LF.join(["<!-- comment -->", "# Heading", "Body", ""]), "doc", doc_b
        )
        self.assertIn(doc_b, h_tight)

        no_h = SHIELD_MOD.upsert_shield_in_text(
            "Body without heading" + LF, "doc", doc_b
        )
        self.assertTrue(no_h.startswith("# cdd-cobol" + LF))

        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            readme = root / "README.md"

            rc, _ = SHIELD_MOD.update_shields(
                readme, True, False, check_only=True, doc_pct_override=100.0, root=root
            )
            self.assertEqual(rc, SHIELD_MOD.ShieldToolError.SHIELDS_OUT_OF_DATE)

            rc, _ = SHIELD_MOD.update_shields(
                readme,
                True,
                True,
                check_only=False,
                doc_pct_override=100.0,
                test_pct_override=100.0,
                root=root,
            )
            self.assertEqual(rc, SHIELD_MOD.ShieldToolError.OK)

            rc, _ = SHIELD_MOD.update_shields(
                readme,
                True,
                True,
                check_only=False,
                doc_pct_override=100.0,
                test_pct_override=100.0,
                root=root,
            )
            self.assertEqual(rc, SHIELD_MOD.ShieldToolError.OK)

            rc, _ = SHIELD_MOD.update_shields(
                readme,
                True,
                True,
                check_only=True,
                doc_pct_override=100.0,
                test_pct_override=100.0,
                root=root,
            )
            self.assertEqual(rc, SHIELD_MOD.ShieldToolError.OK)

            with mock.patch.object(
                SHIELD_MOD,
                "compute_doc_coverage",
                return_value=(SHIELD_MOD.ShieldToolError.TOOLS_BUILD_FAILED, 0.0),
            ):
                rc, _ = SHIELD_MOD.update_shields(
                    readme, True, False, check_only=False, root=root
                )
                self.assertEqual(rc, SHIELD_MOD.ShieldToolError.TOOLS_BUILD_FAILED)

            with mock.patch.object(
                SHIELD_MOD,
                "compute_test_coverage",
                return_value=(
                    SHIELD_MOD.ShieldToolError.COVERAGE_ARTIFACTS_MISSING,
                    0.0,
                ),
            ):
                rc, _ = SHIELD_MOD.update_shields(
                    readme, False, True, check_only=False, root=root
                )
                self.assertEqual(
                    rc, SHIELD_MOD.ShieldToolError.COVERAGE_ARTIFACTS_MISSING
                )

            with (
                mock.patch.object(
                    SHIELD_MOD,
                    "compute_doc_coverage",
                    return_value=(SHIELD_MOD.ShieldToolError.OK, 100.0),
                ),
                mock.patch.object(
                    SHIELD_MOD,
                    "compute_test_coverage",
                    return_value=(SHIELD_MOD.ShieldToolError.OK, 100.0),
                ),
                contextlib.redirect_stdout(io.StringIO()),
                contextlib.redirect_stderr(io.StringIO()),
            ):
                self.assertEqual(
                    SHIELD_MOD.main(["--readme", str(readme), "--check"]), 0
                )
                self.assertEqual(SHIELD_MOD.main(["--doc", "--check"]), 0)
                bad_readme = root / "MISSING_README.md"
                self.assertEqual(
                    SHIELD_MOD.main(["--doc", "--readme", str(bad_readme), "--check"]),
                    int(SHIELD_MOD.ShieldToolError.SHIELDS_OUT_OF_DATE),
                )

            with contextlib.redirect_stdout(io.StringIO()):
                with self.assertRaises(SystemExit) as help_cm:
                    SHIELD_MOD.parse_args(["--help"])
                self.assertEqual(help_cm.exception.code, 0)

                with mock.patch.object(
                    sys,
                    "argv",
                    [
                        "update-readme-shields.py",
                        "--doc",
                        "--readme",
                        str(REPO_ROOT / "README.md"),
                        "--check",
                    ],
                ):
                    with self.assertRaises(SystemExit) as main_cm:
                        runpy.run_path(
                            str(REPO_ROOT / "scripts" / "update-readme-shields.py"),
                            run_name="__main__",
                        )
                    self.assertEqual(main_cm.exception.code, 0)


class TestCheckPythonQualityScript(unittest.TestCase):
    """Tests covering 100% of `scripts/check-python-quality.py`."""

    def test_ast_helpers_and_audit(self) -> None:
        """Verify AST inspection helpers and `audit_python_ast` positive and negative cases."""
        self.assertEqual(QUAL_MOD.repo_root(), REPO_ROOT)

        fn_src = LF.join(
            [
                "def f(self, a: int, /, b: str, *args: int, c: bool = True, **kw: str) -> int:",
                '    """Doc.',
                "",
                "    Args:",
                "        a: x",
                "        b: y",
                "        args: z",
                "        c: w",
                "        kw: k",
                "",
                "    Returns:",
                "        int",
                '    """',
                "    return a",
            ]
        )
        fn_node = ast.parse(fn_src).body[0]
        assert isinstance(fn_node, ast.FunctionDef)
        params = QUAL_MOD.formal_parameters(fn_node)
        self.assertEqual([p.arg for p in params], ["a", "b", "args", "c", "kw"])
        self.assertTrue(QUAL_MOD.return_needs_doc(fn_node))

        plain_fn = ast.parse(
            LF.join(["def f2(a: int) -> None:", "    return None"])
        ).body[0]
        assert isinstance(plain_fn, ast.FunctionDef)
        self.assertEqual([p.arg for p in QUAL_MOD.formal_parameters(plain_fn)], ["a"])
        self.assertFalse(QUAL_MOD.return_needs_doc(plain_fn))

        none_fn = ast.parse(LF.join(["def g():", "    pass"])).body[0]
        assert isinstance(none_fn, ast.FunctionDef)
        self.assertFalse(QUAL_MOD.return_needs_doc(none_fn))
        self.assertEqual(QUAL_MOD.first_executable_body_line(none_fn), 2)

        doc_only_fn = ast.parse(
            LF.join(["def h() -> None:", '    """Only doc."""'])
        ).body[0]
        assert isinstance(doc_only_fn, ast.FunctionDef)
        self.assertIsNone(QUAL_MOD.first_executable_body_line(doc_only_fn))

        self.assertTrue(
            QUAL_MOD.param_is_documented(
                "Summary.\n\nArgs:\n    alpha (int): v", "alpha"
            )
        )
        self.assertTrue(
            QUAL_MOD.param_is_documented("Summary.\n\n:param beta: v", "beta")
        )
        self.assertTrue(
            QUAL_MOD.param_is_documented("Summary.\n\n@param[in] gamma v", "gamma")
        )
        self.assertFalse(
            QUAL_MOD.param_is_documented("Summary.\n\nArgs:\n    other: v", "missing")
        )

        with contextlib.redirect_stdout(io.StringIO()):
            rc, f_cnt, _ = QUAL_MOD.audit_python_ast(REPO_ROOT)
            self.assertEqual(rc, QUAL_MOD.PythonQualityError.OK)
            self.assertGreaterEqual(f_cnt, 4)

        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            scripts = root / "scripts"
            scripts.mkdir()
            (scripts / "__pycache__").mkdir()
            (scripts / "__pycache__" / "ignored.py").write_text("", encoding="utf-8")
            (scripts / "broken_syntax.py").write_text("def (" + LF, encoding="utf-8")
            (scripts / "no_mod_doc.py").write_text("X = 1" + LF, encoding="utf-8")
            (scripts / "missing_tags.py").write_text(
                LF.join(
                    [
                        '"""Missing tags."""',
                        "class NoDocClass:",
                        "    pass",
                        "class DocClass:",
                        '    """Has class doc."""',
                        "def unannotated(x):",
                        "    return x",
                        "def missing_returns(x: int) -> int:",
                        '    """Summary.',
                        "",
                        "    Args:",
                        "        x: val",
                        '    """',
                        "    return x",
                        "def missing_arg_doc(x: int, y: int) -> int:",
                        '    """Summary.',
                        "",
                        "    Args:",
                        "        x: val",
                        "",
                        "    Returns:",
                        "        int",
                        '    """',
                        "    return x + y",
                    ]
                ),
                encoding="utf-8",
            )
            with contextlib.redirect_stderr(io.StringIO()):
                rc_bad, _, _ = QUAL_MOD.audit_python_ast(root)
                self.assertEqual(
                    rc_bad, QUAL_MOD.PythonQualityError.DOC_OR_TYPE_AST_FAILED
                )

    def test_verify_markdown_docs_and_slugs(self) -> None:
        """Verify `gh_slug` and `verify_markdown_docs` positive and negative cases."""
        self.assertEqual(
            QUAL_MOD.gh_slug("1. `cdd-cobol` [Link](README.md) & Sync!"),
            "1-cdd-cobol-link--sync",
        )
        with contextlib.redirect_stdout(io.StringIO()):
            self.assertEqual(
                QUAL_MOD.verify_markdown_docs(REPO_ROOT),
                QUAL_MOD.PythonQualityError.OK,
            )

        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            (root / "target.txt").write_text("ok" + LF, encoding="utf-8")
            (root / "README.md").write_text(
                LF.join(
                    [
                        "# Title",
                        "",
                        "[Ext](https://example.com) [Mail](mailto:a@b.c)",
                        "[Good](#title) [BadAnchor](#missing-slug)",
                        "[GoodFile](target.txt) [BadFile](missing.txt)",
                        "```sh",
                        "# Ignored heading inside code block",
                        "[IgnoredLink](does_not_exist.txt)",
                        "```",
                    ]
                )
                + LF,
                encoding="utf-8",
            )
            (root / "ARCHITECTURE.md").write_text(
                LF.join(
                    [
                        "# Architecture",
                        "```cobol",
                        "# Unclosed code block",
                    ]
                )
                + LF,
                encoding="utf-8",
            )
            err_buf = io.StringIO()
            with contextlib.redirect_stderr(err_buf):
                self.assertEqual(
                    QUAL_MOD.verify_markdown_docs(root),
                    QUAL_MOD.PythonQualityError.MARKDOWN_DOCS_FAILED,
                )
            diag = err_buf.getvalue()
            self.assertIn("missing CI & Release workflow badge", diag)
            self.assertIn("broken anchor #missing-slug", diag)
            self.assertIn("missing path missing.txt", diag)
            self.assertIn("unclosed fenced code block", diag)
            self.assertIn("USAGE.md: missing root documentation file", diag)

    def test_validate_configs_and_external_linters(self) -> None:
        """Verify JSON/YAML config validation and Ruff/mypy execution branches."""
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            (root / "build").mkdir()
            (root / "build" / "ignored.json").write_text("{bad", encoding="utf-8")
            (root / "valid.json").write_text('{"ok": true}' + LF, encoding="utf-8")
            (root / "valid.yaml").write_text("key: value" + LF, encoding="utf-8")

            class _OkYamlStub:
                """Stub YAML loader returning parsed input unchanged."""

                def safe_load(self, text: str) -> object:
                    """Return `text` unchanged.

                    Args:
                        text: Input YAML payload.

                    Returns:
                        Unmodified string payload.
                    """
                    return text

            class _FailYamlStub:
                """Stub YAML loader raising ValueError on malformed YAML."""

                def safe_load(self, _text: str) -> object:
                    """Raise ValueError to simulate malformed YAML.

                    Args:
                        _text: Input YAML payload.

                    Returns:
                        Never returns normally.
                    """
                    raise ValueError("bad yaml")

            with (
                mock.patch.object(
                    QUAL_MOD.importlib,
                    "import_module",
                    return_value=_OkYamlStub(),
                ),
                contextlib.redirect_stdout(io.StringIO()),
            ):
                self.assertEqual(
                    QUAL_MOD.validate_configs(root), QUAL_MOD.PythonQualityError.OK
                )

            with (
                mock.patch.object(
                    QUAL_MOD.importlib,
                    "import_module",
                    side_effect=ImportError("no pyyaml"),
                ),
                contextlib.redirect_stdout(io.StringIO()),
            ):
                self.assertEqual(
                    QUAL_MOD.validate_configs(root), QUAL_MOD.PythonQualityError.OK
                )

            (root / "bad.json").write_text("{bad", encoding="utf-8")

            with (
                mock.patch.object(
                    QUAL_MOD.importlib,
                    "import_module",
                    return_value=_FailYamlStub(),
                ),
                contextlib.redirect_stderr(io.StringIO()),
            ):
                self.assertEqual(
                    QUAL_MOD.validate_configs(root),
                    QUAL_MOD.PythonQualityError.CONFIG_VALIDATION_FAILED,
                )

            self.assertEqual(
                QUAL_MOD.run_external_python_linters(root),
                QUAL_MOD.PythonQualityError.OK,
            )

            (root / "scripts").mkdir()

            def which_none(_cmd: str) -> Optional[str]:
                """Return None so external linters appear absent.

                Args:
                    _cmd: Tool name.

                Returns:
                    Always None.
                """
                return None

            with mock.patch.object(QUAL_MOD.shutil, "which", side_effect=which_none):
                self.assertEqual(
                    QUAL_MOD.run_external_python_linters(root),
                    QUAL_MOD.PythonQualityError.OK,
                )

            def which_both(cmd: str) -> Optional[str]:
                """Return synthetic binary paths for ruff and mypy.

                Args:
                    cmd: Tool name.

                Returns:
                    Synthetic `/usr/bin/<cmd>` string.
                """
                return f"/usr/bin/{cmd}"

            with (
                mock.patch.object(QUAL_MOD.shutil, "which", side_effect=which_both),
                mock.patch.object(
                    subprocess, "run", return_value=make_completed(returncode=1)
                ),
            ):
                self.assertEqual(
                    QUAL_MOD.run_external_python_linters(root),
                    QUAL_MOD.PythonQualityError.RUFF_LINT_FAILED,
                )

            with (
                mock.patch.object(QUAL_MOD.shutil, "which", side_effect=which_both),
                mock.patch.object(
                    subprocess,
                    "run",
                    side_effect=[make_completed(0), make_completed(1)],
                ),
            ):
                self.assertEqual(
                    QUAL_MOD.run_external_python_linters(root),
                    QUAL_MOD.PythonQualityError.RUFF_LINT_FAILED,
                )

            with (
                mock.patch.object(QUAL_MOD.shutil, "which", side_effect=which_both),
                mock.patch.object(
                    subprocess,
                    "run",
                    side_effect=[
                        make_completed(0),
                        make_completed(0),
                        make_completed(1),
                    ],
                ),
                contextlib.redirect_stdout(io.StringIO()),
            ):
                self.assertEqual(
                    QUAL_MOD.run_external_python_linters(root),
                    QUAL_MOD.PythonQualityError.MYPY_TYPE_FAILED,
                )

            with (
                mock.patch.object(QUAL_MOD.shutil, "which", side_effect=which_both),
                mock.patch.object(
                    subprocess,
                    "run",
                    side_effect=[
                        make_completed(0),
                        make_completed(0),
                        make_completed(0),
                    ],
                ),
                contextlib.redirect_stdout(io.StringIO()),
            ):
                self.assertEqual(
                    QUAL_MOD.run_external_python_linters(root),
                    QUAL_MOD.PythonQualityError.OK,
                )

    def test_verify_function_coverage_and_cli(self) -> None:
        """Verify `verify_function_coverage`, `main`, and `__main__` execution."""
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            cov_json = root / "pycov.json"

            with contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(
                    QUAL_MOD.verify_function_coverage(root, cov_json),
                    QUAL_MOD.PythonQualityError.FN_COVERAGE_FAILED,
                )

                cov_json.write_text("{invalid", encoding="utf-8")
                self.assertEqual(
                    QUAL_MOD.verify_function_coverage(root, cov_json),
                    QUAL_MOD.PythonQualityError.FN_COVERAGE_FAILED,
                )

            scripts = root / "scripts"
            scripts.mkdir()
            (root / "NonClass.txt").write_text("x" + LF, encoding="utf-8")
            py_file = scripts / "tool.py"
            py_file.write_text(
                LF.join(
                    [
                        '"""Tool.',
                        "",
                        "@file tool.py",
                        "@module tool",
                        "@brief Tool.",
                        '"""',
                        "def hit_fn() -> int:",
                        '    """Hit.',
                        "",
                        "    Returns:",
                        "        int",
                        '    """',
                        "    return 1",
                        "def stub_fn() -> None:",
                        '    """Doc only."""',
                    ]
                )
                + LF,
                encoding="utf-8",
            )

            miss_payload = {
                "files": {"scripts/tool.py": {"executed_lines": []}},
                "totals": {
                    "covered_lines": 5,
                    "num_statements": 6,
                    "covered_branches": 0,
                    "num_branches": 0,
                },
            }
            cov_json.write_text(json.dumps(miss_payload), encoding="utf-8")
            with contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(
                    QUAL_MOD.verify_function_coverage(root, cov_json),
                    QUAL_MOD.PythonQualityError.FN_COVERAGE_FAILED,
                )

            pass_payload = {
                "files": {str(py_file.resolve()): {"executed_lines": [13]}},
                "totals": {
                    "covered_lines": 6,
                    "num_statements": 6,
                    "covered_branches": 2,
                    "num_branches": 2,
                },
            }
            cov_json.write_text(json.dumps(pass_payload), encoding="utf-8")
            with contextlib.redirect_stdout(io.StringIO()):
                self.assertEqual(
                    QUAL_MOD.main(
                        ["--root", str(root), "--verify-fn-coverage", "pycov.json"]
                    ),
                    0,
                )
                self.assertEqual(
                    QUAL_MOD.main(
                        [
                            "--root",
                            str(root),
                            "--verify-fn-coverage",
                            str(cov_json),
                        ]
                    ),
                    0,
                )

            def which_none(_cmd: str) -> Optional[str]:
                """Disable external linters during temp-dir `main` tests.

                Args:
                    _cmd: Tool name.

                Returns:
                    Always None.
                """
                return None

            with (
                mock.patch.object(QUAL_MOD.shutil, "which", side_effect=which_none),
                contextlib.redirect_stdout(io.StringIO()),
                contextlib.redirect_stderr(io.StringIO()),
            ):
                self.assertEqual(
                    QUAL_MOD.main(["--root", str(root)]),
                    int(QUAL_MOD.PythonQualityError.MARKDOWN_DOCS_FAILED),
                )

                (root / "README.md").write_text(
                    f"# Title{LF}{LF}{QUAL_MOD.README_CI_BADGE}{LF}",
                    encoding="utf-8",
                )
                (root / "ARCHITECTURE.md").write_text(
                    f"# Architecture{LF}", encoding="utf-8"
                )
                (root / "USAGE.md").write_text(f"# Usage{LF}", encoding="utf-8")
                self.assertEqual(QUAL_MOD.main(["--root", str(root)]), 0)

                (root / "bad.json").write_text("{bad", encoding="utf-8")
                self.assertEqual(
                    QUAL_MOD.main(["--root", str(root)]),
                    int(QUAL_MOD.PythonQualityError.CONFIG_VALIDATION_FAILED),
                )

                (scripts / "bad_doc.py").write_text("x = 1" + LF, encoding="utf-8")
                self.assertEqual(
                    QUAL_MOD.main(["--root", str(root)]),
                    int(QUAL_MOD.PythonQualityError.DOC_OR_TYPE_AST_FAILED),
                )

            with contextlib.redirect_stdout(io.StringIO()):
                with mock.patch.object(
                    sys,
                    "argv",
                    [
                        "check-python-quality.py",
                        "--root",
                        str(root),
                        "--verify-fn-coverage",
                        str(cov_json),
                    ],
                ):
                    with self.assertRaises(SystemExit) as cm:
                        runpy.run_path(
                            str(REPO_ROOT / "scripts" / "check-python-quality.py"),
                            run_name="__main__",
                        )
                    self.assertEqual(cm.exception.code, 0)


if __name__ == "__main__":
    unittest.main()
