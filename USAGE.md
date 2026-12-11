# `cdd-cobol` Usage Guide

[![COBOL Standards](https://img.shields.io/badge/COBOL%20standards-1960--2023%20%2810%20of%2010%29-blue.svg)](#4-working-across-all-10-cobol-standards-19602023)
[![ANSI COBOL-85 Core](https://img.shields.io/badge/core-Pure%20ANSI%20COBOL--85-informational.svg)](ARCHITECTURE.md)
[![License](https://img.shields.io/badge/license-Apache--2.0%20OR%20MIT-blue.svg)](README.md#license)

This handbook covers building, linking, and running **`cdd-cobol`** via both the **`bin/cdd-cobol` CLI** and the **pure ANSI COBOL-85 static SDK (`build/libcddcobol.a`)** across all 10 standardized COBOL dialects (`COBOL-60` through `COBOL-2023`).

---

## Table of Contents

1. [Prerequisites & Building](#1-prerequisites--building)
2. [CLI Reference (`bin/cdd-cobol`)](#2-cli-reference-bincdd-cobol)
3. [Common CLI Workflows](#3-common-cli-workflows)
4. [Working Across All 10 COBOL Standards (1960–2023)](#4-working-across-all-10-cobol-standards-19602023)
5. [Pure ANSI COBOL-85 SDK (`include/cdd-cobol.cpy`)](#5-pure-ansi-cobol-85-sdk-includecdd-cobolcpy)
6. [Surgical CST Synchronization & Source Annotations](#6-surgical-cst-synchronization--source-annotations)
7. [Quality Gates & Pre-Commit Workflow](#7-quality-gates--pre-commit-workflow)
8. [Troubleshooting & Error Reference](#8-troubleshooting--error-reference)

---

## 1. Prerequisites & Building

### Toolchain Prerequisites

| Tool | Version | Purpose |
| :--- | :--- | :--- |
| **GnuCOBOL (`cobc`)** | `3.1+` / `3.2+` | Compiles SDK (`build/libcddcobol.a`), CLI (`bin/cdd-cobol`), self-hosted quality tools, and 10-dialect tests |
| **GNU Make & `ar`** | `3.81+` | Build, lint, test, and coverage orchestration ([`Makefile`](Makefile)) |
| **LCOV (`lcov`, `genhtml`)** | `2.x+` | Captures `cobc --coverage` C/COBOL gcov branch metrics alongside self-hosted COBOL probes |
| **Python** | `3.9+` (`3.9`–`3.15+`) | Runs formatting, AST doc/type auditing, shield updates, and [`pre-commit`](https://pre-commit.com/) hooks |
| **Optional Linters** | `shellcheck`, `ruff`, `mypy`, `yamllint` | Invoked automatically by `make lint` and `pre-commit` when installed |

### Build Targets

```sh
make all          # Run git policy check and build quality tools, build/libcddcobol.a, and bin/cdd-cobol
make build-sdk    # Build static library archive build/libcddcobol.a only
make build-cli    # Build standalone CLI executable bin/cdd-cobol
make build-tools  # Build bin/cdd-doc-check, bin/cdd-type-check, bin/cdd-inst, and bin/cdd-cov-check
make clean        # Remove build/, bin/, and coverage intermediates
```

---

## 2. CLI Reference (`bin/cdd-cobol`)

`bin/cdd-cobol` provides four subcommands (`emit`, `parse`, `serde`, `sync`) plus `-h`/`--help` and `-V`/`--version`. Pass `-` as an input or output path to stream through `stdin` or `stdout`.

### Subcommands

| Subcommand | Direction | Description |
| :--- | :--- | :--- |
| `emit` | JSON / Schema -> COBOL UDT | Emit a 100% doc-covered COBOL `01` record, `IS TYPEDEF STRONG`, or `CLASS-ID` in the target dialect |
| `parse` | COBOL UDT -> JSON / Schema | Extract a Draft 2020-12 JSON Schema (with optional `x-cobol` metadata) or sample JSON document |
| `serde` | JSON / COBOL -> COBOL Serde | Generate era-idiomatic `to_json` and `from_json` routines (`section`, `subprogram`, `function`, `method`) |
| `sync` | COBOL + JSON -> Patched COBOL | Surgically update an existing COBOL file's UDT and serde routines while preserving 100% of trivia |

### Complete Option Flag Matrix

| Flag | Applicable Subcommands | Accepted Values & Behavior |
| :--- | :--- | :--- |
| `-i`, `--input <path>` | `emit`, `parse`, `serde` | Input file path or `-` for `stdin` (default: `-`) |
| `-o`, `--output <path>` | `emit`, `parse`, `serde`, `sync` | Output file path or `-` for `stdout` (default: `-`; conflicts with `--in-place`) |
| `-c`, `--cobol <path>` | `sync` | Existing COBOL source (`.cbl`) or copybook (`.cpy`) to patch (required by `sync`) |
| `-j`, `--json <path>` | `sync` | Target JSON Schema or sample JSON payload (required by `sync`) |
| `--in-place` | `sync` | Atomically overwrite `--cobol` file via `.cdd.tmp` temporary write + rename |
| `-d`, `--dialect <name>` | All | `cobol60`, `cobol61`, `cobol61ext` (or `"COBOL-61 Extended"`), `cobol65`, `cobol68`, `cobol74`, `cobol85` (default), `cobol2002`, `cobol2014`, `cobol2023` (hyphenated `COBOL-85` forms also accepted) |
| `--udt-kind <kind>` | `emit`, `sync` | `record` (default, `01` group), `typedef` (`IS TYPEDEF STRONG`, 2002+), `class` (`CLASS-ID`, 2002+) |
| `--serde-kind <kind>` | `serde` | `auto` (default per dialect), `section`, `subprogram`, `function` (2002+), `method` (2002+) |
| `--format <fmt>` | All | `auto` (default), `fixed` (72-column reference format), `free` (COBOL-2002+) |
| `--json-mode <mode>` | `emit`, `parse`, `serde` | `auto` (default), `schema` (Draft 2020-12 JSON Schema), `sample` (sample JSON payload) |
| `--name`, `--udt <ID>` | All | Explicit root UDT name (`emit`/`serde`) or target UDT selector (`parse`/`sync`) when multiple `01` UDTs exist |
| `--case <style>` | `parse`, `serde` | `camel` (default), `snake`, `kebab`, `preserve` |
| `--pretty` / `--compact` | `parse` | Pretty-printed 2-space JSON (default) or compact single-line JSON (mutually exclusive) |
| `--sync-serde` / `--no-sync-serde` | `sync` | Force or disable synchronizing matching `<UDT>-TO-JSON` / `<UDT>-FROM-JSON` routines |
| `--pure-cobol` | `serde` | Emit pure-COBOL JSON loops on `cobol2023` instead of ISO `JSON GENERATE` / `JSON PARSE` |
| `--vendor-json` | `serde` | Permit vendor `JSON GENERATE` / `JSON PARSE` emission on `cobol2014` |
| `--x-cobol` | `parse` | Include `x-cobol` extension metadata (exact `PIC`, `USAGE`, level, `OCCURS`) in emitted JSON Schema |
| `--cobol60-verbose-size` | `emit` | Emit authentic CODASYL `COBOL-60` `SIZE IS ... CHARACTERS` / `CLASS IS` clauses |

### Process Exit Codes

| Exit Code | Meaning | Underlying `CDD-ERR-CODE` Domain |
| :---: | :--- | :--- |
| `0` | Success (`CDD-OK`) or `--help` / `--version` | `0000` |
| `1` | Input validation, lexing, schema, IR, or codegen error | `1001..4006`, `9001..9003` |
| `2` | Invalid CLI usage (missing subcommand, unknown flag, conflicting flags) | `5001..5005` |
| `3` | File or stream I/O failure (open, read, write, or atomic rename) | `5006..5010` |

---

## 3. Common CLI Workflows

```sh
# 1. Emit a strict fixed-format ANSI COBOL-85 copybook from a Draft 2020-12 JSON Schema
./bin/cdd-cobol emit \
  -i tests/fixtures/cobol85/schema.json \
  -o order.cpy \
  -d cobol85 --udt-kind record --name ORDER-RECORD

# 2. Emit a modern COBOL-2002 strong typedef in free format
./bin/cdd-cobol emit \
  -i tests/fixtures/cobol2002/schema.json \
  -o order_typedef.cpy \
  -d cobol2002 --format free --udt-kind typedef

# 3. Extract a Draft 2020-12 JSON Schema with x-cobol fidelity metadata from legacy COBOL-74
./bin/cdd-cobol parse \
  -i tests/fixtures/cobol74/fixture.cpy \
  -o extracted.schema.json \
  -d cobol74 --json-mode schema --case snake --x-cobol --pretty

# 4. Generate a standalone COBOL-85 to_json / from_json subprogram
./bin/cdd-cobol serde \
  -i tests/fixtures/cobol85/schema.json \
  -o ORDERJSN.cbl \
  -d cobol85 --serde-kind subprogram

# 5. Surgically patch an existing mainframe program in-place (preserving 100% of comments & seq nums)
cp tests/fixtures/cobol68/fixture.cbl LEDGER.cbl
./bin/cdd-cobol sync \
  -c LEDGER.cbl \
  -j tests/fixtures/cobol68/schema.json \
  --in-place
```

---

## 4. Working Across All 10 COBOL Standards (1960–2023)

Every `--dialect` (`-d`) value accepts compact lowercase (`cobol85`), hyphenated standard names (`COBOL-85`), and space-delimited `"COBOL-61 Extended"`:

| Standard | Accepted `--dialect` Identifiers | Format | Key Supported Constructs |
| :--- | :--- | :--- | :--- |
| **COBOL-60** | `cobol60`, `COBOL-60` | Fixed | Cols 1–6 & 73–80, `REMARKS.`, `NOTE`, `CONSTANT SECTION`, `PICTURE IS` / `--cobol60-verbose-size`, `PERFORM` + `EXAMINE` |
| **COBOL-61** | `cobol61`, `COBOL-61` | Fixed | `*` col 7 comments, `REDEFINES`, `01` hierarchical records, `PERFORM` section serde |
| **COBOL-61 Extended** | `cobol61ext`, `COBOL-61-EXTENDED`, `"COBOL-61 Extended"` | Fixed | `66 ... RENAMES ... THRU ...`, `COMPUTE`, early `CALL ... USING` subprogram support |
| **COBOL-65** | `cobol65`, `COBOL-65` | Fixed | `OCCURS ... INDEXED BY`, `SET`, serial `SEARCH` table serialization |
| **COBOL-68** | `cobol68`, `COBOL-68` | Fixed | ANSI X3.23-1968 `01`–`49`/`66`/`77`/`88`, `D` debug lines, `LINKAGE SECTION`, `SEARCH ALL` |
| **COBOL-74** | `cobol74`, `COBOL-74` | Fixed | ANSI X3.23-1974 `/` page-eject col 7, `OCCURS ... DEPENDING ON`, `INSPECT`, `STRING`, `UNSTRING` |
| **COBOL-85** | `cobol85`, `COBOL-85` | Fixed | ANSI X3.23-1985 `GLOBAL`/`EXTERNAL`, table `VALUE`, `END-*` terminators, reference modification |
| **COBOL-2002** | `cobol2002`, `COBOL-2002` | Fixed / Free | 63-char identifiers, `*>`, `IS TYPEDEF STRONG`, `CLASS-ID` / `METHOD-ID`, `FUNCTION-ID`, `PIC N` |
| **COBOL-2014** | `cobol2014`, `COBOL-2014` | Fixed / Free | `OCCURS DYNAMIC`, IEEE `FLOAT-DECIMAL-16` / `FLOAT-DECIMAL-34`, `FUNCTION TRIM`, optional `--vendor-json` |
| **COBOL-2023** | `cobol2023`, `COBOL-2023` | Fixed / Free | `PIC U` UTF-8 strings, dynamic-length elementary items, ISO `JSON GENERATE` / `JSON PARSE` (or `--pure-cobol`) |

---

## 5. Pure ANSI COBOL-85 SDK (`include/cdd-cobol.cpy`)

### Compiling & Linking Against `build/libcddcobol.a`

```sh
make build-sdk
cobc -x --fixed -std=cobol85 -Wall -Wextra -Werror \
  -I include -I src/include \
  my_driver.cbl build/libcddcobol.a \
  -o my_driver
```

### Public SDK Entry Points

Include `COPY "cdd-cobol.cpy".` in `WORKING-STORAGE SECTION` to bring in `CDD-SDK-VERSION-HDR`, `CDD-SDK-OPTS` (`cdd-opts.cpy`), `CDD-BUF` / `CDD-PATH-REQ` (`cdd-types.cpy`), and `CDD-ERROR` (`cdd-err.cpy`):

1. **`CDDEMIT`** — JSON Schema or sample JSON buffer -> COBOL UDT source buffer:
   ```cobol
   CALL "CDDEMIT" USING CDD-SDK-OPTS WS-IN-BUF WS-OUT-BUF CDD-ERROR END-CALL
   ```
2. **`CDDPARS`** — COBOL UDT source buffer -> JSON Schema or sample JSON buffer:
   ```cobol
   CALL "CDDPARS" USING CDD-SDK-OPTS WS-COB-BUF WS-OUT-BUF CDD-ERROR END-CALL
   ```
3. **`CDDSERD`** — JSON Schema, sample JSON, or COBOL UDT buffer -> COBOL `to_json`/`from_json` buffer:
   ```cobol
   CALL "CDDSERD" USING CDD-SDK-OPTS WS-IN-BUF WS-OUT-BUF CDD-ERROR END-CALL
   ```
4. **`CDDSYN`** — Existing COBOL buffer + target JSON/Schema buffer -> surgically patched COBOL buffer:
   ```cobol
   CALL "CDDSYN" USING CDD-SDK-OPTS WS-COB-BUF WS-JSON-BUF WS-OUT-BUF CDD-ERROR END-CALL
   ```

### Complete SDK Example

```cobol
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MYDRIVER.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "cdd-cobol.cpy".
       01  WS-JSON-IN.
           05  WS-JI-TAG   PIC X(8) VALUE "CDDBUF01".
           05  WS-JI-LEN   PIC 9(8) COMP VALUE 0.
           05  WS-JI-CAP   PIC 9(8) COMP VALUE 1048576.
           05  WS-JI-NL    PIC 9(2) COMP VALUE 1.
           05  WS-JI-DATA  PIC X(1048576) VALUE SPACES.
       01  WS-OUT-BUF.
           05  WS-OB-TAG   PIC X(8) VALUE "CDDBUF01".
           05  WS-OB-LEN   PIC 9(8) COMP VALUE 0.
           05  WS-OB-CAP   PIC 9(8) COMP VALUE 1048576.
           05  WS-OB-NL    PIC 9(2) COMP VALUE 1.
           05  WS-OB-DATA  PIC X(1048576) VALUE SPACES.
       PROCEDURE DIVISION.
           MOVE '{"accountId":42,"holder":"Grace"}'
               TO WS-JI-DATA(1:33)
           MOVE 33 TO WS-JI-LEN
           SET CDD-OPT-DIAL-85 TO TRUE
           SET CDD-OPT-UDT-RECORD TO TRUE
           MOVE "ACCOUNT-REC" TO CDD-OPT-TARGET-NAME
           MOVE 11 TO CDD-OPT-NAME-LEN
           CALL "CDDEMIT" USING CDD-SDK-OPTS WS-JSON-IN WS-OUT-BUF
               CDD-ERROR
           END-CALL
           IF NOT CDD-OK
               DISPLAY CDD-ERR-SUBPROG " (" CDD-ERR-CODE "): "
                   CDD-ERR-MESSAGE
               END-DISPLAY
               MOVE 1 TO RETURN-CODE
               GOBACK
           END-IF
           DISPLAY WS-OB-DATA(1:WS-OB-LEN) END-DISPLAY
           GOBACK.
```

---

## 6. Surgical CST Synchronization & Source Annotations

During `cdd-cobol sync` / `CALL "CDDSYN"`, two optional COBOL comment annotations allow fine-grained customization without external config files:

- **`* @json-name <wireKey>`** (or `*> @json-name <wireKey>` in free format): Placed immediately above a COBOL field to bind a custom COBOL identifier (such as `05 CUST-ACCT-NO PIC X(12).`) to an exact JSON property name (such as `account_number`), preventing rename deletion/re-insertion across `sync` runs.
- **`* @cdd-keep`** (or `*> @cdd-keep`): Placed on a custom helper paragraph or section so `sync --sync-serde` never overwrites or prunes hand-written serialization hooks while regenerating `<UDT>-TO-JSON` and `<UDT>-FROM-JSON`.

All untouched records, sequence numbers (cols 1–6), card identification tags (cols 73–80), `REMARKS.` / `NOTE` blocks, and LF vs. CRLF line endings are preserved verbatim.

---

## 7. Quality Gates & Pre-Commit Workflow

Run all local quality gates before committing:

| Goal | Command | Underlying Verifier |
| :--- | :--- | :--- |
| **Auto-format all files** | `make fmt` | `python3 scripts/format-code.py --fix` |
| **Check formatting & 72-col bounds** | `make fmt-check` | `python3 scripts/format-code.py --check` |
| **100% COBOL doc coverage** | `make doc-check` | `bin/cdd-doc-check` (`tools/CDDDOCC.cbl`) |
| **COBOL strong typing & single error** | `make type-check` | `bin/cdd-type-check` (`tools/CDDTYPC.cbl`) |
| **Full lint (policy, Shell, Python, Markdown, COBOL)** | `make lint` | `bash scripts/run-lint.sh` + `scripts/check-python-quality.py` |
| **All unit, 10-dialect, sync, CLI & Python tests** | `make test` | `bash scripts/run-tests.sh` |
| **100% function, line & branch coverage** | `make coverage` | `bash scripts/run-coverage.sh` (`cdd-cov-check` + `lcov` + `coverage.py`) |
| **Refresh README coverage shields** | `make shields` | `python3 scripts/update-readme-shields.py --doc --test` |
| **Full end-to-end verification** | `make check-all` | Runs `lint`, `build-sdk`, `build-cli`, `test`, and `coverage` |

To run the full PyPI [`pre-commit`](.pre-commit-config.yaml) hook suite across all files:

```sh
pre-commit install
pre-commit run --all-files
```

---

## 8. Troubleshooting & Error Reference

| Error Code / Symptom | Condition Name | Cause | Resolution |
| :--- | :--- | :--- | :--- |
| `2003` / `-Wcolumn-overflow` | `CDD-ERR-COB-LINE-OVERFLOW` | Fixed-format COBOL statement exceeded column 72 | Run `make fmt` (`format-code.py --fix`) or switch to `--format free` on `cobol2002+` |
| `2010` | `CDD-ERR-COB-DIALECT-DISALLOWED` | Requested construct (e.g., free format or `TYPEDEF`) is illegal in target historical dialect | Target `cobol2002` / `cobol2014` / `cobol2023`, or use `--udt-kind record --format fixed` |
| `4001` | `CDD-ERR-GEN-BUF-OVERFLOW` | Generated output or input file exceeds `CDD-BUF-CAP` | Ensure `CDD-BUF-CAP` is initialized (default `1048576` bytes in `cdd-types.cpy`) |
| `4002` / `4003` | `CDD-ERR-GEN-INVALID-UDT-KIND` / `SERDE-KIND` | `typedef`/`class` or `function`/`method` requested on pre-2002 dialect | Use `--udt-kind record` and `--serde-kind section` or `subprogram` for `cobol60`..`cobol85` |
| `4004` | `CDD-ERR-SYNC-UDT-NOT-FOUND` | `--udt <NAME>` was not found in `--cobol` input | Check the `01` record / `TYPEDEF` / `CLASS-ID` identifier in the COBOL source |
| `4005` | `CDD-ERR-SYNC-AMBIGUOUS-UDT` | Target COBOL source defines multiple `01` UDTs | Pass `--udt <TARGET-UDT-NAME>` explicitly to `cdd-cobol sync` or `parse` |
| `5005` | `CDD-ERR-CLI-CONFLICT-FLAGS` | Mutually exclusive flags passed (e.g., `-o` with `--in-place`, or `--pretty` with `--compact`) | Pass only one flag from the mutually exclusive pair |
| `9001` | `CDD-ERR-TYPE-TAG-MISMATCH` | SDK envelope `VALUE` tag was overwritten (e.g., via `INITIALIZE` on outer record) | Preserve `VALUE "CDDOPT01"` / `"CDDBUF01"` / `"CDDERR01"` tags when resetting fields |
