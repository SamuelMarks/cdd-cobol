# `cdd-cobol` Architecture

[![COBOL Standards](https://img.shields.io/badge/COBOL%20standards-1960--2023%20%2810%20of%2010%29-blue.svg)](#4-multi-era-cobol-dialect-architecture-19602023)
[![ANSI COBOL-85 Core](https://img.shields.io/badge/core-Pure%20ANSI%20COBOL--85-informational.svg)](#1-design-principles)
[![License](https://img.shields.io/badge/license-Apache--2.0%20OR%20MIT-blue.svg)](README.md#license)

This document details the internal architecture of **`cdd-cobol`**, a portable, pure ANSI COBOL-85 SDK (`build/libcddcobol.a`) and CLI (`bin/cdd-cobol`) for bidirectional JSON / JSON Schema (Draft 2020-12 / OpenAPI 3.x) and COBOL user-defined type (UDT) code generation (`emit`, `parse`), era-idiomatic serialization/deserialization (`serde`), and lossless trivia-preserving surgical synchronization (`sync`) across **all 10 standardized COBOL dialects (`COBOL-60` through `COBOL-2023`)**.

---

## Table of Contents

1. [Design Principles](#1-design-principles)
2. [End-to-End Compiler & Synchronization Pipeline](#2-end-to-end-compiler--synchronization-pipeline)
3. [Subsystem Breakdown](#3-subsystem-breakdown)
4. [Multi-Era COBOL Dialect Architecture (1960–2023)](#4-multi-era-cobol-dialect-architecture-19602023)
5. [Memory Safety, Tagged Envelopes & Unified Error Taxonomy](#5-memory-safety-tagged-envelopes--unified-error-taxonomy)
6. [Surgical CST Synchronization (`sync`)](#6-surgical-cst-synchronization-sync)
7. [Self-Hosted Verification & 100% Quality-Gate Pipeline](#7-self-hosted-verification--100-quality-gate-pipeline)
8. [Repository Layout](#8-repository-layout)

---

## 1. Design Principles

1. **100% Self-Contained ANSI COBOL-85 Host Baseline**: Every core module, lexer, parser, IR transformer, code generator, CLI driver, and quality-gate verifier is written in portable, fixed-format ANSI COBOL-85 (`--fixed -std=cobol85 -Wall -Wextra -Werror -Wstrict-typing -Wtruncate -Wcall-params`) with **zero external C runtime dependencies** beyond the standard COBOL runtime (`libcob`).
2. **Zero Dynamic Heap Allocation**: `cdd-cobol` eliminates dynamic heap fragmentation, leaks, and use-after-free hazards entirely through deterministic, bounds-checked fixed-capacity pools (`src/core/CDDAREN.cbl`) and 1 MiB byte-stream envelopes (`CDD-BUF`).
3. **Lossless Red/Green Concrete Syntax Tree (CST)**: Every byte of an existing COBOL source program or copybook—columns 1–6 sequence numbers, column 7 indicators (`*`, `/`, `-`, `D`), columns 73–80 card identification tags, `REMARKS.` and `NOTE` paragraphs, `*>` inline comments, blank lines, and LF/CRLF line endings—is captured in a contiguous token+trivia stream (`CDD-CTOK-STREAM`) so surgical updates never reformat untouched lines.
4. **Strong Typing & Single Unified Error Enum**: Every cross-module copybook envelope carries an 8-byte ASCII magic tag (`CDDOPT01`, `CDDBUF01`, `CDDIR001`, `CDDCST01`, `CDDERR01`, `CDDPTH01`, `CDDAGV01`, `CDDDLR01`) verified at entry, and every fallible subprogram reports status exclusively through `01 CDD-ERROR` ([`src/include/cdd-err.cpy`](src/include/cdd-err.cpy)) without panicking via `STOP RUN`.

---

## 2. End-to-End Compiler & Synchronization Pipeline

`cdd-cobol` centers on two lossless data structures stored in fixed-capacity pools:

- **Canonical Intermediate Representation (`CDD-IR` in [`src/include/cdd-ir.cpy`](src/include/cdd-ir.cpy))**: A bidirectional schema graph holding up to 256 hierarchical fields (groups, alphanumeric strings, `PIC U` UTF-8, `PIC N` National, signed/unsigned integers, fixed-point decimals, binary floats, IEEE decimal floats, booleans, fixed/`OCCURS DEPENDING ON`/`OCCURS DYNAMIC` arrays, `REDEFINES`/`66 RENAMES`, defaults, bounds, and docstrings) plus 256 level-`88` / JSON enum entries.
- **Lossless Red/Green Concrete Syntax Tree (`CDD-CST` in [`src/include/cdd-cst.cpy`](src/include/cdd-cst.cpy))**: A 512-node syntax tree partitioning the contiguous token+trivia stream produced by `CDDCLEX` so 100% of original bytes round-trip untouched during surgical synchronization.

```mermaid
flowchart LR
    subgraph CLI_SDK["Entry Points"]
        CLI["CLI: CDDCLI / CDDCLIA / CDDCLIH\n+ Raw Byte/Atomic I/O (CDDIO)"]
        SDK["Public SDK (include/cdd-cobol.cpy)\nCDDEMIT | CDDPARS | CDDSERD | CDDSYN"]
    end

    subgraph JSON_PIPE["JSON & Schema Pipeline (src/json/)"]
        JLEX["CDDJLEX\nRFC 8259 Lexer"] --> JPAR["CDDJPAR\nNon-Recursive DOM Parser"]
        JPAR --> JSCH["CDDJSCH\nDraft 2020-12 / OpenAPI 3.x"]
        JPAR --> JINF["CDDJINF\nSample JSON Type Inferrer"]
        JEMT["CDDJEMT\nSchema / Sample / DOM Emitter"]
    end

    subgraph IR_CORE["Canonical IR & Differ (src/ir/ & src/cobol/CDDDIAL)"]
        J2IR["CDDJ2IR + CDDNAM\n30/63-char Dialect Naming"]
        IR["CDD-IR\n(256 Fields, 256 Enums)"]
        C2IR["CDDC2IR\nCST -> IR + Back-Links"]
        IRDF["CDDIRDF\nOrdered Structural Differ"]
        DIAL["CDDDIAL\n10-Dialect Capability Matrix\n& Reserved Words"]
    end

    subgraph COBOL_PIPE["Lossless COBOL CST & Codegen (src/cobol/ & src/codegen/)"]
        CLEX["CDDCLEX\n10-Dialect Trivia Lexer"] --> CSTB["CDDCSTB + CDDCPIC + CDDCPRO\nRed/Green CST Builder"]
        CSTB --> CSTS["CDDCSTS\nKEEP/DELETE/SYNTH/SPLICE Serializer"]
        GENU["CDDGENU\nOp 0: Emit 10-Dialect UDT"]
        GENJ["CDDGENJ\nOp 1: Parse UDT -> JSON"]
        GENS["CDDGENS\nOp 2: Emit to_json/from_json"]
        SYNC["CDDSYNC\nOp 3: Surgical CST Patcher"]
    end

    CLI --> SDK
    SDK --> J2IR
    SDK --> GENJ
    SDK --> GENS
    SDK --> SYNC

    JSCH --> J2IR
    JINF --> J2IR
    J2IR --> IR
    DIAL -.-> J2IR
    DIAL -.-> GENU
    DIAL -.-> GENS

    IR --> GENU
    IR --> GENS
    IR --> JEMT
    CLEX --> GENJ
    CSTB --> C2IR
    C2IR --> IR
    C2IR --> IRDF
    IR --> IRDF
    IRDF --> SYNC
    SYNC --> CSTS
```

---

## 3. Subsystem Breakdown

| Directory | Subprograms | Responsibilities |
| :--- | :--- | :--- |
| [`src/core/`](src/core/) | `CDDAREN`, `CDDERRF`, `CDDIO`, `CDDSTR`, `CDDTYPV` | Bounds-checked pool initialization (`CDDAREN`), unified error construction and formatting (`CDDERRF`), raw `CBL_*` byte-stream I/O, `-` stdin/stdout, and `.cdd.tmp` atomic `--in-place` swaps (`CDDIO`), RFC 8259 string escaping / `\uXXXX` UTF-8 decoding / case conversion (`CDDSTR`), and runtime 8-byte envelope tag & subscript validation (`CDDTYPV`). |
| [`src/json/`](src/json/) | `CDDJLEX`, `CDDJPAR`, `CDDJSCH`, `CDDJINF`, `CDDJEMT` | Full RFC 8259 JSON lexer (`CDDJLEX`), non-recursive stack-driven DOM parser (`CDDJPAR`), Draft 2020-12 / OpenAPI 3.x Schema resolver supporting `$defs`/`definitions`/`$ref` with cycle detection (`CDDJSCH`), sample JSON type/nullability inferrer (`CDDJINF`), and deterministic pretty/compact JSON & Schema emitter (`CDDJEMT`). |
| [`src/cobol/`](src/cobol/) | `CDDDIAL`, `CDDCLEX`, `CDDCSTB`, `CDDCPIC`, `CDDCPRO`, `CDDCSTS` | 10-dialect capability matrix and era-sensitive reserved-word registry (`CDDDIAL`), fixed/free trivia-capturing COBOL lexer (`CDDCLEX`), Red/Green Data & Procedure Division CST builder (`CDDCSTB`, `CDDCPRO`), `PIC`/`PICTURE`/`SIZE`/`USAGE` normalizer (`CDDCPIC`), and trivia-preserving CST serializer (`CDDCSTS`). |
| [`src/ir/`](src/ir/) | `CDDJ2IR`, `CDDC2IR`, `CDDNAM`, `CDDIRDF` | JSON Schema / inferred DOM to `CDD-IR` mapper (`CDDJ2IR`), COBOL CST to `CDD-IR` extractor with CST node back-links and `* @json-name` comment overrides (`CDDC2IR`), bidirectional JSON <-> 30/63-char COBOL identifier converter and keyword escaper (`CDDNAM`), and structural differ producing ordered `KEEP`, `MODIFY`, `INSERT`, and `REMOVE` operations (`CDDIRDF`). |
| [`src/codegen/`](src/codegen/) | `CDDGENU`, `CDDGENJ`, `CDDGENS`, `CDDSYNC` | 10-dialect UDT generator emitting 100% doc-covered `01` records, `IS TYPEDEF STRONG`, or `CLASS-ID` (`CDDGENU`); `CDD-IR` to JSON Schema (with optional `x-cobol` fidelity extension) or sample JSON emitter (`CDDGENJ`); 10-dialect `to_json`/`from_json` generator (`CDDGENS`); and surgical trivia-preserving CST patcher (`CDDSYNC`). |
| [`src/sdk/`](src/sdk/) | `CDDEMIT`, `CDDPARS`, `CDDSERD`, `CDDSYN` | Public `CALL`-able SDK subprograms corresponding to Operations 0 (`emit`), 1 (`parse`), 2 (`serde`), and 3 (`sync`), exposed via [`include/cdd-cobol.cpy`](include/cdd-cobol.cpy). |
| [`src/cli/`](src/cli/) | `CDDCLIA`, `CDDCLIH`, `CDDCLI` | Subcommand and option flag parser (`CDDCLIA`), `--help` / `--version` / diagnostic presenter (`CDDCLIH`), and main CLI driver (`CDDCLI`) mapping `01 CDD-ERROR` categories to deterministic process exit codes (`0`, `1`, `2`, `3`). |
| [`tools/`](tools/) | `CDDDOCC`, `CDDTYPC`, `CDDINST`, `CDDCOVR`, `CDDCOVC` | Self-hosted ANSI COBOL-85 quality-gate verifiers enforcing 100% documentation coverage (`CDDDOCC`), strong typing and single-error discipline (`CDDTYPC`), source-level function/line/branch probe instrumentation (`CDDINST` + `CDDCOVR`), and 100% coverage enforcement (`CDDCOVC`). |

---

## 4. Multi-Era COBOL Dialect Architecture (1960–2023)

`CDDDIAL` models 63 years of COBOL standardization across four historical eras, controlling maximum identifier lengths (30 vs. 63 characters), legal source formats (Fixed-72 vs. Free), reserved-word escaping, data clauses, and `serde` code generation idioms:

```mermaid
flowchart TB
    subgraph E1["Era I: Early CODASYL (1960-1965)\nCOBOL-60, COBOL-61, COBOL-61 Extended, COBOL-65"]
        E1_F["Fixed-72 | Sequence Cols 1-6 | REMARKS. & NOTE\nPICTURE IS / SIZE | REDEFINES (61+) | 66 RENAMES & CALL (61 Ext+) | INDEXED BY & SEARCH (65+)"]
        E1_S["UDT: 01 Record\nSerde: PERFORM Sections + EXAMINE / COMPUTE / SEARCH"]
    end

    subgraph E2["Era II: ANSI Classical (1968-1974)\nCOBOL-68, COBOL-74"]
        E2_F["Fixed-72 | Col-7 *, /, D Indicators | 01-49, 66, 77, 88\nSEARCH ALL (68+) | OCCURS DEPENDING ON & INSPECT / STRING / UNSTRING (74+)"]
        E2_S["UDT: 01 Record with ODO & Level-88 Enums\nSerde: CALL ... USING Subprograms + STRING / UNSTRING"]
    end

    subgraph E3["Era III: Structured ANSI (1985)\nCOBOL-85"]
        E3_F["Fixed-72 | GLOBAL / EXTERNAL | Table VALUE Clauses\nEND-IF / END-EVALUATE / END-PERFORM / END-CALL | Reference Modification"]
        E3_S["UDT: Structured 01 Record (Default Baseline)\nSerde: Structured Subprograms with Reference Modification"]
    end

    subgraph E4["Era IV: Modern ISO (2002-2023)\nCOBOL-2002, COBOL-2014, COBOL-2023"]
        E4_F["Fixed or Free Format | *> Inline Comments | 63-Char Identifiers\nIS TYPEDEF STRONG & CLASS-ID (2002+) | OCCURS DYNAMIC & FLOAT-DECIMAL (2014+) | PIC U UTF-8 & JSON Verbs (2023)"]
        E4_S["UDT: 01 Record | IS TYPEDEF STRONG | CLASS-ID\nSerde: FUNCTION-ID | METHOD-ID | ISO JSON GENERATE / JSON PARSE (or --pure-cobol)"]
    end

    E1 --> E2 --> E3 --> E4
```

### Complementary Role Alongside C-to-COBOL FFI Generators

Within larger COBOL systems, `cdd-cobol` complements C89 FFI binding generators (such as [`cdd-c`](https://github.com/SamuelMarks/cdd-c)):

- **Domain Schema & Mainframe Copybook Sync (`cdd-cobol`)**: Operates purely in COBOL to convert OpenAPI 3.x / Draft 2020-12 JSON Schemas or sample JSON payloads into idiomatic COBOL domain UDTs (`01` records, `IS TYPEDEF STRONG`, `CLASS-ID`) and pure-COBOL `to_json` / `from_json` routines, and surgically updates existing `.cbl`/`.cpy` sources in-place while preserving 100% of trivia.
- **Downstream Copybook Consumption**: Every copybook emitted or synchronized by `cdd-cobol` carries 100% doc-coverage tags (`@file`, `@record`, `@field`) and standard `PIC` / `USAGE` / level-`88` clauses directly consumable by COBOL compilers and reflection tools across any era.

---

## 5. Memory Safety, Tagged Envelopes & Unified Error Taxonomy

### Tagged Envelope Architecture

Because ANSI COBOL-85 passes `LINKAGE SECTION` parameters by reference without compile-time Nominal Struct checking across separate compilation units, every public and internal envelope in `cdd-cobol` begins with an 8-byte ASCII magic tag verified at runtime by `CDDTYPV` / entry guards:

```mermaid
classDiagram
    class cdd_cobol_Envelopes {
        <<Pure COBOL-85 Fixed Pools>>
        +CDD_SDK_VERSION_HDR = CDDVER01
        +CDD_SDK_OPTS = CDDOPT01
        +CDD_BUF = CDDBUF01 [1 MiB]
        +CDD_PATH_REQ = CDDPTH01
        +CDD_DIAL_REQ = CDDDLR01
        +CDD_IR = CDDIR001 [256 fields, 256 enums]
        +CDD_CST = CDDCST01 [512 nodes]
        +CDD_ERROR = CDDERR01 [52 variants]
    }
```

### Unified `01 CDD-ERROR` Variant Ranges (`src/include/cdd-err.cpy`)

All 52 status variants live in a single strongly-typed `01 CDD-ERROR` record carrying `CDD-ERR-CODE`, level-`88` condition predicates, 1-based `CDD-ERR-LINE`, `CDD-ERR-COL`, `CDD-ERR-OFFSET`, `CDD-ERR-DIALECT`, 8-character `CDD-ERR-SUBPROG`, and 256-byte `CDD-ERR-MESSAGE`:

| Code Range | Domain | Variant Count | Representative Level-`88` Conditions |
| :--- | :--- | :---: | :--- |
| `0000` | Success | 1 | `CDD-OK` |
| `1001..1010` | RFC 8259 JSON Lexer & DOM | 10 | `CDD-ERR-JSON-EOF`, `CDD-ERR-JSON-BAD-TOKEN`, `CDD-ERR-JSON-BAD-UNICODE`, `CDD-ERR-JSON-DEPTH-LIMIT`, `CDD-ERR-JSON-CAPACITY` |
| `1101..1106` | JSON Schema & Sample Inference | 6 | `CDD-ERR-SCHEMA-INVALID-ROOT`, `CDD-ERR-SCHEMA-UNRESOLVED-REF`, `CDD-ERR-SCHEMA-REF-CYCLE`, `CDD-ERR-INFER-EMPTY-CONFLICT` |
| `2001..2011` | COBOL Lexer, `PIC` & CST | 11 | `CDD-ERR-COB-BAD-INDICATOR`, `CDD-ERR-COB-LINE-OVERFLOW`, `CDD-ERR-COB-INVALID-PIC`, `CDD-ERR-COB-DIALECT-DISALLOWED` |
| `3001..3005` | Canonical IR & Structural Diff | 5 | `CDD-ERR-IR-CAPACITY`, `CDD-ERR-IR-NAME-COLLISION`, `CDD-ERR-IR-IDENTIFIER-LEN`, `CDD-ERR-DIFF-TARGET-MISSING` |
| `4001..4006` | Code Generation & Surgical Sync | 6 | `CDD-ERR-GEN-BUF-OVERFLOW`, `CDD-ERR-GEN-INVALID-UDT-KIND`, `CDD-ERR-SYNC-UDT-NOT-FOUND`, `CDD-ERR-SYNC-AMBIGUOUS-UDT` |
| `5001..5010` | CLI Argument Parsing & Raw I/O | 10 | `CDD-ERR-CLI-NO-SUBCOMMAND`, `CDD-ERR-CLI-CONFLICT-FLAGS`, `CDD-ERR-IO-OPEN-READ`, `CDD-ERR-IO-ATOMIC-RENAME` |
| `9001..9003` | Runtime Type & Bounds Guards | 3 | `CDD-ERR-TYPE-TAG-MISMATCH`, `CDD-ERR-BOUNDS-OUT-OF-RANGE`, `CDD-ERR-UNINITIALIZED-ARENA` |

---

## 6. Surgical CST Synchronization (`sync`)

When `CDDSYN` (`cdd-cobol sync`) updates an existing COBOL file against an evolved JSON Schema or sample JSON payload:

1. **Lossless Parse (`CDDCLEX` -> `CDDCSTB` -> `CDDC2IR`)**: The existing COBOL file is lexed into contiguous token+trivia slices (`CDD-CTOK-STREAM`) and assembled into `CDD-CST` nodes with bidirectional links to extracted `CDD-IR` fields. If the input contains no changes relative to the target schema, `CDDCSTS` reproduces the input **byte-for-byte**.
2. **Ordered Structural Diff (`CDDIRDF`)**: Compares extracted COBOL IR against target JSON IR, classifying each field into `KEEP`, `MODIFY` (e.g., widened `PIC`, changed `OCCURS` count, updated level-`88` values), `INSERT`, or `REMOVE` while honoring `* @json-name <wireName>` annotations.
3. **Four-Mode Patch Serialization (`CDDSYNC` -> `CDDCSTS`)**: Annotates each `CDD-CST-NODE` with:
   - `PM-KEEP` (`0`): Emit original slice bytes verbatim (preserving sequence numbers cols 1–6, inline/leading comments, and card tags cols 73–80).
   - `PM-DELETE` (`1`): Excise obsolete field definition while keeping surrounding division/record trivia intact.
   - `PM-SYNTH` (`2`): Synthesize only the modified `PIC` / `USAGE` / `OCCURS` clause in-place using the file's detected indentation and LF/CRLF convention.
   - `PM-SPLICE` (`3`): Append newly inserted fields (with generated `* @field` doc comments) or regenerated `<UDT>-TO-JSON` / `<UDT>-FROM-JSON` paragraphs while preserving any paragraph annotated with `* @cdd-keep`.

---

## 7. Self-Hosted Verification & 100% Quality-Gate Pipeline

`cdd-cobol` enforces its own documentation, typing, formatting, and branch-coverage gates via self-hosted COBOL tools paired with Python AST and LCOV analyzers:

```mermaid
flowchart LR
    subgraph S1["1. Policy & Formatting"]
        P1["check-git-policy.sh\nformat-code.py --check\n(72-col COBOL margins, UTF-8, LF)"]
        P2["ShellCheck (--severity=style)\nyamllint + actionlint + jq"]
    end

    subgraph S2["2. 100% Docs & Strong Typing"]
        D1["bin/cdd-doc-check (CDDDOCC)\n100% COBOL file/module/record/\nfield/subprogram/param docs"]
        D2["bin/cdd-type-check (CDDTYPC)\n8B tags, CALL contracts,\nsingle CDD-ERROR discipline"]
        D3["check-python-quality.py\n100% Python AST docs & types,\nRuff, mypy --strict, Markdown links"]
    end

    subgraph S3["3. 10-Dialect & E2E Suites"]
        T1["29 Unit Suites (tests/unit/)\n3 10-Dialect Golden/Exec Suites\nSurgical Sync & CLI E2E Suites"]
        T2["Python Tooling Unit Suite\n(tests/python/)"]
    end

    subgraph S4["4. 100% Fn / Line / Branch Coverage"]
        C1["bin/cdd-inst + CDDCOVR +\nbin/cdd-cov-check + cobc --coverage / lcov\n(100% COBOL fn, line, branch)"]
        C2["coverage.py --branch +\ncheck-python-quality.py --verify-fn-coverage\n(100% Python fn, line, branch)"]
    end

    S1 --> S2 --> S3 --> S4
```

---

## 8. Repository Layout

```text
cdd-cobol/
├── ARCHITECTURE.md                 # Architectural blueprint & Mermaid pipeline diagrams
├── README.md                       # Overview, 10-dialect matrix, quickstart & badges
├── USAGE.md                        # Complete CLI flag reference, SDK guide & troubleshooting
├── Makefile                        # Builds libcddcobol.a, bin/cdd-cobol & quality gates
├── include/
│   └── cdd-cobol.cpy               # Public SDK umbrella copybook
├── src/
│   ├── include/                    # Internal tagged copybook envelopes (cdd-err.cpy, cdd-ir.cpy, ...)
│   ├── core/                       # CDDAREN, CDDERRF, CDDIO, CDDSTR, CDDTYPV
│   ├── json/                       # CDDJLEX, CDDJPAR, CDDJSCH, CDDJINF, CDDJEMT
│   ├── cobol/                      # CDDDIAL, CDDCLEX, CDDCSTB, CDDCPIC, CDDCPRO, CDDCSTS
│   ├── ir/                         # CDDJ2IR, CDDC2IR, CDDNAM, CDDIRDF
│   ├── codegen/                    # CDDGENU, CDDGENJ, CDDGENS, CDDSYNC
│   ├── sdk/                        # CDDEMIT, CDDPARS, CDDSERD, CDDSYN
│   └── cli/                        # CDDCLIA, CDDCLIH, CDDCLI
├── tools/                          # Self-hosted quality enforcers (CDDDOCC, CDDTYPC, CDDINST, CDDCOVR, CDDCOVC)
├── scripts/                        # Formatting, lint, test, 100% coverage & README shield scripts
└── tests/
    ├── unit/                       # 29 per-module unit test suites
    ├── dialects/                   # 10-dialect golden conformance & runtime serde execution suites
    ├── sync/                       # Lossless trivia-preservation & surgical diff regression suite
    ├── cli/                        # In-process & black-box subprocess CLI E2E test suite
    ├── python/                     # Unit tests for scripts/*.py (100% fn/line/branch coverage)
    └── fixtures/                   # Golden JSON Schemas, COBOL-60..2023 corpus & stdio fixtures
```
