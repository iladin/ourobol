# ourobol

A COBOL compiler written in COBOL, which compiles itself.

```
ourobol.cob --gcobol 16--> stage 0 --(reads ourobol.cob)--> stage1.c --cc--> stage 1
                                    stage 1 --(reads ourobol.cob)--> stage2.c
                                    stage1.c == stage2.c, byte for byte
```

ourobol reads fixed-format COBOL and writes C that any C compiler builds
against one header-only runtime, [`rt/ouro.h`](rt/ouro.h). The compiler is a
single COBOL program, [`src/ourobol.cob`](src/ourobol.cob) (about 4,700
lines). It is written in the subset of COBOL that it compiles, so it can
compile itself.

## Status

- **Self-hosting.** gcobol 16 builds stage 0. Stage 0 translates ourobol to
  C, which builds stage 1. Stage 1 translates ourobol again, and the C is
  identical to what stage 0 wrote. `make` checks this every time.
- **Diverse double-compiling.** A stage 0 built by GnuCOBOL 3.2 writes the
  same C, byte for byte. Two unrelated COBOL compilers agree on what
  ourobol does to its own source (`make ddc`).
- **cobol2rust and ferrobol** can't build ourobol yet. The features they
  need are tracked in their issues (see [Bootstrapping](#bootstrapping)).
- **Tests:** `tests/*.cob`, with expected output from GnuCOBOL. gcobol 16
  agrees on all of them except one known bug (below).

## Build

You need gcobol 16 (or GnuCOBOL 3.x) and a C compiler. Ubuntu 26.04 has both:
`apt install gcobol-16 gnucobol3 gcc make`. [`tools/Dockerfile`](tools/Dockerfile)
is that, as an image.

```
make                      # bootstrap with gcobol 16, check the fixpoint
make BOOT=cobc            # bootstrap with GnuCOBOL instead
make test                 # tests/ through the self-built compiler
make ddc                  # every bootstrap compiler must give the same C
make demand CRUSTSMITH=path/to/crustsmith   # what stops crustsmith's programs
bin/ourobol prog.cob -o prog   # compile your own program
```

## The language

What the compiler itself needs, plus the obvious neighbours. Anything else
is a loud error that names the feature, never silently wrong code.

- Fixed format (columns 8-72, `*` and `/` comment lines, `*>` comments).
- `PIC X(n)`, `A`, `9(n)`, `S9(n)` up to 18 digits, `USAGE DISPLAY`;
  groups, `OCCURS n` (nested, up to 7 dimensions), `REDEFINES`, level 77,
  level 88 with value lists, `VALUE` with literals and figurative
  constants (`SPACES`, `ZEROS`, `QUOTES`, `HIGH-VALUES`, `LOW-VALUES`,
  `ALL "x"`), on groups too.
- `MOVE` (alphanumeric, numeric, group, with COBOL's truncation and
  padding rules), `COMPUTE`, `ADD`, `SUBTRACT`, `MULTIPLY`, `DIVIDE`
  (`GIVING`, `REMAINDER`), `+ - * / **` and unary minus.
- Subscripts (literal, name, name ± literal) and reference modification
  `X(start:len)` with expressions; both are range-checked at run time.
- `IF`/`ELSE`, `EVALUATE` (`TRUE`, `FALSE` or a subject; stacked `WHEN`,
  `THRU`, `OTHER`), conditions with `AND`/`OR`/`NOT` and parentheses,
  class tests (`NUMERIC`, `ALPHABETIC`), sign tests, condition names.
- `PERFORM` paragraphs and sections (`THRU`, `n TIMES`, `UNTIL`, `WITH TEST
  AFTER`, `VARYING`) and inline `PERFORM ... END-PERFORM`; `GO TO`,
  `EXIT PARAGRAPH`/`SECTION`/`PERFORM [CYCLE]`, `CONTINUE`, `SET ... TO
  TRUE`, `STOP RUN`, `GOBACK`, `RETURN-CODE`.
- `LINE SEQUENTIAL` files: `OPEN INPUT`/`OUTPUT`/`EXTEND`, `READ [INTO]
  AT END / NOT AT END`, `WRITE [FROM]`, `CLOSE`, `FILE STATUS`; `DISPLAY`.

- Decimals: `V` in a `PICTURE`, decimal literals, `ROUNDED`, and
  quotients inside expressions, with GnuCOBOL's results for truncation,
  rounding and `REMAINDER`.
- `STRING` (`DELIMITED BY`, `POINTER`, `ON OVERFLOW`), `UNSTRING`
  (`DELIMITED BY [ALL] ... OR ...`, `DELIMITER IN`, `COUNT IN`, `POINTER`,
  `TALLYING IN`, `ON OVERFLOW`) and `INSPECT` (`TALLYING`, `REPLACING`,
  `CONVERTING`, `BEFORE`/`AFTER INITIAL`).
- `PACKED-DECIMAL`/`COMP-3`, `BINARY`/`COMP`/`COMP-4`, `COMP-5` and
  `BINARY-CHAR`/`SHORT`/`LONG`/`DOUBLE` (`SIGNED`, `UNSIGNED`), with
  GnuCOBOL's bytes, so `REDEFINES` and group moves see what they would
  there.

Integer arithmetic is exact 128-bit arithmetic, and an intermediate result
that would overflow stops the program. Once a statement involves a
decimal place, a `ROUNDED` item or a quotient that feeds more arithmetic,
it runs on 38-digit scaled integers instead. The list of what is missing
is [docs/ROADMAP.md](docs/ROADMAP.md).

## Bootstrapping

| Stage-0 compiler | Builds ourobol? | Same C as the self-built compiler? |
|---|---|---|
| gcobol 16.0.1 | yes | yes |
| GnuCOBOL 3.2 | yes | yes |
| cobol2rust | not yet: [iladin/cobol2rust#10](https://github.com/iladin/cobol2rust/issues/10) | — |
| ferrobol | not yet: [iladin/ferrobol#6](https://github.com/iladin/ferrobol/issues/6) | — |

Known stage-0 bug: gcobol 16 stores 0 as the remainder of `DIVIDE -100 BY 7
GIVING Q REMAINDER R` (it should be -2). ourobol's source never divides a
negative number, so the bootstrap is unaffected; `tests/02_arith` shows it.

## How it works

[docs/DESIGN.md](docs/DESIGN.md). In short: working storage is one C byte
array laid out exactly as the DATA DIVISION says, numeric items are ASCII
digits with the sign overpunched GnuCOBOL's way, every paragraph is a C
label, and `PERFORM` pushes a return address (`&&label`, GNU C) and the
number of the paragraph that ends the range.
