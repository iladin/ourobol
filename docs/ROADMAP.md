# Roadmap

ourobol compiles itself and the programs in `tests/`. It does not yet
compile most programs other people write, or any of the ones
[crustsmith](https://github.com/iladin/crustsmith) generates to test COBOL
compilers. The milestones below close that gap in the order the refusal
tally (milestone 1) says pays off soonest. Anything not done yet is
refused with a message that names it.

## Rules for every milestone

- `make`, `make test` and `make ddc` stay green. The fixpoint never breaks,
  not even for one commit.
- A feature lands with tests in `tests/` whose expected output comes from
  GnuCOBOL 3.2 (`make expected`). gcobol 16 must agree, or the
  disagreement is written down as a stage-0 bug, as the `DIVIDE` remainder
  one is.
- **Supporting a feature is not using it.** `src/ourobol.cob` keeps to the
  subset it uses today until every compiler in the bootstrap table can
  build the new form. Otherwise
  [cobol2rust#10](https://github.com/iladin/cobol2rust/issues/10) and
  [ferrobol#6](https://github.com/iladin/ferrobol/issues/6) never finish.
- What is still missing keeps failing loudly. A milestone that adds half
  of a feature refuses the other half by name.
- `make demand` runs again after every milestone, and its numbers here are
  updated in the same pull request.

## 1. Refusal tally (done)

`make demand CRUSTSMITH=path/to/crustsmith` generates crustsmith seeds 1 to
500 and runs two tools over them:

- `tools/demand.sh DIR` compiles each program and counts the refusal it
  stops on. That is exact, but it only sees the first refusal, and the
  DATA DIVISION comes first.
- `tools/census.py DIR` counts, with regular expressions, how many
  programs use each roadmap feature at all, and how many would compile
  after each milestone in a given order. That sees everything, but it is
  an estimate.

Both run in about ten seconds. Results at ourobol `8cc9a39` and crustsmith
`1745b75` on 2026-12-18, built with GnuCOBOL 3.1.2:

**crustsmith's full mix** (`make demand DEMAND_FLAGS=`): 0 of 500 compile.
Every program stops at its first `SELECT`, because every program has a
file without `ORGANIZATION IS LINE SEQUENTIAL`. The census:

| Feature | Programs |
|---|---|
| files that are not `LINE SEQUENTIAL` | 100% |
| `STRING`, `UNSTRING` or `INSPECT` | 100% |
| `SORT` | 99.8% |
| a `V` in a `PICTURE` | 94.2% |
| `BINARY`, `COMP-5`, `BINARY-LONG` and the like | 83.4% |
| `PACKED-DECIMAL` | 68.4% |
| level 88 `VALUE ... THRU` | 68.4% |
| `SPECIAL-NAMES CLASS` | 47.0% |
| `CALL` or several programs | 46.6% |
| edited pictures, `ROUNDED`, `ON SIZE ERROR`, `SEARCH`, functions, continuation lines | 0% |

**crustsmith with every switch it has turned off** (`make demand`, the
default): still 0 of 500 compile. Decimals, packed storage and string
statements cannot be switched off.

| First refusal | Programs |
|---|---|
| `PICTURE symbol not supported` (a `V`) | 378 |
| `unsupported clause` (`PACKED-DECIMAL`) | 110 |
| `unsupported statement` (`STRING`, `UNSTRING`, `INSPECT`) | 8 |
| `VALUE needs a literal` (a bug, below) | 3 |
| `a quotient used in more arithmetic` | 1 |

The census of the same programs: string statements are in 100%, decimals
in 95.2%, packed storage in 61.2%. After string statements alone, 1.8% would
compile; after decimals too, 38.6%; after packed storage too, all 500.

**Bug found:** a string literal whose text is a clause word,
`VALUE "VALUE"`, is refused, because the clause check compares the token's
text without looking at its type. 1% of seeds hit it. Fixed in #3.

**What this changed:** string statements moved up from fifth to third,
fuzzing moved up from last to fifth, and edited pictures moved down,
because crustsmith never writes them. Real programs use them heavily, so
they stay on the list.

## 2. Decimals (done, but for `P`)

- `PIC 9V99`, `S9(n)V9(m)`, `P`, decimal literals, `ROUNDED`.
- Numbers become scaled integers. Intermediates keep the fraction of a
  quotient (in `__int128` where 64 bits is not enough), so the "quotient
  used in more arithmetic" refusal goes away.
- `MOVE` aligns on the decimal point, and `DISPLAY` prints what GnuCOBOL
  prints.

**Done when** `tests/fail/decimal.cob` and `tests/fail/quotient.cob` have
moved to `tests/` and pass, new tests cover `ROUNDED`, negative scaled
values, chains of division and decimal `MOVE` in both directions, and no
program in `make demand` stops on a decimal.

**Done** in #4: tests 13 to 15 and two refusal tests; no program in
`make demand` stops on a decimal (378 did). Intermediates are 38-digit
scaled integers, so `1 / 3 * 3` is 0.99 here as in GnuCOBOL. `P` in a
`PICTURE` is still refused by name: GnuCOBOL 3.1.2 prints `P` items in
ways that need their own tests, and crustsmith never writes one.

## 3. String statements (done)

`STRING` (with `POINTER` and `ON OVERFLOW`), `UNSTRING` (`DELIMITED BY
[ALL]` lists, `COUNT`, `TALLYING`), `INSPECT` (`TALLYING`, `REPLACING`,
`CONVERTING`).

**Done when** each statement's tests match GnuCOBOL, including a `STRING`
that must leave the rest of its receiver alone (a bug crustsmith found in
cobol2rust), and no program in `make demand` stops on one.

**Done**: tests 18 to 20 match GnuCOBOL 3.1.2, test 18 with a `STRING`
that leaves the rest of its receiver alone, and `make demand` compiles
all 500 programs. Run against GnuCOBOL as they are generated, 455 of the
500 give the same output. The other 45 all do arithmetic on text written
into a number through `REDEFINES` (the ones checked did), where the two
read the bytes differently. Without `REDEFINES` (`--no-redefines`), 900
of 900 programs match. Found on the way and fixed: a `MOVE` of a data
item's text into a number now reads it as GnuCOBOL does at run time,
`DIVIDE ... GIVING x REMAINDER y` reads its operands before storing `x`,
and an unsigned `COMP-5` item wraps below zero only in `ADD` and
`SUBTRACT`, as in GnuCOBOL.

## 4. Packed and binary storage (done)

- `PACKED-DECIMAL`/`COMP-3` first, since crustsmith can't leave it out,
  then `BINARY`/`COMP`, `COMP-5`, `BINARY-CHAR`/`SHORT`/`LONG`/`DOUBLE`,
  with and without a `V`.
- The bytes must be GnuCOBOL's (big-endian `BINARY`, native `COMP-5`,
  sign nibbles `C`/`D`/`F`), because `REDEFINES` and group moves expose
  them.

**Done when** a test that `REDEFINES` each usage as `PIC X(n)` and prints
its bytes in hex matches GnuCOBOL, arithmetic on every usage passes, and
`make demand` compiles all 500 programs.

**Done** in #5, built before milestone 3: test 17 prints every usage's
bytes in hex through `REDEFINES`, test 16 covers arithmetic, truncation
and wraparound, and both match GnuCOBOL 3.1.2. Integer intermediates
became 128-bit, because products of `BINARY-DOUBLE` values overflowed 64.
`make demand` compiled all 500 once milestone 3 was in. Still refused by
name:
`COMP-1`, `COMP-2` and the other float and pointer usages, and a `USAGE`
on a group item.

## 5. Fuzzing ourobol against GnuCOBOL

With milestones 2 to 4 in, the census says every program of crustsmith's
narrow mix compiles. crustsmith gets an `ourobol` profile (today's narrow
switches, then fewer as milestones land) and `crustsmith-diff` gets
ourobol as a compiler. From then on every seed is a test of what ourobol
already does.

**Done when** 1,000 seeds of the `ourobol` profile give no DIFF and no
CRASH against GnuCOBOL 3.2, and this runs in the cross-tool CI.

## 6. Data-description and syntax gaps

Level 88 `VALUE ... THRU` (68% of the full mix), `SPECIAL-NAMES CLASS` and
class conditions (47%), then qualification (`OF`/`IN`), abbreviated
combined relations (`A = 1 OR 2`), `EVALUATE ... ALSO`,
`PERFORM VARYING ... AFTER` and `WITH TEST AFTER`, `ON SIZE ERROR`,
`INITIALIZE`, `MOVE`/`ADD CORRESPONDING`, `GO TO DEPENDING`, continuation
lines, `COPY` (without `REPLACING` at first). Free format last.

**Done when** each has a test, `tests/fail/abbrev.cob` has moved to
`tests/`, the `ourobol` profile no longer needs `--no-conditions` or
`--no-class-names`, and the only refusals left in this group are free
format and `COPY REPLACING`.

## 7. More files

`ORGANIZATION SEQUENTIAL` (fixed-length records, and the default when no
`ORGANIZATION` is written), `SORT ... USING ... GIVING`,
`WRITE ... ADVANCING`, `OPEN I-O` with `REWRITE`, then `RELATIVE` and
`INDEXED` with `INVALID KEY`. The data files only have to work with
ourobol, not open in GnuCOBOL, so `INDEXED` can be a small B-tree in
`rt/ouro.h`.

**Done when** file tests match GnuCOBOL's output for each organization,
and the `ourobol` profile no longer needs `--no-files` or `--no-sort`.

## 8. Programs that call programs

`CALL "literal" USING` (`BY REFERENCE`, `BY CONTENT`), `LINKAGE SECTION`,
`PROCEDURE DIVISION USING`, `EXIT PROGRAM`, `GOBACK`, several programs in
one file (`END PROGRAM`), then nested programs and `IS RECURSIVE`.

This is the one design change on the list. Today a program is one C
`main` with one `PERFORM` stack. Each program becomes a C function with
its own storage and stack, and `main` calls the first one.

**Done when** a test with three programs in one file, passing items both
ways, matches GnuCOBOL, and the `ourobol` profile no longer needs
`--no-calls`. With milestones 6 and 7 that is crustsmith's full mix.

## 9. Edited pictures and intrinsic functions

`Z`, `*`, `,`, `.`, `+`, `-`, `CR`, `DB`, `B`, `0`, `/`, floating
insertion, `BLANK WHEN ZERO`. Then the common functions: `LENGTH`,
`UPPER-CASE`, `LOWER-CASE`, `TRIM`, `REVERSE`, `NUMVAL`, `MOD`, `REM`,
`CURRENT-DATE`. crustsmith writes neither, so these need their own tests
and real programs to check against.

**Done when** a table of edited pictures, each given a positive, a
negative, a zero and a too-long value, prints what GnuCOBOL prints, and
each function has a test.

## 10. Tables

`INDEXED BY`, `SET` on indexes, `SEARCH`, `SEARCH ALL`,
`OCCURS DEPENDING ON`, subscripts inside subscripts.

**Done when** each has a test that matches GnuCOBOL, including
`SEARCH ALL` over a sorted table and an `OCCURS DEPENDING ON` group moved
as a whole.

## Alongside: more bootstrap compilers

The work is in the other repositories:
[cobol2rust#10](https://github.com/iladin/cobol2rust/issues/10) and
[ferrobol#6](https://github.com/iladin/ferrobol/issues/6). The part in
this repository is small: `stage0-cobol2rust` and `stage0-ferrobol` rules
in the `Makefile`, so `make ddc BOOTS="gcobol cobc cobol2rust"` works the
day cobol2rust can build ourobol.

**Done when** the bootstrap table in the README says yes for both.

## Alongside: capacity

ourobol's tables are fixed: 60,000 tokens, 4,000 data items, 3,000
paragraphs, 50 files and a 900,000-byte text heap. Each limit is refused
by name when it is hit.

**Done when** `make` prints how much of each limit ourobol's own source
uses, and a program twice ourobol's size compiles.
