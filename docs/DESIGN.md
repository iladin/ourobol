# How ourobol works

ourobol is one COBOL program, `src/ourobol.cob`. It reads `ouro-in.cob`
and writes `ouro-out.c` in its working directory (`bin/ourobol-c` hides
that). The C includes `rt/ouro.h` and nothing else.

## Passes

1. **LEX-ALL** reads the source line by line and fills `TK-TABLE`: type,
   position of the text in `TX-HEAP`, length, line and column. Words are
   upper-cased; literals keep their case, with doubled quotes collapsed. The
   word after `PIC` is read raw, so `X(5)` stays one token.
2. **PARSE-ID-DIV, PARSE-ENV-DIV, PARSE-DATA-DIV** read the first three
   divisions into the file table (`F-TABLE`) and the data table
   (`D-TABLE`): level, parent, class, digits, sign, `OCCURS`,
   `REDEFINES`, the token of the `VALUE`.
3. **LAYOUT-DATA** works out lengths bottom-up (a group is the sum of its
   children times their `OCCURS`) and offsets top-down. Each FD's records
   share one area as long as the longest.
4. **SCAN-PARAS** numbers the paragraphs and sections: any word in Area A
   (columns 8-11) of the PROCEDURE DIVISION.
5. **GEN-PROLOGUE, GEN-INIT, GEN-PROC** write C. The PROCEDURE DIVISION is
   read once, a statement at a time, and C comes out as it goes.

COBOL paragraphs can't recurse and have no locals, so the parser can't be
recursive descent. Expressions and conditions use shunting-yard with
explicit stacks (`ES-`/`OS-` and `CS-`/`CO-`), and nesting of statements
is a scope stack (`SC-TABLE`: if, else, inline perform, evaluate, read).
A period closes every open scope; `END-IF` and friends close theirs.

Helpers pass text through seven builders (`BLD-T`), and each paragraph
that builds text owns one, so `PARSE-OPND` (builder 1) can call
`PARSE-MINI` (builder 2) in the middle of an address.

## The generated C

- **Storage** is `static unsigned char ws[N]`, laid out exactly as the DATA
  DIVISION says, so group moves, `REDEFINES` and reference modification are
  plain byte operations.
- **Numbers** are stored as GnuCOBOL stores them. `USAGE DISPLAY` is
  ASCII digits, sign overpunched on the last byte (`0x70 + digit` when
  negative). `PACKED-DECIMAL` is two digits a byte with the sign in the
  last nibble (`C`, `D`, or `F` when unsigned). `BINARY` is big-endian
  and cut to its digits; `COMP-5` and `BINARY-CHAR` and the like are in
  the machine's byte order and only wrap around at their size. `rt_gz`
  reads any of them into a 128-bit integer and `rt_sz` stores one,
  truncating as COBOL does. Their third argument says which: a DISPLAY
  item's sign flag, `0` or `1`, so DISPLAY items compile as they always
  did, or `RT_P`, `RT_B` or `RT_N` of the digits and sign flag.
- **Arithmetic** is `rt_add`, `rt_sub`, `rt_mul`, `rt_div`, `rt_pow`, which
  stop the program on 128-bit overflow. A quotient stored directly in an
  integer item truncates, which is what COBOL does too.
- **Decimals** keep their digits in storage like any number, and the
  compiler knows each item's scale (the digits after `V`). An expression
  whose operands are all integers and that uses no quotient in further
  arithmetic is still plain integer C, so integer programs (ourobol
  among them) compile exactly as before. Anything else runs on `rtd`, a
  128-bit integer with a scale: `rt_dk` makes one from a scaled value,
  `rt_dadd`, `rt_dsub`, `rt_dmul`, `rt_ddiv`, `rt_dpow` combine them, and
  `rt_dsz` stores one, truncating or `ROUNDED`. A quotient keeps as many
  digits as fit in 38, which is where GnuCOBOL's own results come from:
  `1 / 3 * 3` is `0.99...`, not 1. `rt_drem` is `REMAINDER` (the dividend
  less the quotient, cut to its item's decimal places, times the divisor),
  and `rt_mvanv` is a `MOVE` of alphanumeric text into a decimal item.
  Each value the compiler builds carries one byte that says which of the
  three it is: an integer, an integer quotient `rt_div(a, b)` that may
  still turn into `rt_dq(a, b)`, or an `rtd`.
- **Paragraphs** are C labels `P_n:` in one `main`. `PERFORM` pushes a
  return address (`&&R_k`, GNU C's labels as values) and the number of the
  last paragraph of the range, then jumps. The end of every paragraph
  (`E_n:`) pops and returns if the top of the stack ends there, and falls
  through otherwise. That gives `PERFORM THRU`, sections, fall-through and
  `GO TO` the semantics they have in GnuCOBOL.
- **Loops** are C `for` loops. `n TIMES` counts in `rt_tm[k]`, one counter
  per `PERFORM`, because a C local would end its life when control jumps
  out to the performed paragraph.
- **Subscripts and reference modification** are checked at run time
  (`rt_ix`, `rt_rs`, `rt_rl`).
- **String statements** run in the runtime: `rt_ssq`/`rt_ssd` for
  `STRING`, `rt_usd`/`rt_usn` for `UNSTRING`, `rt_it`/`rt_ir`/`rt_irun`
  and `rt_icv` for `INSPECT`. `STRING` and `UNSTRING` name their sending
  items before the receiving item, which the runtime needs first, so the
  C jumps ahead to set the receiving item up and back again (`goto SI_n;
  SB_n: ... SI_n: rt_ssb(...); goto SB_n;`), and the compiler never has
  to hold a statement's C back. `UNSTRING` moves each field with the
  ordinary `MOVE` code, so a numeric receiving item reads it as `MOVE`
  would.

## Self-hosting

`make` builds stage 0 with gcobol, lets stage 0 translate ourobol, builds
that (stage 1), lets stage 1 translate ourobol, and compares the two C
files. They must be identical: stage 0 and stage 1 are different
implementations of the same COBOL program, one compiled by gcobol and one
by ourobol, so any disagreement is a bug in one of the two compilers.
`make ddc` does the same with every other bootstrap compiler. This is
David A. Wheeler's diverse double-compiling.
