       IDENTIFICATION DIVISION.
       PROGRAM-ID. OUROBOL.
      *----------------------------------------------------------------
      * ourobol: a COBOL compiler written in COBOL.
      *
      * Reads ouro-in.cob (fixed format) and writes ouro-out.c, which
      * any C compiler builds against rt/ouro.h. It compiles itself:
      * the snake is eating its tail, and the tail compiles.
      *
      * Passes: LEX-ALL tokenizes the whole source, PARSE-*-DIV read
      * the first three divisions into tables, LAYOUT-DATA assigns
      * every item its byte offset, SCAN-PARAS numbers the paragraphs,
      * and GEN-PROC walks the PROCEDURE DIVISION once, writing C as
      * it goes. COBOL paragraphs have no locals and cannot recurse,
      * so every helper talks through the scratch items below. Read
      * the comment above a paragraph before calling it.
      *----------------------------------------------------------------
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SRC-FILE ASSIGN TO "ouro-in.cob"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OUT-FILE ASSIGN TO "ouro-out.c"
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD SRC-FILE.
       01 SRC-REC                  PIC X(256).
       FD OUT-FILE.
       01 OUT-REC                  PIC X(4096).
       WORKING-STORAGE SECTION.
      *---------------------------------------------------------------
      * Lexer state
      *---------------------------------------------------------------
       01 LX-EOF                   PIC X VALUE "N".
       01 LX-LINENO                PIC 9(6) VALUE 0.
       01 LX-LINE                  PIC X(256).
       01 LX-COL                   PIC 9(4).
       01 LX-START                 PIC 9(4).
       01 LX-CH                    PIC X.
       01 LX-NX                    PIC X.
       01 LX-QC                    PIC X.
       01 LX-PIC                   PIC X VALUE "N".
       01 LX-DONE                  PIC X.
       01 LX-LIT                   PIC X(256).
       01 LX-LL                    PIC 9(4).
       01 LX-TYP                   PIC X.
       01 LX-P                     PIC 9(4).
       01 LX-DIGS                  PIC 9(4).
       01 LX-BAD                   PIC X.
       01 LX-K                     PIC 99.
       01 LX-LOWER                 PIC X(26)
           VALUE "abcdefghijklmnopqrstuvwxyz".
       01 LX-UPPER                 PIC X(26)
           VALUE "ABCDEFGHIJKLMNOPQRSTUVWXYZ".
      *---------------------------------------------------------------
      * Tokens: type W word, N number, A alphanumeric literal,
      * P one of ( ) :, O operator, . period, E end of source.
      * Token text lives in TX-HEAP.
      *---------------------------------------------------------------
       01 TK-N                     PIC 9(7) VALUE 0.
       01 TK-TABLE.
           05 TK-ENT OCCURS 60000.
               10 TK-TYP           PIC X.
               10 TK-POS           PIC 9(7).
               10 TK-LEN           PIC 9(4).
               10 TK-LIN           PIC 9(6).
               10 TK-COL           PIC 9(4).
       01 TX-HP                    PIC 9(7) VALUE 1.
       01 TX-HEAP                  PIC X(900000).
      * the current token, the next one, and a loader
       01 P-TI                     PIC 9(7) VALUE 1.
       01 L-IX                     PIC 9(7).
       01 L-P                      PIC 9(7).
       01 L-GRP.
           05 L-TYP                PIC X.
           05 L-LEN                PIC 9(4).
           05 L-LIN                PIC 9(6).
           05 L-COL                PIC 9(4).
           05 L-TXT                PIC X(256).
       01 CT-GRP.
           05 CT-TYP               PIC X.
           05 CT-LEN               PIC 9(4).
           05 CT-LIN               PIC 9(6).
           05 CT-COL               PIC 9(4).
           05 CT-TXT               PIC X(256).
       01 NT-GRP.
           05 NT-TYP               PIC X.
           05 NT-LEN               PIC 9(4).
           05 NT-LIN               PIC 9(6).
           05 NT-COL               PIC 9(4).
           05 NT-TXT               PIC X(256).
      *---------------------------------------------------------------
      * Data items. D-CLS: A alphanumeric, N numeric, G group,
      * C condition name (level 88). D-SGN "1" when signed.
      * D-USE: D DISPLAY, P PACKED-DECIMAL, B BINARY (big-endian,
      * cut to its digits), N and U COMP-5 and BINARY-CHAR and the
      * like (native byte order, signed and unsigned).
      * D-VT is the token of the VALUE clause, D-VN how many values.
      *---------------------------------------------------------------
       01 D-N                      PIC 9(5) VALUE 0.
       01 D-TABLE.
           05 D-ENT OCCURS 4000.
               10 D-NAME           PIC X(32).
               10 D-LVL            PIC 99.
               10 D-PAR            PIC 9(5).
               10 D-OFF            PIC 9(9).
               10 D-LEN            PIC 9(9).
               10 D-CLS            PIC X.
               10 D-DIG            PIC 99.
               10 D-SGN            PIC X.
               10 D-OCC            PIC 9(7).
               10 D-RED            PIC 9(5).
               10 D-VT             PIC 9(7).
               10 D-VN             PIC 9(3).
               10 D-CUR            PIC 9(9).
               10 D-FIL            PIC 9(3).
               10 D-LIN            PIC 9(6).
               10 D-SCL            PIC 99.
               10 D-USE            PIC X.
       01 WS-SIZE                  PIC 9(9) VALUE 0.
       01 LS-N                     PIC 99 VALUE 0.
       01 LS-TABLE.
           05 LS-IX OCCURS 60      PIC 9(5).
       01 LAST-REAL                PIC 9(5) VALUE 0.
       01 CUR-FILE                 PIC 9(3) VALUE 0.
       01 E-LVL                    PIC 99.
      * PICTURE parsing
       01 PC-X                     PIC 9(9).
       01 PC-9                     PIC 9(9).
       01 PC-S                     PIC X.
       01 PC-PREV                  PIC X.
       01 PC-I                     PIC 9(4).
       01 PC-CH                    PIC X.
       01 PC-REP                   PIC 9(9).
       01 PC-V                     PIC X.
       01 PC-SCL                   PIC 99.
      *---------------------------------------------------------------
      * Files (LINE SEQUENTIAL only)
      *---------------------------------------------------------------
       01 F-N                      PIC 9(3) VALUE 0.
       01 F-TABLE.
           05 F-ENT OCCURS 50.
               10 F-NAME           PIC X(32).
               10 F-ASG            PIC 9(7).
               10 F-STT            PIC 9(7).
               10 F-STI            PIC 9(5).
               10 F-REC            PIC 9(5).
               10 F-RL             PIC 9(9).
               10 F-ORG            PIC X.
      *---------------------------------------------------------------
      * Paragraphs and sections, in source order
      *---------------------------------------------------------------
       01 P-N                      PIC 9(5) VALUE 0.
       01 P-TABLE.
           05 P-ENT OCCURS 3000.
               10 P-NAME           PIC X(32).
               10 P-SEC            PIC X.
               10 P-TOK            PIC 9(7).
       01 P-PROC                   PIC 9(7).
       01 PG-NAME                  PIC X(32).
      *---------------------------------------------------------------
      * Open scopes: I if, E else, P inline perform, V evaluate,
      * R read with AT END. SC-ST is a per-type state.
      *---------------------------------------------------------------
       01 SC-N                     PIC 99 VALUE 0.
       01 SC-TABLE.
           05 SC-ENT OCCURS 60.
               10 SC-TYP           PIC X.
               10 SC-ST            PIC 9.
               10 SC-SK            PIC X.
               10 SC-SUBJ          PIC X(3304).
      *---------------------------------------------------------------
      * An operand, as PARSE-OPND leaves it in R-GRP. R-KND: D data,
      * N numeric literal, A alphanumeric literal, F figurative,
      * S special register, E arithmetic expression. R-ADR/R-LNX
      * are C text for its address and length (empty when it has
      * none), R-VAL C text for its value (empty unless numeric),
      * R-SCL its decimal places. R-DIV says what R-VAL is: N an
      * integer (the value times 10 ** R-SCL), Y an integer quotient
      * rt_div(a, b), D an rtd.
      * R-FIG is the fill byte of a figurative, or ALL.
      * S1-, CL-, CR-, SJ-, TM- are copies with the same layout.
      *---------------------------------------------------------------
       01 R-GRP.
           05 R-KND                PIC X.
           05 R-CLS                PIC X.
           05 R-PCL                PIC X.
           05 R-ITM                PIC 9(5).
           05 R-SGN                PIC X(16).
           05 R-RM                 PIC X.
           05 R-FIG                PIC X(3).
           05 R-DIV                PIC X.
           05 R-AL                 PIC 9(4).
           05 R-ADR                PIC X(1000).
           05 R-NL                 PIC 9(4).
           05 R-LNX                PIC X(500).
           05 R-LTL                PIC 9(4).
           05 R-LIT                PIC X(256).
           05 R-VL                 PIC 9(4).
           05 R-VAL                PIC X(1500).
           05 R-SCL                PIC 99.
           05 R-USE                PIC X.
       01 S1-GRP.
           05 S1-KND               PIC X.
           05 S1-CLS               PIC X.
           05 S1-PCL               PIC X.
           05 S1-ITM               PIC 9(5).
           05 S1-SGN               PIC X(16).
           05 S1-RM                PIC X.
           05 S1-FIG               PIC X(3).
           05 S1-DIV               PIC X.
           05 S1-AL                PIC 9(4).
           05 S1-ADR               PIC X(1000).
           05 S1-NL                PIC 9(4).
           05 S1-LNX               PIC X(500).
           05 S1-LTL               PIC 9(4).
           05 S1-LIT               PIC X(256).
           05 S1-VL                PIC 9(4).
           05 S1-VAL               PIC X(1500).
           05 S1-SCL               PIC 99.
           05 S1-USE               PIC X.
       01 CL-GRP.
           05 CL-KND               PIC X.
           05 CL-CLS               PIC X.
           05 CL-PCL               PIC X.
           05 CL-ITM               PIC 9(5).
           05 CL-SGN               PIC X(16).
           05 CL-RM                PIC X.
           05 CL-FIG               PIC X(3).
           05 CL-DIV               PIC X.
           05 CL-AL                PIC 9(4).
           05 CL-ADR               PIC X(1000).
           05 CL-NL                PIC 9(4).
           05 CL-LNX               PIC X(500).
           05 CL-LTL               PIC 9(4).
           05 CL-LIT               PIC X(256).
           05 CL-VL                PIC 9(4).
           05 CL-VAL               PIC X(1500).
           05 CL-SCL               PIC 99.
           05 CL-USE               PIC X.
       01 CR-GRP.
           05 CR-KND               PIC X.
           05 CR-CLS               PIC X.
           05 CR-PCL               PIC X.
           05 CR-ITM               PIC 9(5).
           05 CR-SGN               PIC X(16).
           05 CR-RM                PIC X.
           05 CR-FIG               PIC X(3).
           05 CR-DIV               PIC X.
           05 CR-AL                PIC 9(4).
           05 CR-ADR               PIC X(1000).
           05 CR-NL                PIC 9(4).
           05 CR-LNX               PIC X(500).
           05 CR-LTL               PIC 9(4).
           05 CR-LIT               PIC X(256).
           05 CR-VL                PIC 9(4).
           05 CR-VAL               PIC X(1500).
           05 CR-SCL               PIC 99.
           05 CR-USE               PIC X.
       01 TM-GRP                   PIC X(3304).
       01 SV-GRP                   PIC X(3304).
       01 DL-N                     PIC 99.
       01 DL-TABLE.
           05 DL-ENT OCCURS 16     PIC X(3304).
      * dimensions of the item being addressed, innermost first
       01 DM-N                     PIC 99.
       01 DM-TABLE.
           05 DM-IX OCCURS 10      PIC 9(5).
      *---------------------------------------------------------------
      * Text builders. B-IX picks one; each paragraph that builds
      * text owns a builder number, so callers can nest:
      *   1 PARSE-OPND   2 PARSE-MINI   3 PARSE-EXPR
      *   4 GEN-RELATION 5 conditions   6 statements
      *---------------------------------------------------------------
       01 B-IX                     PIC 9.
       01 BLD-TABLE.
           05 BLD-ENT OCCURS 7.
               10 BLD-L            PIC 9(4).
               10 BLD-T            PIC X(4000).
       01 X-TXT                    PIC X(4000).
       01 X-LEN                    PIC 9(4).
       01 W-LIT                    PIC X(80).
       01 W-WL                     PIC 9(4).
       01 W-WI                     PIC 9(4).
       01 W-C1                     PIC X.
       01 W-NUM                    PIC 9(18).
       01 N-DIGS                   PIC 9(18).
       01 N-ALL REDEFINES N-DIGS   PIC X(18).
       01 N-TXT                    PIC X(18).
       01 N-L                      PIC 99.
       01 N-I                      PIC 99.
      * the output line
       01 OUT-T                    PIC X(4096).
       01 OUT-L                    PIC 9(4) VALUE 0.
      * results handed between paragraphs
       01 M-TXT                    PIC X(1000).
       01 M-L                      PIC 9(4).
       01 G-TXT                    PIC X(4000).
       01 G-L                      PIC 9(4).
       01 C-TXT                    PIC X(4000).
       01 C-L                      PIC 9(4).
       01 WH-TXT                   PIC X(4000).
       01 WH-L                     PIC 9(4).
       01 SU-TXT                   PIC X(4000).
       01 SU-L                     PIC 9(4).
       01 SU-DIV                   PIC X.
       01 SU-SCL                   PIC 99.
       01 FR-TXT                   PIC X(1500).
       01 FR-L                     PIC 9(4).
       01 FR-DIV                   PIC X.
       01 FR-SCL                   PIC 99.
       01 BY-TXT                   PIC X(1500).
       01 BY-L                     PIC 9(4).
       01 BY-DIV                   PIC X.
       01 BY-SCL                   PIC 99.
       01 V-TXT                    PIC X(4000).
       01 V-L                      PIC 9(4).
       01 V-DIV                    PIC X.
       01 V-SCL                    PIC 99.
       01 RS-TXT                   PIC X(1000).
       01 RS-L                     PIC 9(4).
       01 RL-TXT                   PIC X(1000).
       01 RL-L                     PIC 9(4).
       01 RL-HAVE                  PIC X.
       01 REL-OP                   PIC XX.
      * arithmetic expression stacks (PARSE-EXPR)
       01 ES-N                     PIC 99.
       01 ES-TABLE.
           05 ES-ENT OCCURS 40.
               10 ES-DIV           PIC X.
               10 ES-L             PIC 9(4).
               10 ES-T             PIC X(1500).
               10 ES-SCL           PIC 99.
       01 OS-N                     PIC 99.
       01 OS-TABLE.
           05 OS-OP OCCURS 40      PIC XX.
       01 EX-WANT                  PIC X.
       01 EX-DONE                  PIC X.
       01 EX-OPS                   PIC 99.
       01 EX-PAR                   PIC 99.
       01 EX-OP                    PIC XX.
       01 EX-PR                    PIC 9.
       01 EX-TPR                   PIC 9.
       01 EX-RED                   PIC X.
      * condition stacks (PARSE-COND)
       01 CS-N                     PIC 99.
       01 CS-TABLE.
           05 CS-ENT OCCURS 20.
               10 CS-L             PIC 9(4).
               10 CS-T             PIC X(4000).
       01 CO-N                     PIC 99.
       01 CO-TABLE.
           05 CO-OP OCCURS 20      PIC X.
       01 CD-WANT                  PIC X.
       01 CD-DONE                  PIC X.
       01 CD-PAR                   PIC 99.
       01 CD-OP                    PIC X.
       01 CD-PR                    PIC 9.
       01 CD-TPR                   PIC 9.
       01 SCN-NEG                  PIC X.
      *---------------------------------------------------------------
      * Scratch
      *---------------------------------------------------------------
       01 ER-MSG                   PIC X(120).
       01 ER-L                     PIC 9(4).
       01 W-YES                    PIC X.
       01 W-FOUND                  PIC 9(5).
       01 W-FCNT                   PIC 9(5).
       01 W-NAME                   PIC X(32).
       01 W-P                      PIC 9(7).
       01 W-Q                      PIC 9(7).
       01 W-I                      PIC 9(7).
       01 W-J                      PIC 9(7).
       01 W-K                      PIC 9(7).
       01 W-DIG                    PIC 9.
       01 W-SZ                     PIC 9(12).
       01 W-TSZ                    PIC 9(12).
       01 W-SVTI                   PIC 9(7).
       01 W-SVTI2                  PIC 9(7).
       01 W-DEPTH                  PIC 9(4).
       01 W-INN                    PIC 9(4).
       01 W-STOP                   PIC X.
       01 T-STOP                   PIC X.
       01 N-STOP                   PIC X.
       01 W-NEGL                   PIC X.
       01 CT-SAVE                  PIC X(271).
       01 W-TT                     PIC X.
       01 W-ST                     PIC 9.
       01 W-NL                     PIC X.
       01 W-MODE                   PIC X(4).
       01 W-CURP                   PIC 9(5) VALUE 0.
       01 W-CURS                   PIC 9(5) VALUE 0.
       01 W-PIX                    PIC 9(5) VALUE 0.
       01 W-PDONE                  PIC X.
       01 W-RN                     PIC 9(7) VALUE 0.
       01 W-TM                     PIC 9(7) VALUE 0.
       01 W-P1                     PIC 9(5).
       01 W-P2                     PIC 9(5).
       01 W-FK                     PIC 9(3).
       01 W-DI                     PIC 9(5).
       01 W-PI                     PIC 9(5).
       01 W-DP                     PIC 9(5).
       01 W-DR                     PIC 9(5).
       01 W-DK                     PIC 9(5).
       01 W-IK                     PIC 9(5).
       01 W-FDK                    PIC 9(5).
       01 W-VN                     PIC 9(3).
       01 W-VI                     PIC 9(3).
       01 W-LH                     PIC X.
       01 W-AFTER                  PIC X.
       01 W-NEG                    PIC X.
       01 W-GIV                    PIC X.
       01 W-DIVBY                  PIC X.
       01 W-REM                    PIC X.
       01 W-INIT                   PIC X.
       01 W-ISCL                   PIC X.
       01 W-VERB                   PIC X(32).
      * FMT-OF: the format argument of item W-FX, as C text
       01 W-FX                     PIC 9(5).
      * STRING, UNSTRING and INSPECT: label numbers, pending sending
      * items, and the C text of the operands of one INSPECT phrase
       01 W-SN                     PIC 9(5) VALUE 0.
       01 W-SNK                    PIC 9(5).
       01 W-SQN                    PIC 99.
       01 W-HASP                   PIC X.
       01 W-IKND                   PIC X.
       01 W-IRCV                   PIC 99.
       01 UP-TXT                   PIC X(1600).
       01 UP-L                     PIC 9(4).
       01 IC-TXT                   PIC X(1600).
       01 IC-L                     PIC 9(4).
       01 IP-TXT                   PIC X(1600).
       01 IP-L                     PIC 9(4).
       01 IR-TXT                   PIC X(1600).
       01 IR-L                     PIC 9(4).
       01 IB-TXT                   PIC X(1600).
       01 IB-L                     PIC 9(4).
       01 IA-TXT                   PIC X(1600).
       01 IA-L                     PIC 9(4).
       01 W-ISUS                   PIC X.
      * Y while ADD or SUBTRACT stores in place: an unsigned COMP-5
      * item then wraps around below zero, where any other store takes
      * the absolute value, as in GnuCOBOL
       01 W-WRAP                   PIC X VALUE "N".
       01 W-FMT                    PIC X(16).
       01 W-FP                     PIC 99.
       01 W-D2                     PIC 99.
       01 W-DOT                    PIC X.
       01 W-RND                    PIC X.
       01 W-DEC                    PIC X.
       01 DL-RTAB.
           05 DL-RND OCCURS 16     PIC X.
      * a numeric value as C text: TD- in, for TO-DEC and MK-STORE;
      * the DIV byte says what the text is: N an integer worth the
      * text / 10**SCL (an rtn), Y an integer quotient rt_div(a, b)
      * (an rtn, cut), D a decimal (an rtd)
       01 TD-TXT                   PIC X(4000).
       01 TD-L                     PIC 9(4).
       01 TD-DIV                   PIC X.
       01 TD-SCL                   PIC 99.
       01 DX-TXT                   PIC X(4000).
       01 DX-L                     PIC 9(4).
       01 DA-TXT                   PIC X(4000).
       01 DA-L                     PIC 9(4).
       01 ST-TXT                   PIC X(4000).
       01 ST-L                     PIC 9(4).
      * COMBINE: OA := OA op OB
       01 OA-TXT                   PIC X(4000).
       01 OA-L                     PIC 9(4).
       01 OA-DIV                   PIC X.
       01 OA-SCL                   PIC 99.
       01 OB-TXT                   PIC X(4000).
       01 OB-L                     PIC 9(4).
       01 OB-DIV                   PIC X.
       01 OB-SCL                   PIC 99.
       01 CB-OP                    PIC X(8).
       01 LV-I-TXT                 PIC X(4000).
       01 LV-I-L                   PIC 9(4).
      *
       PROCEDURE DIVISION.
       MAIN-PARA.
           PERFORM LEX-ALL
           MOVE 1 TO P-TI
           PERFORM LOAD-TOKS
           PERFORM PARSE-ID-DIV
           PERFORM PARSE-ENV-DIV
           PERFORM PARSE-DATA-DIV
           PERFORM LAYOUT-DATA
           PERFORM SCAN-PARAS
           OPEN OUTPUT OUT-FILE
           PERFORM GEN-PROLOGUE
           PERFORM GEN-INIT
           PERFORM GEN-PROC
           CLOSE OUT-FILE
           MOVE 0 TO RETURN-CODE
           STOP RUN.
      *================================================================
      * Errors. Set ER-MSG; the line is CT-LIN.
      *================================================================
       FATAL.
           MOVE 120 TO ER-L
           MOVE "N" TO T-STOP
           PERFORM UNTIL T-STOP = "Y"
               IF ER-L = 0
                   MOVE "Y" TO T-STOP
               ELSE
                   IF ER-MSG(ER-L:1) NOT = SPACE
                       MOVE "Y" TO T-STOP
                   ELSE
                       SUBTRACT 1 FROM ER-L
                   END-IF
               END-IF
           END-PERFORM
           IF ER-L = 0
               MOVE 1 TO ER-L
           END-IF
           MOVE CT-LIN TO W-NUM
           PERFORM NUM-TO-TXT
           IF CT-LEN > 0 AND CT-LEN < 40
               DISPLAY "ourobol: line " N-TXT(1:N-L) ": "
                   ER-MSG(1:ER-L) " (at " CT-TXT(1:CT-LEN) ")"
           ELSE
               DISPLAY "ourobol: line " N-TXT(1:N-L) ": "
                   ER-MSG(1:ER-L)
           END-IF
           MOVE 1 TO RETURN-CODE
           STOP RUN.
      *================================================================
      * Lexer: SRC-FILE -> TK-TABLE
      *================================================================
       LEX-ALL.
           OPEN INPUT SRC-FILE
           MOVE "N" TO LX-EOF
           PERFORM UNTIL LX-EOF = "Y"
               READ SRC-FILE
                   AT END
                       MOVE "Y" TO LX-EOF
                   NOT AT END
                       PERFORM LEX-LINE
               END-READ
           END-PERFORM
           CLOSE SRC-FILE
           MOVE "E" TO LX-TYP
           MOVE SPACES TO LX-LIT
           MOVE 0 TO LX-LL
           MOVE 8 TO LX-START
           PERFORM ADD-TOKEN.
      *
       LEX-LINE.
           ADD 1 TO LX-LINENO
           MOVE SRC-REC TO LX-LINE
           MOVE LX-LINE(7:1) TO LX-CH
           IF LX-CH = "*" OR LX-CH = "/" OR LX-CH = "D"
              OR LX-CH = "d"
               CONTINUE
           ELSE
               IF LX-CH = "-"
                   MOVE "continuation lines are not supported"
                       TO ER-MSG
                   PERFORM LEX-FATAL
               END-IF
               IF LX-CH NOT = SPACE
                   MOVE "unknown indicator in column 7" TO ER-MSG
                   PERFORM LEX-FATAL
               END-IF
               MOVE 8 TO LX-COL
               PERFORM LEX-STEP UNTIL LX-COL > 72
           END-IF.
      *
       LEX-FATAL.
           MOVE LX-LINENO TO CT-LIN
           MOVE 0 TO CT-LEN
           PERFORM FATAL.
      * LX-CH := the character at LX-COL, LX-NX := the one after it
       LX-GETC.
           MOVE LX-LINE(LX-COL:1) TO LX-CH
           IF LX-COL < 72
               MOVE LX-COL TO LX-P
               ADD 1 TO LX-P
               MOVE LX-LINE(LX-P:1) TO LX-NX
           ELSE
               MOVE SPACE TO LX-NX
           END-IF.
      *
       LEX-STEP.
           PERFORM LX-GETC
           MOVE LX-COL TO LX-START
           MOVE SPACES TO LX-LIT
           MOVE 0 TO LX-LL
           EVALUATE TRUE
               WHEN LX-CH = SPACE OR LX-CH = "," OR LX-CH = ";"
                   ADD 1 TO LX-COL
               WHEN LX-CH = "*" AND LX-NX = ">"
                   MOVE 73 TO LX-COL
               WHEN LX-PIC = "Y"
                   PERFORM LEX-PIC
               WHEN LX-CH = QUOTE OR LX-CH = "'"
                   PERFORM LEX-STRING
               WHEN LX-CH = "(" OR LX-CH = ")" OR LX-CH = ":"
                   MOVE "P" TO LX-TYP
                   MOVE LX-CH TO LX-LIT
                   MOVE 1 TO LX-LL
                   PERFORM ADD-TOKEN
                   ADD 1 TO LX-COL
               WHEN LX-CH = "." AND LX-NX = SPACE
                   MOVE "." TO LX-TYP
                   MOVE "." TO LX-LIT
                   MOVE 1 TO LX-LL
                   PERFORM ADD-TOKEN
                   ADD 1 TO LX-COL
               WHEN OTHER
                   PERFORM LEX-WORD
           END-EVALUATE.
      * a PICTURE string: everything up to a space or a final period
       LEX-PIC.
           MOVE "N" TO LX-DONE
           PERFORM UNTIL LX-DONE = "Y"
               IF LX-COL > 72
                   MOVE "Y" TO LX-DONE
               ELSE
                   PERFORM LX-GETC
                   IF LX-CH = SPACE OR (LX-CH = "." AND LX-NX = SPACE)
                       MOVE "Y" TO LX-DONE
                   ELSE
                       PERFORM LX-UPCASE
                       ADD 1 TO LX-LL
                       MOVE LX-CH TO LX-LIT(LX-LL:1)
                       ADD 1 TO LX-COL
                   END-IF
               END-IF
           END-PERFORM
           MOVE "W" TO LX-TYP
           PERFORM ADD-TOKEN
           IF LX-LIT = "IS"
               MOVE "Y" TO LX-PIC
           ELSE
               MOVE "N" TO LX-PIC
           END-IF.
      *
       LEX-STRING.
           MOVE LX-CH TO LX-QC
           ADD 1 TO LX-COL
           MOVE "N" TO LX-DONE
           PERFORM UNTIL LX-DONE = "Y"
               IF LX-COL > 72
                   MOVE "unterminated literal (no continuation lines)"
                       TO ER-MSG
                   PERFORM LEX-FATAL
               END-IF
               PERFORM LX-GETC
               IF LX-CH = LX-QC
                   IF LX-NX = LX-QC AND LX-COL < 72
                       PERFORM LX-LITCH
                       ADD 2 TO LX-COL
                   ELSE
                       ADD 1 TO LX-COL
                       MOVE "Y" TO LX-DONE
                   END-IF
               ELSE
                   PERFORM LX-LITCH
                   ADD 1 TO LX-COL
               END-IF
           END-PERFORM
           IF LX-LL = 0
               MOVE "empty literal" TO ER-MSG
               PERFORM LEX-FATAL
           END-IF
           MOVE "A" TO LX-TYP
           PERFORM ADD-TOKEN.
      *
       LX-LITCH.
           IF LX-LL >= 250
               MOVE "literal longer than 250 characters" TO ER-MSG
               PERFORM LEX-FATAL
           END-IF
           ADD 1 TO LX-LL
           MOVE LX-CH TO LX-LIT(LX-LL:1).
      *
       LX-UPCASE.
           IF LX-CH >= "a" AND LX-CH <= "z"
               MOVE 1 TO LX-K
               PERFORM UNTIL LX-LOWER(LX-K:1) = LX-CH
                   ADD 1 TO LX-K
               END-PERFORM
               MOVE LX-UPPER(LX-K:1) TO LX-CH
           END-IF.
      *
       LEX-WORD.
           MOVE "N" TO LX-DONE
           PERFORM UNTIL LX-DONE = "Y"
               IF LX-COL > 72
                   MOVE "Y" TO LX-DONE
               ELSE
                   PERFORM LX-GETC
                   IF LX-CH = SPACE OR LX-CH = "(" OR LX-CH = ")"
                      OR LX-CH = ":" OR LX-CH = QUOTE OR LX-CH = "'"
                      OR LX-CH = "," OR LX-CH = ";"
                      OR (LX-CH = "." AND LX-NX = SPACE)
                       MOVE "Y" TO LX-DONE
                   ELSE
                       PERFORM LX-UPCASE
                       IF LX-LL >= 250
                           MOVE "word too long" TO ER-MSG
                           PERFORM LEX-FATAL
                       END-IF
                       ADD 1 TO LX-LL
                       MOVE LX-CH TO LX-LIT(LX-LL:1)
                       ADD 1 TO LX-COL
                   END-IF
               END-IF
           END-PERFORM
           IF LX-LL = 1 AND LX-LIT = "X"
              AND (LX-CH = QUOTE OR LX-CH = "'")
               MOVE "hexadecimal literals are not supported"
                   TO ER-MSG
               PERFORM LEX-FATAL
           END-IF
           PERFORM LX-CLASSIFY
           PERFORM ADD-TOKEN.
      * word, number or operator?
       LX-CLASSIFY.
           MOVE "W" TO LX-TYP
           IF LX-LIT = "+" OR LX-LIT = "-" OR LX-LIT = "*"
              OR LX-LIT = "/" OR LX-LIT = "**" OR LX-LIT = "="
              OR LX-LIT = "<" OR LX-LIT = ">" OR LX-LIT = "<="
              OR LX-LIT = ">="
               MOVE "O" TO LX-TYP
           ELSE
               MOVE 0 TO LX-DIGS
               MOVE "N" TO LX-BAD
               PERFORM VARYING LX-P FROM 1 BY 1 UNTIL LX-P > LX-LL
                   MOVE LX-LIT(LX-P:1) TO LX-CH
                   EVALUATE TRUE
                       WHEN LX-CH >= "0" AND LX-CH <= "9"
                           ADD 1 TO LX-DIGS
                       WHEN LX-CH = "."
                           CONTINUE
                       WHEN (LX-CH = "+" OR LX-CH = "-") AND LX-P = 1
                           CONTINUE
                       WHEN OTHER
                           MOVE "Y" TO LX-BAD
                   END-EVALUATE
               END-PERFORM
               IF LX-DIGS > 0 AND LX-BAD = "N"
                   MOVE "N" TO LX-TYP
               END-IF
           END-IF.
      *
       ADD-TOKEN.
           IF TK-N >= 60000
               MOVE "too many tokens (limit 60000)" TO ER-MSG
               PERFORM LEX-FATAL
           END-IF
           IF TX-HP + LX-LL > 900000
               MOVE "source too large (token text over 900000)"
                   TO ER-MSG
               PERFORM LEX-FATAL
           END-IF
           ADD 1 TO TK-N
           MOVE LX-TYP TO TK-TYP(TK-N)
           MOVE TX-HP TO TK-POS(TK-N)
           MOVE LX-LL TO TK-LEN(TK-N)
           MOVE LX-LINENO TO TK-LIN(TK-N)
           MOVE LX-START TO TK-COL(TK-N)
           IF LX-LL > 0
               MOVE LX-LIT(1:LX-LL) TO TX-HEAP(TX-HP:LX-LL)
               ADD LX-LL TO TX-HP
           END-IF
           IF LX-TYP = "W"
               IF LX-LIT = "PIC" OR LX-LIT = "PICTURE"
                   MOVE "Y" TO LX-PIC
               END-IF
           END-IF.
      *================================================================
      * Token access
      *================================================================
      * L-GRP := token L-IX
       LOAD-ONE.
           IF L-IX > TK-N
               MOVE "E" TO L-TYP
               MOVE 0 TO L-LEN
               MOVE SPACES TO L-TXT
               MOVE TK-LIN(TK-N) TO L-LIN
               MOVE 8 TO L-COL
           ELSE
               MOVE TK-TYP(L-IX) TO L-TYP
               MOVE TK-LEN(L-IX) TO L-LEN
               MOVE TK-LIN(L-IX) TO L-LIN
               MOVE TK-COL(L-IX) TO L-COL
               IF L-LEN > 0
                   MOVE TK-POS(L-IX) TO L-P
                   MOVE TX-HEAP(L-P:L-LEN) TO L-TXT
               ELSE
                   MOVE SPACES TO L-TXT
               END-IF
           END-IF.
      * CT-GRP := token P-TI, NT-GRP := the one after it
       LOAD-TOKS.
           MOVE P-TI TO L-IX
           PERFORM LOAD-ONE
           MOVE L-GRP TO CT-GRP
           ADD 1 TO L-IX
           PERFORM LOAD-ONE
           MOVE L-GRP TO NT-GRP.
      *
       ADVANCE.
           ADD 1 TO P-TI
           MOVE NT-GRP TO CT-GRP
           MOVE P-TI TO L-IX
           ADD 1 TO L-IX
           PERFORM LOAD-ONE
           MOVE L-GRP TO NT-GRP.
      * skip the word in W-NAME, or die
       EXPECT-WORD.
           IF CT-TXT NOT = W-NAME OR CT-TYP = "A"
               MOVE SPACES TO ER-MSG
               MOVE "expected " TO ER-MSG
               MOVE W-NAME TO ER-MSG(10:32)
               PERFORM FATAL
           END-IF
           PERFORM ADVANCE.
      *
       EXPECT-PERIOD.
           IF CT-TYP NOT = "."
               MOVE "expected a period" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM ADVANCE.
      *================================================================
      * Numbers and text
      *================================================================
      * W-NUM := the unsigned integer in X-TXT(1:X-LEN)
       TXT-TO-NUM.
           MOVE 0 TO W-NUM
           IF X-LEN = 0 OR X-LEN > 18
               MOVE "expected an unsigned integer" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM VARYING W-WI FROM 1 BY 1 UNTIL W-WI > X-LEN
               MOVE X-TXT(W-WI:1) TO W-C1
               IF W-C1 < "0" OR W-C1 > "9"
                   MOVE "expected an unsigned integer" TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE W-C1 TO W-DIG
               COMPUTE W-NUM = W-NUM * 10 + W-DIG
           END-PERFORM.
      * N-TXT(1:N-L) := W-NUM without leading zeros
       NUM-TO-TXT.
           MOVE W-NUM TO N-DIGS
           MOVE 1 TO N-I
           MOVE "N" TO N-STOP
           PERFORM UNTIL N-STOP = "Y"
               IF N-I = 18
                   MOVE "Y" TO N-STOP
               ELSE
                   IF N-ALL(N-I:1) NOT = "0"
                       MOVE "Y" TO N-STOP
                   ELSE
                       ADD 1 TO N-I
                   END-IF
               END-IF
           END-PERFORM
           COMPUTE N-L = 19 - N-I
           MOVE N-ALL(N-I:N-L) TO N-TXT.
      *================================================================
      * Builders: append to BLD-T(B-IX)
      *================================================================
       B-CLR.
           MOVE 0 TO BLD-L(B-IX).
      *
       B-C1.
           MOVE BLD-L(B-IX) TO W-P
           IF W-P >= 4000
               MOVE "generated C expression too long" TO ER-MSG
               PERFORM FATAL
           END-IF
           ADD 1 TO W-P
           MOVE W-C1 TO BLD-T(B-IX)(W-P:1)
           MOVE W-P TO BLD-L(B-IX).
      * append W-LIT without trailing spaces, with ~ as a space
       B-W.
           PERFORM W-TRIM
           PERFORM VARYING W-WI FROM 1 BY 1 UNTIL W-WI > W-WL
               MOVE W-LIT(W-WI:1) TO W-C1
               IF W-C1 = "~"
                   MOVE SPACE TO W-C1
               END-IF
               PERFORM B-C1
           END-PERFORM.
      *
       W-TRIM.
           MOVE 80 TO W-WL
           MOVE "N" TO T-STOP
           PERFORM UNTIL T-STOP = "Y"
               IF W-WL = 0
                   MOVE "Y" TO T-STOP
               ELSE
                   IF W-LIT(W-WL:1) NOT = SPACE
                       MOVE "Y" TO T-STOP
                   ELSE
                       SUBTRACT 1 FROM W-WL
                   END-IF
               END-IF
           END-PERFORM.
      * append X-TXT(1:X-LEN)
       B-X.
           IF X-LEN > 0
               MOVE BLD-L(B-IX) TO W-P
               IF W-P + X-LEN > 4000
                   MOVE "generated C expression too long" TO ER-MSG
                   PERFORM FATAL
               END-IF
               ADD 1 TO W-P
               MOVE X-TXT(1:X-LEN) TO BLD-T(B-IX)(W-P:X-LEN)
               ADD X-LEN TO BLD-L(B-IX)
           END-IF.
      * append W-NUM in decimal
       B-N.
           PERFORM NUM-TO-TXT
           MOVE N-TXT TO X-TXT
           MOVE N-L TO X-LEN
           PERFORM B-X.
      * append X-TXT(1:X-LEN) as the inside of a C string literal
       B-ESC.
           MOVE X-LEN TO W-Q
           PERFORM VARYING W-I FROM 1 BY 1 UNTIL W-I > W-Q
               MOVE X-TXT(W-I:1) TO W-C1
               IF W-C1 = QUOTE OR W-C1 = "\"
                   MOVE "\" TO W-C1
                   PERFORM B-C1
                   MOVE X-TXT(W-I:1) TO W-C1
               END-IF
               PERFORM B-C1
           END-PERFORM.
      * X-TXT(1:X-LEN) := the builder's text
       B-TOX.
           MOVE BLD-L(B-IX) TO X-LEN
           IF X-LEN > 0
               MOVE BLD-T(B-IX)(1:X-LEN) TO X-TXT
           ELSE
               MOVE SPACES TO X-TXT
           END-IF.
      *================================================================
      * Output: append to OUT-T, write with O-NL
      *================================================================
       O-START.
           MOVE 0 TO OUT-L
           COMPUTE OUT-L = 4 * SC-N + 4.
      *
       O-C1.
           IF OUT-L >= 4090
               MOVE "generated C line too long" TO ER-MSG
               PERFORM FATAL
           END-IF
           ADD 1 TO OUT-L
           MOVE W-C1 TO OUT-T(OUT-L:1).
      *
       O-W.
           PERFORM W-TRIM
           PERFORM VARYING W-WI FROM 1 BY 1 UNTIL W-WI > W-WL
               MOVE W-LIT(W-WI:1) TO W-C1
               IF W-C1 = "~"
                   MOVE SPACE TO W-C1
               END-IF
               PERFORM O-C1
           END-PERFORM.
      *
       O-X.
           IF X-LEN > 0
               IF OUT-L + X-LEN > 4090
                   MOVE "generated C line too long" TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE OUT-L TO W-P
               ADD 1 TO W-P
               MOVE X-TXT(1:X-LEN) TO OUT-T(W-P:X-LEN)
               ADD X-LEN TO OUT-L
           END-IF.
      *
       O-N.
           PERFORM NUM-TO-TXT
           MOVE N-TXT TO X-TXT
           MOVE N-L TO X-LEN
           PERFORM O-X.
      *
       O-NL.
           IF OUT-L = 0
               MOVE SPACES TO OUT-REC
           ELSE
               MOVE OUT-T(1:OUT-L) TO OUT-REC
               MOVE SPACES TO OUT-T(1:OUT-L)
           END-IF
           WRITE OUT-REC
           MOVE 0 TO OUT-L.
      * a whole line from W-LIT, at the current depth
       O-LINE.
           PERFORM O-START
           PERFORM O-W
           PERFORM O-NL.
      * a line from W-LIT at column 1
       O-LINE0.
           MOVE 0 TO OUT-L
           PERFORM O-W
           PERFORM O-NL.
      * append pieces of R-GRP and S1-GRP
       O-RADR.
           MOVE R-AL TO X-LEN
           MOVE R-ADR TO X-TXT
           PERFORM O-X.
       O-RLEN.
           MOVE R-NL TO X-LEN
           MOVE R-LNX TO X-TXT
           PERFORM O-X.
       O-RVAL.
           MOVE R-VL TO X-LEN
           MOVE R-VAL TO X-TXT
           PERFORM O-X.
       O-S1ADR.
           MOVE S1-AL TO X-LEN
           MOVE S1-ADR TO X-TXT
           PERFORM O-X.
       O-S1LEN.
           MOVE S1-NL TO X-LEN
           MOVE S1-LNX TO X-TXT
           PERFORM O-X.
       O-S1VAL.
           MOVE S1-VL TO X-LEN
           MOVE S1-VAL TO X-TXT
           PERFORM O-X.
      * the same, into the current builder, unless W-WRAP is Y
       B-MVFLAG.
           IF R-USE = "U" AND W-WRAP NOT = "Y"
               MOVE "|8" TO W-LIT
               PERFORM B-W
           END-IF.
      * MOVE into an unsigned COMP-5 item takes the absolute value,
      * where ADD and SUBTRACT wrap: format flag 8
       O-MVFLAG.
           IF R-USE = "U"
               MOVE "|8" TO W-LIT
               PERFORM O-W
           END-IF.
      * address, length and sign of R, as C arguments
       O-RALS.
           PERFORM O-RADR
           MOVE ",~" TO W-LIT
           PERFORM O-W
           PERFORM O-RLEN
           MOVE ",~" TO W-LIT
           PERFORM O-W
           MOVE R-SGN TO W-LIT
           PERFORM O-W.
      *================================================================
      * IDENTIFICATION and ENVIRONMENT DIVISION
      *================================================================
       PARSE-ID-DIV.
           IF CT-TXT = "ID"
               PERFORM ADVANCE
           ELSE
               MOVE "IDENTIFICATION" TO W-NAME
               PERFORM EXPECT-WORD
           END-IF
           MOVE "DIVISION" TO W-NAME
           PERFORM EXPECT-WORD
           PERFORM EXPECT-PERIOD
           MOVE "PROGRAM-ID" TO W-NAME
           PERFORM EXPECT-WORD
           PERFORM EXPECT-PERIOD
           MOVE CT-TXT TO PG-NAME
           PERFORM ADVANCE
           PERFORM UNTIL (CT-TXT = "ENVIRONMENT" OR CT-TXT = "DATA"
                  OR CT-TXT = "PROCEDURE") AND NT-TXT = "DIVISION"
               IF CT-TYP = "E"
                   MOVE "no PROCEDURE DIVISION" TO ER-MSG
                   PERFORM FATAL
               END-IF
               PERFORM ADVANCE
           END-PERFORM.
      *
       PARSE-ENV-DIV.
           IF CT-TXT = "ENVIRONMENT"
               PERFORM ADVANCE
               MOVE "DIVISION" TO W-NAME
               PERFORM EXPECT-WORD
               PERFORM EXPECT-PERIOD
               PERFORM UNTIL CT-TXT = "DATA" OR CT-TXT = "PROCEDURE"
                   EVALUATE TRUE
                       WHEN CT-TYP = "E"
                           MOVE "no PROCEDURE DIVISION" TO ER-MSG
                           PERFORM FATAL
                       WHEN CT-TXT = "CONFIGURATION"
                           PERFORM ADVANCE
                           PERFORM UNTIL CT-TXT = "INPUT-OUTPUT"
                                  OR CT-TXT = "DATA"
                                  OR CT-TXT = "PROCEDURE"
                                  OR CT-TYP = "E"
                               PERFORM ADVANCE
                           END-PERFORM
                       WHEN CT-TXT = "INPUT-OUTPUT"
                           PERFORM ADVANCE
                           MOVE "SECTION" TO W-NAME
                           PERFORM EXPECT-WORD
                           PERFORM EXPECT-PERIOD
                       WHEN CT-TXT = "FILE-CONTROL"
                           PERFORM ADVANCE
                           PERFORM EXPECT-PERIOD
                       WHEN CT-TXT = "SELECT"
                           PERFORM PARSE-SELECT
                       WHEN OTHER
                           MOVE "unsupported ENVIRONMENT DIVISION entry"
                               TO ER-MSG
                           PERFORM FATAL
                   END-EVALUATE
               END-PERFORM
           END-IF.
      *
       PARSE-SELECT.
           PERFORM ADVANCE
           IF CT-TXT = "OPTIONAL"
               PERFORM ADVANCE
           END-IF
           IF F-N >= 50
               MOVE "too many files (limit 50)" TO ER-MSG
               PERFORM FATAL
           END-IF
           ADD 1 TO F-N
           MOVE CT-TXT TO F-NAME(F-N)
           MOVE 0 TO F-ASG(F-N)
           MOVE 0 TO F-STT(F-N)
           MOVE 0 TO F-STI(F-N)
           MOVE 0 TO F-REC(F-N)
           MOVE 0 TO F-RL(F-N)
           MOVE "N" TO F-ORG(F-N)
           PERFORM ADVANCE
           MOVE "ASSIGN" TO W-NAME
           PERFORM EXPECT-WORD
           IF CT-TXT = "TO"
               PERFORM ADVANCE
           END-IF
           IF CT-TYP NOT = "A"
               MOVE "ASSIGN TO needs a literal file name" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE P-TI TO F-ASG(F-N)
           PERFORM ADVANCE
           PERFORM UNTIL CT-TYP = "."
               EVALUATE TRUE
                   WHEN CT-TXT = "ORGANIZATION" OR CT-TXT = "IS"
                       PERFORM ADVANCE
                   WHEN CT-TXT = "LINE" AND NT-TXT = "SEQUENTIAL"
                       MOVE "L" TO F-ORG(F-N)
                       PERFORM ADVANCE
                       PERFORM ADVANCE
                   WHEN CT-TXT = "ACCESS"
                       PERFORM ADVANCE
                       IF CT-TXT = "MODE"
                           PERFORM ADVANCE
                       END-IF
                       IF CT-TXT = "IS"
                           PERFORM ADVANCE
                       END-IF
                       MOVE "SEQUENTIAL" TO W-NAME
                       PERFORM EXPECT-WORD
                   WHEN CT-TXT = "FILE" OR CT-TXT = "STATUS"
                       PERFORM ADVANCE
                       IF CT-TXT = "STATUS"
                           PERFORM ADVANCE
                       END-IF
                       IF CT-TXT = "IS"
                           PERFORM ADVANCE
                       END-IF
                       MOVE P-TI TO F-STT(F-N)
                       PERFORM ADVANCE
                   WHEN OTHER
                       MOVE "only LINE SEQUENTIAL files are supported"
                           TO ER-MSG
                       PERFORM FATAL
               END-EVALUATE
           END-PERFORM
           IF F-ORG(F-N) NOT = "L"
               MOVE "say ORGANIZATION IS LINE SEQUENTIAL" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM ADVANCE.
      *================================================================
      * DATA DIVISION
      *================================================================
       PARSE-DATA-DIV.
           IF CT-TXT = "DATA"
               PERFORM ADVANCE
               MOVE "DIVISION" TO W-NAME
               PERFORM EXPECT-WORD
               PERFORM EXPECT-PERIOD
           END-IF
           PERFORM UNTIL CT-TXT = "PROCEDURE"
               EVALUATE TRUE
                   WHEN CT-TYP = "E"
                       MOVE "no PROCEDURE DIVISION" TO ER-MSG
                       PERFORM FATAL
                   WHEN CT-TXT = "FILE" AND NT-TXT = "SECTION"
                       PERFORM ADVANCE
                       PERFORM ADVANCE
                       PERFORM EXPECT-PERIOD
                   WHEN CT-TXT = "WORKING-STORAGE"
                       PERFORM ADVANCE
                       MOVE "SECTION" TO W-NAME
                       PERFORM EXPECT-WORD
                       PERFORM EXPECT-PERIOD
                       MOVE 0 TO CUR-FILE
                   WHEN CT-TXT = "FD"
                       PERFORM ADVANCE
                       PERFORM FIND-FILE-Q
                       IF W-FOUND = 0
                           MOVE "FD for a file with no SELECT"
                               TO ER-MSG
                           PERFORM FATAL
                       END-IF
                       MOVE W-FOUND TO CUR-FILE
                       PERFORM UNTIL CT-TYP = "."
                           PERFORM ADVANCE
                       END-PERFORM
                       PERFORM ADVANCE
                   WHEN CT-TYP = "N"
                       PERFORM PARSE-ENTRY
                   WHEN OTHER
                       MOVE "unsupported DATA DIVISION entry"
                           TO ER-MSG
                       PERFORM FATAL
               END-EVALUATE
           END-PERFORM
           PERFORM ADVANCE
           MOVE "DIVISION" TO W-NAME
           PERFORM EXPECT-WORD
           IF CT-TXT = "USING"
               MOVE "PROCEDURE DIVISION USING is not supported"
                   TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM EXPECT-PERIOD
           MOVE P-TI TO P-PROC.
      * W-ISCL := "Y" when CT is a data description clause keyword
       CHK-CLAUSE.
           MOVE "N" TO W-ISCL
           IF CT-TYP = "W" AND
              (CT-TXT = "PIC" OR CT-TXT = "PICTURE"
              OR CT-TXT = "VALUE" OR CT-TXT = "VALUES"
              OR CT-TXT = "OCCURS" OR CT-TXT = "REDEFINES"
              OR CT-TXT = "USAGE" OR CT-TXT = "DISPLAY")
               MOVE "Y" TO W-ISCL
           END-IF
           IF CT-TYP = "W"
               PERFORM CHK-USAGE
               IF W-ISUS = "Y"
                   MOVE "Y" TO W-ISCL
               END-IF
           END-IF.
      * W-ISUS := "Y" when CT names a USAGE
       CHK-USAGE.
           MOVE "N" TO W-ISUS
           IF CT-TXT = "COMP" OR CT-TXT = "COMPUTATIONAL"
              OR CT-TXT = "COMP-3" OR CT-TXT = "COMPUTATIONAL-3"
              OR CT-TXT = "PACKED-DECIMAL" OR CT-TXT = "BINARY"
              OR CT-TXT = "COMP-4" OR CT-TXT = "COMPUTATIONAL-4"
              OR CT-TXT = "COMP-5" OR CT-TXT = "COMPUTATIONAL-5"
              OR CT-TXT = "BINARY-CHAR" OR CT-TXT = "BINARY-SHORT"
              OR CT-TXT = "BINARY-LONG" OR CT-TXT = "BINARY-DOUBLE"
               MOVE "Y" TO W-ISUS
           END-IF.
      *
       PARSE-ENTRY.
           MOVE CT-TXT TO X-TXT
           MOVE CT-LEN TO X-LEN
           PERFORM TXT-TO-NUM
           MOVE W-NUM TO E-LVL
           IF NOT ((E-LVL >= 1 AND E-LVL <= 49) OR E-LVL = 77
                   OR E-LVL = 88)
               MOVE "unsupported level number" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF D-N >= 4000
               MOVE "too many data items (limit 4000)" TO ER-MSG
               PERFORM FATAL
           END-IF
           ADD 1 TO D-N
           MOVE SPACES TO D-NAME(D-N)
           MOVE E-LVL TO D-LVL(D-N)
           MOVE 0 TO D-PAR(D-N)
           MOVE 0 TO D-OFF(D-N)
           MOVE 0 TO D-LEN(D-N)
           MOVE "G" TO D-CLS(D-N)
           MOVE 0 TO D-DIG(D-N)
           MOVE 0 TO D-SCL(D-N)
           MOVE "0" TO D-SGN(D-N)
           MOVE "D" TO D-USE(D-N)
           MOVE 0 TO D-OCC(D-N)
           MOVE 0 TO D-RED(D-N)
           MOVE 0 TO D-VT(D-N)
           MOVE 0 TO D-VN(D-N)
           MOVE 0 TO D-CUR(D-N)
           MOVE 0 TO D-FIL(D-N)
           MOVE CT-LIN TO D-LIN(D-N)
           PERFORM ADVANCE
           PERFORM CHK-CLAUSE
           IF CT-TYP = "W" AND W-ISCL = "N"
               IF CT-TXT NOT = "FILLER"
                   IF CT-LEN > 31
                       MOVE "data name longer than 31" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE CT-TXT TO D-NAME(D-N)
               END-IF
               PERFORM ADVANCE
           END-IF
           EVALUATE TRUE
               WHEN E-LVL = 88
                   IF LAST-REAL = 0
                       MOVE "level 88 with no item above it" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE LAST-REAL TO D-PAR(D-N)
                   MOVE "C" TO D-CLS(D-N)
               WHEN E-LVL = 1 OR E-LVL = 77
                   MOVE 1 TO LS-N
                   MOVE D-N TO LS-IX(1)
                   IF E-LVL = 1
                       MOVE CUR-FILE TO D-FIL(D-N)
                   END-IF
               WHEN OTHER
                   MOVE "N" TO W-STOP
                   PERFORM UNTIL W-STOP = "Y"
                       IF LS-N = 0
                           MOVE "Y" TO W-STOP
                       ELSE
                           MOVE LS-IX(LS-N) TO W-DP
                           IF D-LVL(W-DP) >= E-LVL
                               SUBTRACT 1 FROM LS-N
                           ELSE
                               MOVE "Y" TO W-STOP
                           END-IF
                       END-IF
                   END-PERFORM
                   IF LS-N = 0
                       MOVE "level number has no group above it"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE LS-IX(LS-N) TO W-DP
                   IF D-CLS(W-DP) NOT = "G" OR D-LVL(W-DP) = 77
                       MOVE "an elementary item has subordinates"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE W-DP TO D-PAR(D-N)
                   IF LS-N >= 60
                       MOVE "levels nested too deeply" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   ADD 1 TO LS-N
                   MOVE D-N TO LS-IX(LS-N)
           END-EVALUATE
           IF E-LVL NOT = 88
               MOVE D-N TO LAST-REAL
           END-IF
           PERFORM UNTIL CT-TYP = "."
               PERFORM PARSE-CLAUSE
           END-PERFORM
           IF D-USE(D-N) NOT = "D"
               PERFORM FIX-USAGE
           END-IF
           PERFORM ADVANCE
           IF E-LVL = 88 AND D-VT(D-N) = 0
               MOVE "level 88 needs a VALUE" TO ER-MSG
               PERFORM FATAL
           END-IF.
      *
       PARSE-CLAUSE.
           EVALUATE TRUE
               WHEN CT-TXT = "PIC" OR CT-TXT = "PICTURE"
                   PERFORM ADVANCE
                   IF CT-TXT = "IS"
                       PERFORM ADVANCE
                   END-IF
                   PERFORM PARSE-PIC
                   PERFORM ADVANCE
               WHEN CT-TXT = "VALUE" OR CT-TXT = "VALUES"
                   PERFORM ADVANCE
                   IF CT-TXT = "IS" OR CT-TXT = "ARE"
                       PERFORM ADVANCE
                   END-IF
                   MOVE P-TI TO D-VT(D-N)
                   MOVE "N" TO W-STOP
                   PERFORM UNTIL W-STOP = "Y"
                       PERFORM CHK-CLAUSE
                       IF CT-TYP = "." OR CT-TYP = "E" OR W-ISCL = "Y"
                           MOVE "Y" TO W-STOP
                       ELSE
                           IF CT-TYP = "W" AND
                              (CT-TXT = "THRU" OR CT-TXT = "THROUGH")
                               MOVE "VALUE THRU is not supported"
                                   TO ER-MSG
                               PERFORM FATAL
                           END-IF
                           IF CT-TXT = "ALL" AND CT-TYP = "W"
                               PERFORM ADVANCE
                           END-IF
                           ADD 1 TO D-VN(D-N)
                           PERFORM ADVANCE
                       END-IF
                   END-PERFORM
                   IF D-VN(D-N) = 0
                       MOVE "VALUE needs a literal" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   IF D-VN(D-N) > 1 AND D-LVL(D-N) NOT = 88
                       MOVE "only level 88 takes a list of values"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
               WHEN CT-TXT = "OCCURS"
                   IF D-LVL(D-N) = 1 OR D-LVL(D-N) = 77
                       MOVE "OCCURS at level 01 or 77" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM ADVANCE
                   MOVE CT-TXT TO X-TXT
                   MOVE CT-LEN TO X-LEN
                   PERFORM TXT-TO-NUM
                   IF W-NUM = 0 OR W-NUM > 9999999
                       MOVE "bad OCCURS count" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE W-NUM TO D-OCC(D-N)
                   PERFORM ADVANCE
                   IF CT-TXT = "TIMES"
                       PERFORM ADVANCE
                   END-IF
                   IF CT-TXT = "INDEXED" OR CT-TXT = "DEPENDING"
                      OR CT-TXT = "ASCENDING" OR CT-TXT = "DESCENDING"
                      OR CT-TXT = "TO"
                       MOVE "only fixed OCCURS n TIMES is supported"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
               WHEN CT-TXT = "REDEFINES"
                   PERFORM ADVANCE
                   PERFORM FIND-DATA
                   MOVE W-FOUND TO D-RED(D-N)
                   PERFORM ADVANCE
               WHEN CT-TXT = "USAGE"
                   PERFORM ADVANCE
                   IF CT-TXT = "IS"
                       PERFORM ADVANCE
                   END-IF
                   PERFORM CHK-USAGE
                   IF W-ISUS = "N" AND CT-TXT NOT = "DISPLAY"
                       MOVE "this USAGE is not supported (ROADMAP)"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM USAGE-WORD
               WHEN CT-TXT = "DISPLAY"
                   PERFORM USAGE-WORD
               WHEN CT-TYP = "W"
                    AND (CT-TXT = "COMP" OR CT-TXT = "COMPUTATIONAL"
                    OR CT-TXT = "COMP-3" OR CT-TXT = "COMPUTATIONAL-3"
                    OR CT-TXT = "PACKED-DECIMAL" OR CT-TXT = "BINARY"
                    OR CT-TXT = "COMP-4" OR CT-TXT = "COMPUTATIONAL-4"
                    OR CT-TXT = "COMP-5" OR CT-TXT = "COMPUTATIONAL-5"
                    OR CT-TXT = "BINARY-CHAR" OR CT-TXT = "BINARY-SHORT"
                    OR CT-TXT = "BINARY-LONG"
                    OR CT-TXT = "BINARY-DOUBLE")
                   PERFORM USAGE-WORD
               WHEN CT-TYP = "W"
                    AND (CT-TXT = "COMP-1" OR CT-TXT = "COMP-2"
                    OR CT-TXT = "COMPUTATIONAL-1"
                    OR CT-TXT = "COMPUTATIONAL-2" OR CT-TXT = "COMP-6"
                    OR CT-TXT = "COMP-X" OR CT-TXT = "FLOAT-SHORT"
                    OR CT-TXT = "FLOAT-LONG" OR CT-TXT = "INDEX"
                    OR CT-TXT = "POINTER" OR CT-TXT = "NATIONAL")
                   MOVE "this USAGE is not supported (ROADMAP)"
                       TO ER-MSG
                   PERFORM FATAL
               WHEN OTHER
                   MOVE "unsupported clause in data description"
                       TO ER-MSG
                   PERFORM FATAL
           END-EVALUATE.
      * CT is a USAGE word for item D-N; advances past it
       USAGE-WORD.
           EVALUATE CT-TXT
               WHEN "DISPLAY"
                   MOVE "D" TO D-USE(D-N)
               WHEN "COMP-3"
               WHEN "COMPUTATIONAL-3"
               WHEN "PACKED-DECIMAL"
                   MOVE "P" TO D-USE(D-N)
               WHEN "COMP-5"
               WHEN "COMPUTATIONAL-5"
                   MOVE "N" TO D-USE(D-N)
               WHEN "BINARY-CHAR"
                   MOVE "1" TO D-USE(D-N)
               WHEN "BINARY-SHORT"
                   MOVE "2" TO D-USE(D-N)
               WHEN "BINARY-LONG"
                   MOVE "4" TO D-USE(D-N)
               WHEN "BINARY-DOUBLE"
                   MOVE "8" TO D-USE(D-N)
               WHEN OTHER
                   MOVE "B" TO D-USE(D-N)
           END-EVALUATE
           PERFORM ADVANCE
           IF D-USE(D-N) = "1" OR D-USE(D-N) = "2"
              OR D-USE(D-N) = "4" OR D-USE(D-N) = "8"
               MOVE "1" TO D-SGN(D-N)
               IF CT-TXT = "SIGNED" AND CT-TYP = "W"
                   PERFORM ADVANCE
               ELSE
                   IF CT-TXT = "UNSIGNED" AND CT-TYP = "W"
                       MOVE "0" TO D-SGN(D-N)
                       PERFORM ADVANCE
                   END-IF
               END-IF
           END-IF.
      * item D-N has a USAGE other than DISPLAY: its length and kind
       FIX-USAGE.
           IF D-USE(D-N) = "1" OR D-USE(D-N) = "2"
              OR D-USE(D-N) = "4" OR D-USE(D-N) = "8"
               IF D-CLS(D-N) NOT = "G"
                   MOVE "BINARY-CHAR and the like take no PICTURE"
                       TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE "N" TO D-CLS(D-N)
               MOVE 0 TO D-SCL(D-N)
               EVALUATE D-USE(D-N)
                   WHEN "1"
                       MOVE 1 TO D-LEN(D-N)
                       MOVE 2 TO D-DIG(D-N)
                   WHEN "2"
                       MOVE 2 TO D-LEN(D-N)
                       MOVE 4 TO D-DIG(D-N)
                   WHEN "4"
                       MOVE 4 TO D-LEN(D-N)
                       MOVE 9 TO D-DIG(D-N)
                   WHEN OTHER
                       MOVE 8 TO D-LEN(D-N)
                       MOVE 18 TO D-DIG(D-N)
               END-EVALUATE
               MOVE "N" TO D-USE(D-N)
           ELSE
               IF D-CLS(D-N) = "G"
                   MOVE "USAGE on a group item (ROADMAP)" TO ER-MSG
                   PERFORM FATAL
               END-IF
               IF D-CLS(D-N) NOT = "N"
                   MOVE "this USAGE needs a numeric PICTURE" TO ER-MSG
                   PERFORM FATAL
               END-IF
               IF D-USE(D-N) = "P"
                   MOVE 1 TO D-LEN(D-N)
                   MOVE D-DIG(D-N) TO W-D2
                   PERFORM UNTIL W-D2 < 2
                       ADD 1 TO D-LEN(D-N)
                       SUBTRACT 2 FROM W-D2
                   END-PERFORM
               ELSE
                   EVALUATE TRUE
                       WHEN D-DIG(D-N) <= 2
                           MOVE 1 TO D-LEN(D-N)
                       WHEN D-DIG(D-N) <= 4
                           MOVE 2 TO D-LEN(D-N)
                       WHEN D-DIG(D-N) <= 9
                           MOVE 4 TO D-LEN(D-N)
                       WHEN OTHER
                           MOVE 8 TO D-LEN(D-N)
                   END-EVALUATE
               END-IF
           END-IF
           IF D-USE(D-N) = "N" AND D-SGN(D-N) = "0"
               MOVE "U" TO D-USE(D-N)
           END-IF.
      * W-FMT := the format argument of numeric item W-FX for rt_gz,
      * rt_sz and the like: its sign flag when it is DISPLAY, else
      * RT_P(digits,signed), RT_B(...) or RT_N(...)
       FMT-OF.
           MOVE SPACES TO W-FMT
           IF D-USE(W-FX) = "D"
               MOVE D-SGN(W-FX) TO W-FMT
           ELSE
               EVALUATE D-USE(W-FX)
                   WHEN "P"
                       MOVE "RT_P(" TO W-FMT
                   WHEN "B"
                       MOVE "RT_B(" TO W-FMT
                   WHEN OTHER
                       MOVE "RT_N(" TO W-FMT
               END-EVALUATE
               MOVE D-DIG(W-FX) TO W-D2
               IF W-D2 < 10
                   MOVE W-D2(2:1) TO W-FMT(6:1)
                   MOVE 7 TO W-FP
               ELSE
                   MOVE W-D2 TO W-FMT(6:2)
                   MOVE 8 TO W-FP
               END-IF
               MOVE "," TO W-FMT(W-FP:1)
               ADD 1 TO W-FP
               MOVE D-SGN(W-FX) TO W-FMT(W-FP:1)
               ADD 1 TO W-FP
               MOVE ")" TO W-FMT(W-FP:1)
           END-IF.
      * the PICTURE string in CT-TXT describes item D-N
       PARSE-PIC.
           MOVE 0 TO PC-X
           MOVE 0 TO PC-9
           MOVE "0" TO PC-S
           MOVE "N" TO PC-V
           MOVE 0 TO PC-SCL
           MOVE SPACE TO PC-PREV
           MOVE 1 TO PC-I
           PERFORM UNTIL PC-I > CT-LEN
               MOVE CT-TXT(PC-I:1) TO PC-CH
               EVALUATE TRUE
                   WHEN PC-CH = "X" OR PC-CH = "A"
                       ADD 1 TO PC-X
                       MOVE "X" TO PC-PREV
                   WHEN PC-CH = "9"
                       ADD 1 TO PC-9
                       IF PC-V = "Y"
                           ADD 1 TO PC-SCL
                       END-IF
                       MOVE "9" TO PC-PREV
                   WHEN PC-CH = "V"
                       IF PC-V = "Y"
                           MOVE "two V in a PICTURE" TO ER-MSG
                           PERFORM FATAL
                       END-IF
                       MOVE "Y" TO PC-V
                       MOVE "V" TO PC-PREV
                   WHEN PC-CH = "S" AND PC-I = 1
                       MOVE "1" TO PC-S
                   WHEN PC-CH = "("
                       MOVE 0 TO PC-REP
                       ADD 1 TO PC-I
                       MOVE CT-TXT(PC-I:1) TO PC-CH
                       PERFORM UNTIL PC-CH = ")"
                           IF PC-CH < "0" OR PC-CH > "9"
                              OR PC-I >= CT-LEN
                               MOVE "bad repeat count in PICTURE"
                                   TO ER-MSG
                               PERFORM FATAL
                           END-IF
                           MOVE PC-CH TO W-DIG
                           COMPUTE PC-REP = PC-REP * 10 + W-DIG
                           ADD 1 TO PC-I
                           MOVE CT-TXT(PC-I:1) TO PC-CH
                       END-PERFORM
                       IF PC-REP = 0
                           MOVE "bad repeat count in PICTURE" TO ER-MSG
                           PERFORM FATAL
                       END-IF
                       SUBTRACT 1 FROM PC-REP
                       EVALUATE PC-PREV
                           WHEN "X"
                               ADD PC-REP TO PC-X
                           WHEN "9"
                               ADD PC-REP TO PC-9
                               IF PC-V = "Y"
                                   ADD PC-REP TO PC-SCL
                               END-IF
                           WHEN OTHER
                               MOVE "bad repeat in PICTURE" TO ER-MSG
                               PERFORM FATAL
                       END-EVALUATE
                   WHEN OTHER
                       MOVE "PICTURE symbol not supported (ROADMAP)"
                           TO ER-MSG
                       PERFORM FATAL
               END-EVALUATE
               ADD 1 TO PC-I
           END-PERFORM
           IF PC-X > 0
               IF PC-S = "1"
                   MOVE "S in an alphanumeric PICTURE" TO ER-MSG
                   PERFORM FATAL
               END-IF
               IF PC-V = "Y"
                   MOVE "V in an alphanumeric PICTURE" TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE "A" TO D-CLS(D-N)
               COMPUTE D-LEN(D-N) = PC-X + PC-9
           ELSE
               IF PC-9 = 0 OR PC-9 > 18
                   MOVE "numeric PICTURE needs 1 to 18 digits"
                       TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE "N" TO D-CLS(D-N)
               MOVE PC-9 TO D-DIG(D-N)
               MOVE PC-9 TO D-LEN(D-N)
               MOVE PC-S TO D-SGN(D-N)
               MOVE PC-SCL TO D-SCL(D-N)
           END-IF.
      * W-SZ := the bytes item W-DK takes, all occurrences
       ITEM-SIZE.
           IF D-OCC(W-DK) > 0
               COMPUTE W-SZ = D-LEN(W-DK) * D-OCC(W-DK)
           ELSE
               MOVE D-LEN(W-DK) TO W-SZ
           END-IF.
      * every item gets its length, then its offset in ws[]
       LAYOUT-DATA.
           PERFORM VARYING W-DK FROM D-N BY -1 UNTIL W-DK < 1
               IF D-CLS(W-DK) NOT = "C"
                   IF D-CLS(W-DK) = "G" AND D-LEN(W-DK) = 0
                       MOVE D-LIN(W-DK) TO CT-LIN
                       MOVE 0 TO CT-LEN
                       MOVE "group item with no elementary items"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM ITEM-SIZE
                   IF D-PAR(W-DK) > 0 AND D-RED(W-DK) = 0
                       MOVE D-PAR(W-DK) TO W-DP
                       ADD W-SZ TO D-LEN(W-DP)
                   END-IF
               END-IF
           END-PERFORM
           PERFORM VARYING W-DK FROM 1 BY 1 UNTIL W-DK > D-N
               IF D-LVL(W-DK) = 1 AND D-FIL(W-DK) > 0
                   MOVE D-FIL(W-DK) TO W-FK
                   IF F-REC(W-FK) = 0
                       MOVE W-DK TO F-REC(W-FK)
                   END-IF
                   IF D-LEN(W-DK) > F-RL(W-FK)
                       MOVE D-LEN(W-DK) TO F-RL(W-FK)
                   END-IF
               END-IF
           END-PERFORM
           PERFORM VARYING W-FK FROM 1 BY 1 UNTIL W-FK > F-N
               IF F-REC(W-FK) = 0
                   MOVE 0 TO CT-LEN
                   MOVE "a file has no FD record" TO ER-MSG
                   PERFORM FATAL
               END-IF
           END-PERFORM
           PERFORM VARYING W-DK FROM 1 BY 1 UNTIL W-DK > D-N
               PERFORM ITEM-SIZE
               MOVE D-PAR(W-DK) TO W-DP
               EVALUATE TRUE
                   WHEN D-CLS(W-DK) = "C"
                       MOVE D-OFF(W-DP) TO D-OFF(W-DK)
                   WHEN W-DP = 0 AND D-FIL(W-DK) > 0
                       MOVE D-FIL(W-DK) TO W-FK
                       IF F-REC(W-FK) = W-DK
                           MOVE WS-SIZE TO D-OFF(W-DK)
                           ADD F-RL(W-FK) TO WS-SIZE
                       ELSE
                           MOVE F-REC(W-FK) TO W-DR
                           MOVE D-OFF(W-DR) TO D-OFF(W-DK)
                       END-IF
                   WHEN D-RED(W-DK) > 0
                       PERFORM LAYOUT-REDEF
                   WHEN W-DP = 0
                       MOVE WS-SIZE TO D-OFF(W-DK)
                       ADD W-SZ TO WS-SIZE
                   WHEN OTHER
                       MOVE D-CUR(W-DP) TO D-OFF(W-DK)
                       ADD W-SZ TO D-CUR(W-DP)
               END-EVALUATE
               MOVE D-OFF(W-DK) TO D-CUR(W-DK)
           END-PERFORM
           IF WS-SIZE = 0
               MOVE 1 TO WS-SIZE
           END-IF
           PERFORM VARYING W-FK FROM 1 BY 1 UNTIL W-FK > F-N
               IF F-STT(W-FK) > 0
                   MOVE F-STT(W-FK) TO P-TI
                   PERFORM LOAD-TOKS
                   PERFORM FIND-DATA
                   IF D-CLS(W-FOUND) = "C" OR D-LEN(W-FOUND) NOT = 2
                       MOVE "FILE STATUS needs a 2-byte item"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE W-FOUND TO F-STI(W-FK)
               END-IF
           END-PERFORM.
      *
       LAYOUT-REDEF.
           MOVE D-RED(W-DK) TO W-DR
           MOVE D-OFF(W-DR) TO D-OFF(W-DK)
           IF D-OCC(W-DR) > 0
               COMPUTE W-TSZ = D-LEN(W-DR) * D-OCC(W-DR)
           ELSE
               MOVE D-LEN(W-DR) TO W-TSZ
           END-IF
           IF W-SZ > W-TSZ
               MOVE D-LIN(W-DK) TO CT-LIN
               MOVE 0 TO CT-LEN
               MOVE "REDEFINES is larger than the item it redefines"
                   TO ER-MSG
               PERFORM FATAL
           END-IF.
      *================================================================
      * Name lookup
      *================================================================
      * W-FOUND := the data item named CT-TXT, or 0
       FIND-DATA-Q.
           MOVE 0 TO W-FOUND
           MOVE 0 TO W-FCNT
           IF CT-LEN <= 31 AND CT-TYP = "W"
               MOVE CT-TXT TO W-NAME
               PERFORM VARYING W-FDK FROM 1 BY 1 UNTIL W-FDK > D-N
                   IF D-NAME(W-FDK) = W-NAME
                       MOVE W-FDK TO W-FOUND
                       ADD 1 TO W-FCNT
                   END-IF
               END-PERFORM
           END-IF
           IF W-FCNT > 1
               MOVE "ambiguous name (qualification unsupported)"
                   TO ER-MSG
               PERFORM FATAL
           END-IF.
      *
       FIND-DATA.
           PERFORM FIND-DATA-Q
           IF W-FOUND = 0
               MOVE "undefined data name" TO ER-MSG
               PERFORM FATAL
           END-IF.
      *
       FIND-PARA-Q.
           MOVE 0 TO W-FOUND
           IF CT-LEN <= 31 AND CT-TYP = "W"
               MOVE CT-TXT TO W-NAME
               PERFORM VARYING W-FDK FROM 1 BY 1 UNTIL W-FDK > P-N
                   IF P-NAME(W-FDK) = W-NAME
                       MOVE W-FDK TO W-FOUND
                   END-IF
               END-PERFORM
           END-IF.
      *
       FIND-PARA.
           PERFORM FIND-PARA-Q
           IF W-FOUND = 0
               MOVE "undefined paragraph name" TO ER-MSG
               PERFORM FATAL
           END-IF.
      *
       FIND-FILE-Q.
           MOVE 0 TO W-FOUND
           IF CT-LEN <= 31 AND CT-TYP = "W"
               MOVE CT-TXT TO W-NAME
               PERFORM VARYING W-FDK FROM 1 BY 1 UNTIL W-FDK > F-N
                   IF F-NAME(W-FDK) = W-NAME
                       MOVE W-FDK TO W-FOUND
                   END-IF
               END-PERFORM
           END-IF.
      *
       FIND-FILE.
           PERFORM FIND-FILE-Q
           IF W-FOUND = 0
               MOVE "undefined file name" TO ER-MSG
               PERFORM FATAL
           END-IF.
      * W-YES := "Y" when CT can start a data reference
       IS-DATA-WORD.
           MOVE "N" TO W-YES
           IF CT-TYP = "W"
               IF CT-TXT = "RETURN-CODE"
                   MOVE "Y" TO W-YES
               ELSE
                   PERFORM FIND-DATA-Q
                   IF W-FOUND > 0
                       MOVE "Y" TO W-YES
                   END-IF
               END-IF
           END-IF.
      * W-YES := "Y" when CT can start an operand
       IS-OPND-START.
           MOVE "N" TO W-YES
           EVALUATE TRUE
               WHEN CT-TYP = "A" OR CT-TYP = "N"
                   MOVE "Y" TO W-YES
               WHEN CT-TYP NOT = "W"
                   CONTINUE
               WHEN CT-TXT = "SPACE" OR CT-TXT = "SPACES"
                    OR CT-TXT = "ZERO" OR CT-TXT = "ZEROS"
                    OR CT-TXT = "ZEROES" OR CT-TXT = "QUOTE"
                    OR CT-TXT = "QUOTES" OR CT-TXT = "ALL"
                    OR CT-TXT = "HIGH-VALUE" OR CT-TXT = "HIGH-VALUES"
                    OR CT-TXT = "LOW-VALUE" OR CT-TXT = "LOW-VALUES"
                   MOVE "Y" TO W-YES
               WHEN OTHER
                   PERFORM IS-DATA-WORD
           END-EVALUATE.
      *================================================================
      * Paragraphs: a word in Area A (columns 8-11) of the PROCEDURE
      * DIVISION names a paragraph, or a section when SECTION follows.
      *================================================================
       SCAN-PARAS.
           MOVE P-PROC TO W-K
           PERFORM UNTIL W-K > TK-N
               IF TK-COL(W-K) < 12 AND TK-TYP(W-K) = "W"
                   MOVE W-K TO L-IX
                   PERFORM LOAD-ONE
                   IF L-TXT = "END"
                       MOVE TK-N TO W-K
                   ELSE
                       PERFORM SCAN-ONE-PARA
                   END-IF
               END-IF
               ADD 1 TO W-K
           END-PERFORM.
      *
       SCAN-ONE-PARA.
           MOVE L-LIN TO CT-LIN
           MOVE L-LEN TO CT-LEN
           MOVE L-TXT TO CT-TXT
           MOVE "W" TO CT-TYP
           IF L-TXT = "DECLARATIVES"
               MOVE "DECLARATIVES are not supported" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM FIND-PARA-Q
           IF W-FOUND > 0
               MOVE "duplicate paragraph name" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF L-LEN > 31
               MOVE "paragraph name longer than 31" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF P-N >= 3000
               MOVE "too many paragraphs (limit 3000)" TO ER-MSG
               PERFORM FATAL
           END-IF
           ADD 1 TO P-N
           MOVE L-TXT TO P-NAME(P-N)
           MOVE W-K TO P-TOK(P-N)
           MOVE "N" TO P-SEC(P-N)
           COMPUTE L-IX = W-K + 1
           PERFORM LOAD-ONE
           IF L-TXT = "SECTION"
               MOVE "Y" TO P-SEC(P-N)
           ELSE
               IF L-TYP NOT = "."
                   MOVE "statement in Area A, or paragraph without ."
                       TO ER-MSG
                   PERFORM FATAL
               END-IF
           END-IF.
      *================================================================
      * Operands
      *================================================================
      * R-GRP := the operand at CT; advances past it
       PARSE-OPND.
           MOVE SPACES TO R-GRP
           MOVE 0 TO R-ITM
           MOVE 0 TO R-AL
           MOVE 0 TO R-NL
           MOVE 0 TO R-LTL
           MOVE 0 TO R-VL
           MOVE "N" TO R-RM
           MOVE "N" TO R-DIV
           MOVE "0" TO R-SGN
           MOVE 0 TO R-SCL
           MOVE "D" TO R-USE
           EVALUATE TRUE
               WHEN CT-TYP = "N"
                   PERFORM OPND-NUMLIT
               WHEN CT-TYP = "A"
                   PERFORM OPND-ALNLIT
               WHEN CT-TYP NOT = "W"
                   MOVE "expected an operand" TO ER-MSG
                   PERFORM FATAL
               WHEN CT-TXT = "SPACE" OR CT-TXT = "SPACES"
                   MOVE "32" TO R-FIG
                   PERFORM OPND-FIG
               WHEN CT-TXT = "ZERO" OR CT-TXT = "ZEROS"
                    OR CT-TXT = "ZEROES"
                   MOVE "48" TO R-FIG
                   PERFORM OPND-FIG
                   MOVE "0LL" TO R-VAL
                   MOVE 3 TO R-VL
               WHEN CT-TXT = "HIGH-VALUE" OR CT-TXT = "HIGH-VALUES"
                   MOVE "255" TO R-FIG
                   PERFORM OPND-FIG
               WHEN CT-TXT = "LOW-VALUE" OR CT-TXT = "LOW-VALUES"
                   MOVE "0" TO R-FIG
                   PERFORM OPND-FIG
               WHEN CT-TXT = "QUOTE" OR CT-TXT = "QUOTES"
                   MOVE "34" TO R-FIG
                   PERFORM OPND-FIG
               WHEN CT-TXT = "ALL"
                   PERFORM ADVANCE
                   IF CT-TYP NOT = "A"
                       MOVE "ALL needs an alphanumeric literal"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM OPND-ALNLIT
                   MOVE "F" TO R-KND
                   MOVE "F" TO R-CLS
                   MOVE "ALL" TO R-FIG
               WHEN CT-TXT = "RETURN-CODE"
                   MOVE "S" TO R-KND
                   MOVE "N" TO R-CLS
                   MOVE "rt_rc" TO R-VAL
                   MOVE 5 TO R-VL
                   PERFORM ADVANCE
               WHEN CT-TXT = "FUNCTION"
                   MOVE "intrinsic functions are not supported"
                       TO ER-MSG
                   PERFORM FATAL
               WHEN OTHER
                   PERFORM OPND-DATA
           END-EVALUATE.
      *
       OPND-FIG.
           MOVE "F" TO R-KND
           MOVE "F" TO R-CLS
           PERFORM ADVANCE.
      *
       OPND-NUMLIT.
           MOVE "N" TO R-KND
           MOVE "N" TO R-CLS
           MOVE CT-TXT TO R-LIT
           MOVE CT-LEN TO R-LTL
           MOVE 1 TO B-IX
           PERFORM B-CLR
           MOVE 0 TO W-J
           MOVE "0" TO W-NEGL
           MOVE "N" TO W-DOT
           PERFORM VARYING W-I FROM 1 BY 1 UNTIL W-I > CT-LEN
               MOVE CT-TXT(W-I:1) TO W-C1
               EVALUATE TRUE
                   WHEN W-C1 = "."
                       IF W-DOT = "Y"
                           MOVE "two decimal points in a literal"
                               TO ER-MSG
                           PERFORM FATAL
                       END-IF
                       MOVE "Y" TO W-DOT
                   WHEN W-C1 = "-"
                       MOVE "1" TO W-NEGL
                   WHEN W-C1 = "+"
                       CONTINUE
                   WHEN OTHER
                       ADD 1 TO W-J
                       IF W-DOT = "Y"
                           ADD 1 TO R-SCL
                       END-IF
                       PERFORM B-C1
               END-EVALUATE
           END-PERFORM
           IF W-J > 18
               MOVE "numeric literal longer than 18 digits" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM B-TOX
           MOVE X-TXT TO RS-TXT
           MOVE X-LEN TO RS-L
           PERFORM B-CLR
           MOVE "(const~unsigned~char~*)" TO W-LIT
           PERFORM B-W
           MOVE QUOTE TO W-C1
           PERFORM B-C1
           PERFORM B-X
           MOVE QUOTE TO W-C1
           PERFORM B-C1
           PERFORM B-TOX
           MOVE X-TXT TO R-ADR
           MOVE X-LEN TO R-AL
           MOVE RS-L TO W-NUM
           PERFORM NUM-TO-TXT
           MOVE N-TXT TO R-LNX
           MOVE N-L TO R-NL
           PERFORM B-CLR
           IF W-NEGL = "1"
               MOVE "(-" TO W-LIT
               PERFORM B-W
           END-IF
      * no leading zeros: C reads 010 as octal
           MOVE 1 TO W-K
           PERFORM UNTIL W-K >= RS-L OR RS-TXT(W-K:1) NOT = "0"
               ADD 1 TO W-K
           END-PERFORM
           COMPUTE X-LEN = RS-L - W-K + 1
           MOVE RS-TXT(W-K:X-LEN) TO X-TXT
           PERFORM B-X
           MOVE "LL" TO W-LIT
           PERFORM B-W
           IF W-NEGL = "1"
               MOVE ")" TO W-LIT
               PERFORM B-W
           END-IF
           PERFORM B-TOX
           MOVE X-TXT TO R-VAL
           MOVE X-LEN TO R-VL
           PERFORM ADVANCE.
      *
       OPND-ALNLIT.
           MOVE "A" TO R-KND
           MOVE "A" TO R-CLS
           MOVE CT-TXT TO R-LIT
           MOVE CT-LEN TO R-LTL
           MOVE 1 TO B-IX
           PERFORM B-CLR
           MOVE "(const~unsigned~char~*)" TO W-LIT
           PERFORM B-W
           MOVE QUOTE TO W-C1
           PERFORM B-C1
           MOVE CT-TXT TO X-TXT
           MOVE CT-LEN TO X-LEN
           PERFORM B-ESC
           MOVE QUOTE TO W-C1
           PERFORM B-C1
           PERFORM B-TOX
           MOVE X-TXT TO R-ADR
           MOVE X-LEN TO R-AL
           MOVE CT-LEN TO W-NUM
           PERFORM NUM-TO-TXT
           MOVE N-TXT TO R-LNX
           MOVE N-L TO R-NL
           PERFORM ADVANCE.
      * a data reference, with subscripts and reference modification
       OPND-DATA.
           PERFORM FIND-DATA
           MOVE W-FOUND TO W-DI
           MOVE W-DI TO R-ITM
           MOVE "D" TO R-KND
           IF D-CLS(W-DI) = "C"
               MOVE D-PAR(W-DI) TO W-PI
               MOVE "C" TO R-CLS
               MOVE D-CLS(W-PI) TO R-PCL
           ELSE
               MOVE W-DI TO W-PI
               MOVE D-CLS(W-DI) TO R-CLS
               MOVE D-CLS(W-DI) TO R-PCL
           END-IF
           MOVE W-PI TO W-FX
           PERFORM FMT-OF
           MOVE W-FMT TO R-SGN
           MOVE D-USE(W-PI) TO R-USE
           MOVE D-SCL(W-PI) TO R-SCL
           MOVE 0 TO DM-N
           MOVE W-DI TO W-K
           PERFORM UNTIL W-K = 0
               IF D-OCC(W-K) > 0
                   IF DM-N >= 7
                       MOVE "more than 7 dimensions" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   ADD 1 TO DM-N
                   MOVE W-K TO DM-IX(DM-N)
               END-IF
               MOVE D-PAR(W-K) TO W-K
           END-PERFORM
           PERFORM ADVANCE
           MOVE 1 TO B-IX
           PERFORM B-CLR
           MOVE "(ws~+~" TO W-LIT
           PERFORM B-W
           MOVE D-OFF(W-DI) TO W-NUM
           PERFORM B-N
           IF DM-N > 0
               IF CT-TXT NOT = "(" OR CT-TYP NOT = "P"
                   MOVE "subscript required" TO ER-MSG
                   PERFORM FATAL
               END-IF
               PERFORM ADVANCE
               MOVE DM-N TO W-J
               PERFORM UNTIL W-J = 0
                   PERFORM PARSE-MINI
                   MOVE 1 TO B-IX
                   MOVE "~+~rt_ix(" TO W-LIT
                   PERFORM B-W
                   MOVE M-TXT TO X-TXT
                   MOVE M-L TO X-LEN
                   PERFORM B-X
                   MOVE ",~" TO W-LIT
                   PERFORM B-W
                   MOVE DM-IX(W-J) TO W-K
                   MOVE D-OCC(W-K) TO W-NUM
                   PERFORM B-N
                   MOVE ")~*~" TO W-LIT
                   PERFORM B-W
                   MOVE D-LEN(W-K) TO W-NUM
                   PERFORM B-N
                   SUBTRACT 1 FROM W-J
               END-PERFORM
               IF CT-TXT NOT = ")"
                   MOVE "expected ) after subscripts" TO ER-MSG
                   PERFORM FATAL
               END-IF
               PERFORM ADVANCE
           END-IF
           MOVE ")" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           MOVE X-TXT TO R-ADR
           MOVE X-LEN TO R-AL
           MOVE D-LEN(W-PI) TO W-NUM
           PERFORM NUM-TO-TXT
           MOVE N-TXT TO R-LNX
           MOVE N-L TO R-NL
           IF R-PCL = "N"
               PERFORM B-CLR
               MOVE "rt_gz(" TO W-LIT
               PERFORM B-W
               MOVE R-ADR TO X-TXT
               MOVE R-AL TO X-LEN
               PERFORM B-X
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE R-LNX TO X-TXT
               MOVE R-NL TO X-LEN
               PERFORM B-X
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE R-SGN TO W-LIT
               PERFORM B-W
               MOVE ")" TO W-LIT
               PERFORM B-W
               PERFORM B-TOX
               MOVE X-TXT TO R-VAL
               MOVE X-LEN TO R-VL
           END-IF
           IF CT-TXT = "(" AND CT-TYP = "P"
               PERFORM OPND-REFMOD
           END-IF.
      * (start : [length]) after a data reference
       OPND-REFMOD.
           IF R-CLS = "C"
               MOVE "reference modification of a condition name"
                   TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM ADVANCE
           PERFORM PARSE-MINI
           MOVE M-TXT TO RS-TXT
           MOVE M-L TO RS-L
           IF CT-TXT NOT = ":"
               MOVE "expected : in reference modification" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM ADVANCE
           MOVE "N" TO RL-HAVE
           IF CT-TXT NOT = ")"
               PERFORM PARSE-MINI
               MOVE M-TXT TO RL-TXT
               MOVE M-L TO RL-L
               MOVE "Y" TO RL-HAVE
           END-IF
           IF CT-TXT NOT = ")"
               MOVE "expected ) after reference modification"
                   TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM ADVANCE
           MOVE 1 TO B-IX
           PERFORM B-CLR
           MOVE "(" TO W-LIT
           PERFORM B-W
           MOVE R-ADR TO X-TXT
           MOVE R-AL TO X-LEN
           PERFORM B-X
           MOVE "~+~rt_rs(" TO W-LIT
           PERFORM B-W
           MOVE RS-TXT TO X-TXT
           MOVE RS-L TO X-LEN
           PERFORM B-X
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE R-LNX TO X-TXT
           MOVE R-NL TO X-LEN
           PERFORM B-X
           MOVE "))" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           MOVE X-TXT TO TM-GRP
           MOVE X-LEN TO W-Q
           PERFORM B-CLR
           IF RL-HAVE = "Y"
               MOVE "rt_rl(" TO W-LIT
               PERFORM B-W
               MOVE RS-TXT TO X-TXT
               MOVE RS-L TO X-LEN
               PERFORM B-X
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE RL-TXT TO X-TXT
               MOVE RL-L TO X-LEN
               PERFORM B-X
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE R-LNX TO X-TXT
               MOVE R-NL TO X-LEN
               PERFORM B-X
               MOVE ")" TO W-LIT
               PERFORM B-W
           ELSE
               MOVE "(int)(" TO W-LIT
               PERFORM B-W
               MOVE R-LNX TO X-TXT
               MOVE R-NL TO X-LEN
               PERFORM B-X
               MOVE "~-~rt_rs(" TO W-LIT
               PERFORM B-W
               MOVE RS-TXT TO X-TXT
               MOVE RS-L TO X-LEN
               PERFORM B-X
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE R-LNX TO X-TXT
               MOVE R-NL TO X-LEN
               PERFORM B-X
               MOVE "))" TO W-LIT
               PERFORM B-W
           END-IF
           PERFORM B-TOX
           MOVE X-TXT TO R-LNX
           MOVE X-LEN TO R-NL
           MOVE TM-GRP TO R-ADR
           MOVE W-Q TO R-AL
           MOVE "Y" TO R-RM
           MOVE "A" TO R-CLS
           MOVE SPACES TO R-VAL
           MOVE 0 TO R-VL.
      * M-TXT := C text of a subscript or reference modifier:
      * integers and unsubscripted numeric items joined by + - *
       PARSE-MINI.
           MOVE 2 TO B-IX
           PERFORM B-CLR
           MOVE "(" TO W-LIT
           PERFORM B-W
           MOVE "N" TO W-STOP
           PERFORM UNTIL W-STOP = "Y"
               EVALUATE TRUE
                   WHEN CT-TYP = "N"
                       PERFORM VARYING W-I FROM 1 BY 1
                               UNTIL W-I > CT-LEN
                           IF CT-TXT(W-I:1) = "."
                               MOVE "subscript is not an integer"
                                   TO ER-MSG
                               PERFORM FATAL
                           END-IF
                       END-PERFORM
                       MOVE CT-TXT TO X-TXT
                       MOVE CT-LEN TO X-LEN
                       MOVE 2 TO B-IX
                       PERFORM B-X
                       MOVE "LL" TO W-LIT
                       PERFORM B-W
                   WHEN CT-TYP = "W"
                       PERFORM FIND-DATA
                       MOVE W-FOUND TO W-K
                       IF D-CLS(W-K) NOT = "N"
                           MOVE "subscript is not a numeric item"
                               TO ER-MSG
                           PERFORM FATAL
                       END-IF
                       IF D-SCL(W-K) NOT = 0
                           MOVE "subscript is not an integer"
                               TO ER-MSG
                           PERFORM FATAL
                       END-IF
                       PERFORM MINI-NO-DIMS
                       MOVE 2 TO B-IX
                       MOVE "rt_gz((ws~+~" TO W-LIT
                       PERFORM B-W
                       MOVE D-OFF(W-K) TO W-NUM
                       PERFORM B-N
                       MOVE "),~" TO W-LIT
                       PERFORM B-W
                       MOVE D-LEN(W-K) TO W-NUM
                       PERFORM B-N
                       MOVE ",~" TO W-LIT
                       PERFORM B-W
                       MOVE W-K TO W-FX
                       PERFORM FMT-OF
                       MOVE W-FMT TO W-LIT
                       PERFORM B-W
                       MOVE ")" TO W-LIT
                       PERFORM B-W
                   WHEN OTHER
                       MOVE "expected a subscript" TO ER-MSG
                       PERFORM FATAL
               END-EVALUATE
               PERFORM ADVANCE
               IF CT-TYP = "O" AND (CT-TXT = "+" OR CT-TXT = "-"
                                     OR CT-TXT = "*")
                   MOVE "~" TO W-LIT
                   PERFORM B-W
                   MOVE CT-TXT TO W-LIT
                   PERFORM B-W
                   MOVE "~" TO W-LIT
                   PERFORM B-W
                   PERFORM ADVANCE
               ELSE
                   MOVE "Y" TO W-STOP
               END-IF
           END-PERFORM
           MOVE ")" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           MOVE X-TXT TO M-TXT
           MOVE X-LEN TO M-L.
      * item W-K must not be subscripted
       MINI-NO-DIMS.
           MOVE W-K TO W-DR
           PERFORM UNTIL W-DR = 0
               IF D-OCC(W-DR) > 0
                   MOVE "subscripts inside subscripts are not supported"
                       TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE D-PAR(W-DR) TO W-DR
           END-PERFORM.
      *================================================================
      * Arithmetic expressions (shunting yard). Leaves R-GRP as the
      * single operand, or as kind E with R-VAL the C expression.
      *================================================================
       PARSE-EXPR.
           MOVE 0 TO ES-N
           MOVE 0 TO OS-N
           MOVE 0 TO EX-OPS
           MOVE 0 TO EX-PAR
           MOVE "O" TO EX-WANT
           MOVE "N" TO EX-DONE
           PERFORM UNTIL EX-DONE = "Y"
               IF EX-WANT = "O"
                   PERFORM EXPR-OPERAND
               ELSE
                   PERFORM EXPR-OPERATOR
               END-IF
           END-PERFORM
           PERFORM UNTIL OS-N = 0
               IF OS-OP(OS-N) = "("
                   MOVE "missing )" TO ER-MSG
                   PERFORM FATAL
               END-IF
               PERFORM EXPR-REDUCE
           END-PERFORM
           IF EX-OPS > 0
               MOVE SPACES TO R-GRP
               MOVE "E" TO R-KND
               MOVE "N" TO R-CLS
               MOVE "N" TO R-RM
               MOVE "0" TO R-SGN
               MOVE "D" TO R-USE
               MOVE 0 TO R-ITM
               MOVE 0 TO R-AL
               MOVE 0 TO R-NL
               MOVE 0 TO R-LTL
               MOVE ES-DIV(1) TO R-DIV
               MOVE ES-SCL(1) TO R-SCL
               MOVE ES-L(1) TO R-VL
               MOVE ES-T(1) TO R-VAL
           END-IF.
      *
       EXPR-OPERAND.
           EVALUATE TRUE
               WHEN CT-TYP = "P" AND CT-TXT = "("
                   PERFORM EXPR-PUSH-OP-CT
                   ADD 1 TO EX-PAR
                   PERFORM ADVANCE
               WHEN CT-TYP = "O" AND (CT-TXT = "-" OR CT-TXT = "+")
                   IF CT-TXT = "-"
                       MOVE "u-" TO EX-OP
                   ELSE
                       MOVE "u+" TO EX-OP
                   END-IF
                   PERFORM EXPR-PUSH-OP
                   PERFORM ADVANCE
               WHEN OTHER
                   PERFORM PARSE-OPND
                   IF ES-N >= 40
                       MOVE "expression too complex" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   ADD 1 TO ES-N
                   MOVE R-DIV TO ES-DIV(ES-N)
                   MOVE R-SCL TO ES-SCL(ES-N)
                   MOVE R-VL TO ES-L(ES-N)
                   MOVE R-VAL TO ES-T(ES-N)
                   MOVE "P" TO EX-WANT
           END-EVALUATE.
      *
       EXPR-OPERATOR.
           IF CT-TYP = "O" AND (CT-TXT = "+" OR CT-TXT = "-"
                  OR CT-TXT = "*" OR CT-TXT = "/" OR CT-TXT = "**")
               MOVE CT-TXT TO EX-OP
               PERFORM EXPR-PREC
               MOVE EX-PR TO EX-TPR
               MOVE "Y" TO EX-RED
               PERFORM UNTIL EX-RED = "N"
                   IF OS-N = 0
                       MOVE "N" TO EX-RED
                   ELSE
                       MOVE OS-OP(OS-N) TO EX-OP
                       PERFORM EXPR-PREC
                       IF EX-PR >= EX-TPR AND EX-OP NOT = "("
                           PERFORM EXPR-REDUCE
                       ELSE
                           MOVE "N" TO EX-RED
                       END-IF
                   END-IF
               END-PERFORM
               PERFORM EXPR-PUSH-OP-CT
               MOVE "O" TO EX-WANT
               PERFORM ADVANCE
           ELSE
               IF CT-TYP = "P" AND CT-TXT = ")" AND EX-PAR > 0
                   PERFORM UNTIL OS-OP(OS-N) = "("
                       PERFORM EXPR-REDUCE
                   END-PERFORM
                   SUBTRACT 1 FROM OS-N
                   SUBTRACT 1 FROM EX-PAR
                   PERFORM ADVANCE
               ELSE
                   MOVE "Y" TO EX-DONE
               END-IF
           END-IF.
      *
       EXPR-PUSH-OP-CT.
           MOVE CT-TXT TO EX-OP
           PERFORM EXPR-PUSH-OP.
      *
       EXPR-PUSH-OP.
           IF OS-N >= 40
               MOVE "expression too complex" TO ER-MSG
               PERFORM FATAL
           END-IF
           ADD 1 TO OS-N
           MOVE EX-OP TO OS-OP(OS-N)
           ADD 1 TO EX-OPS.
      * EX-PR := precedence of EX-OP
       EXPR-PREC.
           EVALUATE EX-OP
               WHEN "u-"
               WHEN "u+"
                   MOVE 4 TO EX-PR
               WHEN "**"
                   MOVE 3 TO EX-PR
               WHEN "*"
               WHEN "/"
                   MOVE 2 TO EX-PR
               WHEN "+"
               WHEN "-"
                   MOVE 1 TO EX-PR
               WHEN OTHER
                   MOVE 0 TO EX-PR
           END-EVALUATE.
      * apply the operator on top of the stack
       EXPR-REDUCE.
           MOVE OS-OP(OS-N) TO EX-OP
           SUBTRACT 1 FROM OS-N
           IF ES-N = 0
               MOVE "operator without an operand" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF ES-L(ES-N) = 0
               MOVE "alphanumeric operand in arithmetic" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF EX-OP = "u-" OR EX-OP = "u+"
               MOVE ES-T(ES-N) TO OA-TXT
               MOVE ES-L(ES-N) TO OA-L
               MOVE ES-DIV(ES-N) TO OA-DIV
               MOVE ES-SCL(ES-N) TO OA-SCL
               IF OA-DIV = "Y"
                   PERFORM OA-TO-DEC
               END-IF
               MOVE 3 TO B-IX
               PERFORM B-CLR
               IF EX-OP = "u-"
                   IF OA-DIV = "D"
                       MOVE "rt_dneg(" TO W-LIT
                   ELSE
                       MOVE "rt_neg(" TO W-LIT
                   END-IF
               ELSE
                   MOVE "(" TO W-LIT
               END-IF
               PERFORM B-W
               MOVE OA-TXT TO X-TXT
               MOVE OA-L TO X-LEN
               PERFORM B-X
               MOVE ")" TO W-LIT
               PERFORM B-W
               PERFORM B-TOX
               MOVE X-TXT TO OA-TXT
               MOVE X-LEN TO OA-L
           ELSE
               IF ES-N < 2
                   MOVE "operator without an operand" TO ER-MSG
                   PERFORM FATAL
               END-IF
               SUBTRACT 1 FROM ES-N
               IF ES-L(ES-N) = 0
                   MOVE "alphanumeric operand in arithmetic" TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE ES-T(ES-N) TO OA-TXT
               MOVE ES-L(ES-N) TO OA-L
               MOVE ES-DIV(ES-N) TO OA-DIV
               MOVE ES-SCL(ES-N) TO OA-SCL
               MOVE ES-N TO W-K
               ADD 1 TO W-K
               MOVE ES-T(W-K) TO OB-TXT
               MOVE ES-L(W-K) TO OB-L
               MOVE ES-DIV(W-K) TO OB-DIV
               MOVE ES-SCL(W-K) TO OB-SCL
               EVALUATE EX-OP
                   WHEN "+"
                       MOVE "rt_add(" TO W-LIT
                   WHEN "-"
                       MOVE "rt_sub(" TO W-LIT
                   WHEN "*"
                       MOVE "rt_mul(" TO W-LIT
                   WHEN "/"
                       MOVE "rt_div(" TO W-LIT
                   WHEN OTHER
                       MOVE "rt_pow(" TO W-LIT
               END-EVALUATE
               PERFORM COMBINE
           END-IF
           IF OA-L > 1500
               MOVE "expression too long" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE OA-TXT TO ES-T(ES-N)
           MOVE OA-L TO ES-L(ES-N)
           MOVE OA-DIV TO ES-DIV(ES-N)
           MOVE OA-SCL TO ES-SCL(ES-N).
      *----------------------------------------------------------------
      * Numeric values as C text. A value with no decimal places and
      * no quotient feeding more arithmetic stays an rtn (128 bits),
      * so integer programs get the C they always did. Anything else
      * becomes an rtd: a 38-digit integer with its scale, worked on
      * by the rt_d* functions in ouro.h.
      *----------------------------------------------------------------
      * OA := OA op OB, op in W-LIT as the integer function: rt_add(
      * rt_sub( rt_mul( rt_div( rt_pow(
       COMBINE.
           MOVE W-LIT TO CB-OP
           IF OA-DIV = "N" AND OB-DIV = "N" AND OA-SCL = 0
              AND OB-SCL = 0 AND CB-OP NOT = "rt_pow("
               MOVE 7 TO B-IX
               PERFORM B-CLR
               MOVE CB-OP TO W-LIT
               PERFORM B-W
               MOVE OA-TXT TO X-TXT
               MOVE OA-L TO X-LEN
               PERFORM B-X
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE OB-TXT TO X-TXT
               MOVE OB-L TO X-LEN
               PERFORM B-X
               MOVE ")" TO W-LIT
               PERFORM B-W
               PERFORM B-TOX
               MOVE X-TXT TO OA-TXT
               MOVE X-LEN TO OA-L
               IF CB-OP = "rt_div("
                   MOVE "Y" TO OA-DIV
               ELSE
                   MOVE "N" TO OA-DIV
               END-IF
           ELSE
               PERFORM OA-TO-DEC
               PERFORM OB-TO-DEC
               MOVE 7 TO B-IX
               PERFORM B-CLR
               MOVE "rt_d" TO W-LIT
               PERFORM B-W
               MOVE CB-OP(4:5) TO W-LIT
               PERFORM B-W
               MOVE OA-TXT TO X-TXT
               MOVE OA-L TO X-LEN
               PERFORM B-X
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE OB-TXT TO X-TXT
               MOVE OB-L TO X-LEN
               PERFORM B-X
               MOVE ")" TO W-LIT
               PERFORM B-W
               PERFORM B-TOX
               MOVE X-TXT TO OA-TXT
               MOVE X-LEN TO OA-L
           END-IF.
      *
       OA-TO-DEC.
           MOVE OA-TXT TO TD-TXT
           MOVE OA-L TO TD-L
           MOVE OA-DIV TO TD-DIV
           MOVE OA-SCL TO TD-SCL
           PERFORM TO-DEC
           MOVE DX-TXT TO OA-TXT
           MOVE DX-L TO OA-L
           MOVE "D" TO OA-DIV
           MOVE 0 TO OA-SCL.
      *
       OB-TO-DEC.
           MOVE OB-TXT TO TD-TXT
           MOVE OB-L TO TD-L
           MOVE OB-DIV TO TD-DIV
           MOVE OB-SCL TO TD-SCL
           PERFORM TO-DEC
           MOVE DX-TXT TO OB-TXT
           MOVE DX-L TO OB-L
           MOVE "D" TO OB-DIV
           MOVE 0 TO OB-SCL.
      * DX-TXT(1:DX-L) := the value TD as an rtd
       TO-DEC.
           MOVE 7 TO B-IX
           PERFORM B-CLR
           EVALUATE TD-DIV
               WHEN "D"
                   MOVE TD-TXT TO X-TXT
                   MOVE TD-L TO X-LEN
                   PERFORM B-X
               WHEN "Y"
                   IF TD-TXT(1:7) NOT = "rt_div(" OR TD-L < 8
                       MOVE "internal error: a quotient that is not"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE "rt_dq" TO W-LIT
                   PERFORM B-W
                   COMPUTE X-LEN = TD-L - 6
                   MOVE TD-TXT(7:X-LEN) TO X-TXT
                   PERFORM B-X
               WHEN OTHER
                   MOVE "rt_dk(" TO W-LIT
                   PERFORM B-W
                   MOVE TD-TXT TO X-TXT
                   MOVE TD-L TO X-LEN
                   PERFORM B-X
                   MOVE ",~" TO W-LIT
                   PERFORM B-W
                   MOVE TD-SCL TO W-NUM
                   PERFORM B-N
                   MOVE ")" TO W-LIT
                   PERFORM B-W
           END-EVALUATE
           PERFORM B-TOX
           MOVE X-TXT TO DX-TXT
           MOVE X-LEN TO DX-L.
      * ST-TXT(1:ST-L) := C that stores the value TD into the numeric
      * item R-GRP, ROUNDED when W-RND is Y
       MK-STORE.
           IF TD-DIV = "D" OR (TD-DIV = "N" AND TD-SCL NOT = R-SCL)
              OR (TD-DIV = "Y" AND (R-SCL NOT = 0 OR W-RND = "Y"))
               PERFORM TO-DEC
               MOVE 7 TO B-IX
               PERFORM B-CLR
               MOVE "rt_dsz(" TO W-LIT
               PERFORM B-W
               PERFORM B-RALS
               PERFORM B-MVFLAG
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE R-SCL TO W-NUM
               PERFORM B-N
               IF W-RND = "Y"
                   MOVE ",~1,~" TO W-LIT
               ELSE
                   MOVE ",~0,~" TO W-LIT
               END-IF
               PERFORM B-W
               MOVE DX-TXT TO X-TXT
               MOVE DX-L TO X-LEN
               PERFORM B-X
           ELSE
               MOVE 7 TO B-IX
               PERFORM B-CLR
               MOVE "rt_sz(" TO W-LIT
               PERFORM B-W
               PERFORM B-RALS
               PERFORM B-MVFLAG
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE TD-TXT TO X-TXT
               MOVE TD-L TO X-LEN
               PERFORM B-X
           END-IF
           MOVE ")" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           MOVE X-TXT TO ST-TXT
           MOVE X-LEN TO ST-L.
      *================================================================
      * Conditions. C-TXT(1:C-L) := C text of the condition at CT.
      *================================================================
       PARSE-COND.
           MOVE 0 TO CS-N
           MOVE 0 TO CO-N
           MOVE 0 TO CD-PAR
           MOVE "O" TO CD-WANT
           MOVE "N" TO CD-DONE
           PERFORM UNTIL CD-DONE = "Y"
               IF CD-WANT = "O"
                   PERFORM COND-OPERAND
               ELSE
                   PERFORM COND-OPERATOR
               END-IF
           END-PERFORM
           PERFORM UNTIL CO-N = 0
               IF CO-OP(CO-N) = "("
                   MOVE "missing ) in condition" TO ER-MSG
                   PERFORM FATAL
               END-IF
               PERFORM COND-REDUCE
           END-PERFORM
           IF CS-N NOT = 1
               MOVE "malformed condition" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE CS-T(1) TO C-TXT
           MOVE CS-L(1) TO C-L.
      *
       COND-OPERAND.
           EVALUATE TRUE
               WHEN CT-TYP = "W" AND CT-TXT = "NOT"
                   MOVE "N" TO CD-OP
                   PERFORM COND-PUSH-OP
                   PERFORM ADVANCE
               WHEN CT-TYP = "P" AND CT-TXT = "("
                   PERFORM IS-COND-PAREN
                   IF W-YES = "Y"
                       MOVE "(" TO CD-OP
                       PERFORM COND-PUSH-OP
                       ADD 1 TO CD-PAR
                       PERFORM ADVANCE
                   ELSE
                       PERFORM SIMPLE-COND
                       PERFORM COND-PUSH-B5
                   END-IF
               WHEN OTHER
                   PERFORM SIMPLE-COND
                   PERFORM COND-PUSH-B5
           END-EVALUATE.
      *
       COND-OPERATOR.
           EVALUATE TRUE
               WHEN CT-TYP = "W" AND CT-TXT = "AND"
                   MOVE 2 TO CD-TPR
                   PERFORM COND-REDUCE-PREC
                   MOVE "A" TO CD-OP
                   PERFORM COND-PUSH-OP
                   MOVE "O" TO CD-WANT
                   PERFORM ADVANCE
               WHEN CT-TYP = "W" AND CT-TXT = "OR"
                   MOVE 1 TO CD-TPR
                   PERFORM COND-REDUCE-PREC
                   MOVE "O" TO CD-OP
                   PERFORM COND-PUSH-OP
                   MOVE "O" TO CD-WANT
                   PERFORM ADVANCE
               WHEN CT-TYP = "P" AND CT-TXT = ")" AND CD-PAR > 0
                   PERFORM UNTIL CO-OP(CO-N) = "("
                       PERFORM COND-REDUCE
                   END-PERFORM
                   SUBTRACT 1 FROM CO-N
                   SUBTRACT 1 FROM CD-PAR
                   PERFORM ADVANCE
               WHEN OTHER
                   MOVE "Y" TO CD-DONE
           END-EVALUATE.
      * reduce while the operator on top binds at least CD-TPR
       COND-REDUCE-PREC.
           MOVE "N" TO W-STOP
           PERFORM UNTIL W-STOP = "Y"
               IF CO-N = 0
                   MOVE "Y" TO W-STOP
               ELSE
                   MOVE CO-OP(CO-N) TO CD-OP
                   EVALUATE CD-OP
                       WHEN "N"
                           MOVE 3 TO CD-PR
                       WHEN "A"
                           MOVE 2 TO CD-PR
                       WHEN "O"
                           MOVE 1 TO CD-PR
                       WHEN OTHER
                           MOVE 0 TO CD-PR
                   END-EVALUATE
                   IF CD-PR >= CD-TPR AND CD-PR > 0
                       PERFORM COND-REDUCE
                   ELSE
                       MOVE "Y" TO W-STOP
                   END-IF
               END-IF
           END-PERFORM.
      *
       COND-PUSH-OP.
           IF CO-N >= 20
               MOVE "condition too complex" TO ER-MSG
               PERFORM FATAL
           END-IF
           ADD 1 TO CO-N
           MOVE CD-OP TO CO-OP(CO-N).
      * push builder 5 as a condition operand
       COND-PUSH-B5.
           IF CS-N >= 20
               MOVE "condition too complex" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE 5 TO B-IX
           ADD 1 TO CS-N
           MOVE BLD-L(5) TO CS-L(CS-N)
           MOVE BLD-L(5) TO W-Q
           MOVE BLD-T(5)(1:W-Q) TO CS-T(CS-N)
           MOVE "P" TO CD-WANT.
      *
       COND-REDUCE.
           MOVE CO-OP(CO-N) TO CD-OP
           SUBTRACT 1 FROM CO-N
           MOVE 5 TO B-IX
           PERFORM B-CLR
           IF CS-N = 0
               MOVE "malformed condition" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF CD-OP = "N"
               MOVE "!" TO W-LIT
               PERFORM B-W
               MOVE CS-T(CS-N) TO X-TXT
               MOVE CS-L(CS-N) TO X-LEN
               PERFORM B-X
           ELSE
               IF CS-N < 2
                   MOVE "malformed condition" TO ER-MSG
                   PERFORM FATAL
               END-IF
               SUBTRACT 1 FROM CS-N
               MOVE "(" TO W-LIT
               PERFORM B-W
               MOVE CS-T(CS-N) TO X-TXT
               MOVE CS-L(CS-N) TO X-LEN
               PERFORM B-X
               IF CD-OP = "A"
                   MOVE "~&&~" TO W-LIT
               ELSE
                   MOVE "~||~" TO W-LIT
               END-IF
               PERFORM B-W
               MOVE CS-N TO W-K
               ADD 1 TO W-K
               MOVE CS-T(W-K) TO X-TXT
               MOVE CS-L(W-K) TO X-LEN
               PERFORM B-X
               MOVE ")" TO W-LIT
               PERFORM B-W
           END-IF
           MOVE BLD-L(5) TO CS-L(CS-N)
           MOVE BLD-L(5) TO W-Q
           MOVE BLD-T(5)(1:W-Q) TO CS-T(CS-N).
      * W-YES := "Y" when the ( at CT groups a condition rather
      * than an arithmetic expression
       IS-COND-PAREN.
           MOVE "N" TO W-YES
           MOVE 0 TO W-DEPTH
           MOVE 0 TO W-INN
           MOVE 0 TO W-FOUND
           MOVE P-TI TO W-K
           MOVE "N" TO W-STOP
           PERFORM UNTIL W-STOP = "Y"
               MOVE W-K TO L-IX
               PERFORM LOAD-ONE
               EVALUATE TRUE
                   WHEN L-TYP = "E"
                       MOVE "Y" TO W-STOP
                   WHEN L-TYP = "P" AND L-TXT = "("
                       ADD 1 TO W-DEPTH
                       IF W-DEPTH > 1
                           ADD 1 TO W-INN
                       END-IF
                   WHEN L-TYP = "P" AND L-TXT = ")"
                       SUBTRACT 1 FROM W-DEPTH
                       IF W-DEPTH = 0
                           MOVE "Y" TO W-STOP
                       ELSE
                           ADD 1 TO W-INN
                       END-IF
                   WHEN OTHER
                       ADD 1 TO W-INN
                       IF W-DEPTH = 1
                           PERFORM IS-COND-WORD
                       END-IF
               END-EVALUATE
               ADD 1 TO W-K
           END-PERFORM
           IF W-YES = "N" AND W-INN = 1
               MOVE P-TI TO L-IX
               ADD 1 TO L-IX
               PERFORM LOAD-ONE
               MOVE CT-GRP TO CT-SAVE
               MOVE L-GRP TO CT-GRP
               PERFORM FIND-DATA-Q
               MOVE CT-SAVE TO CT-GRP
               IF W-FOUND > 0
                   IF D-CLS(W-FOUND) = "C"
                       MOVE "Y" TO W-YES
                   END-IF
               END-IF
           END-IF.
      *
       IS-COND-WORD.
           IF L-TYP = "O" AND (L-TXT = "=" OR L-TXT = "<"
                  OR L-TXT = ">" OR L-TXT = "<=" OR L-TXT = ">=")
               MOVE "Y" TO W-YES
           END-IF
           IF L-TYP = "W" AND (L-TXT = "AND" OR L-TXT = "OR"
                  OR L-TXT = "NOT" OR L-TXT = "IS" OR L-TXT = "EQUAL"
                  OR L-TXT = "GREATER" OR L-TXT = "LESS"
                  OR L-TXT = "NUMERIC" OR L-TXT = "ALPHABETIC"
                  OR L-TXT = "POSITIVE" OR L-TXT = "NEGATIVE")
               MOVE "Y" TO W-YES
           END-IF.
      * a relation, class, sign or condition-name test -> builder 5
       SIMPLE-COND.
           MOVE 0 TO W-FOUND
           IF CT-TYP = "W"
               PERFORM FIND-DATA-Q
           END-IF
           IF W-FOUND > 0 AND D-CLS(W-FOUND) = "C"
               PERFORM COND-88
           ELSE
               PERFORM PARSE-EXPR
               MOVE R-GRP TO CL-GRP
               MOVE "N" TO SCN-NEG
               IF CT-TXT = "IS" AND CT-TYP = "W"
                   PERFORM ADVANCE
               END-IF
               IF CT-TXT = "NOT" AND CT-TYP = "W"
                   MOVE "Y" TO SCN-NEG
                   PERFORM ADVANCE
               END-IF
               EVALUATE TRUE
                   WHEN CT-TYP = "W" AND CT-TXT = "NUMERIC"
                       PERFORM COND-CLASS
                   WHEN CT-TYP = "W" AND CT-TXT = "ALPHABETIC"
                       PERFORM COND-CLASS
                   WHEN CT-TYP = "W" AND (CT-TXT = "POSITIVE"
                         OR CT-TXT = "NEGATIVE" OR CT-TXT = "ZERO")
                       PERFORM COND-SIGN
                   WHEN OTHER
                       PERFORM PARSE-RELOP
                       PERFORM PARSE-EXPR
                       MOVE R-GRP TO CR-GRP
                       PERFORM GEN-RELATION
                       MOVE 5 TO B-IX
                       PERFORM B-CLR
                       MOVE G-TXT TO X-TXT
                       MOVE G-L TO X-LEN
                       PERFORM B-X
               END-EVALUATE
               IF SCN-NEG = "Y"
                   MOVE 5 TO B-IX
                   PERFORM B-TOX
                   PERFORM B-CLR
                   MOVE "!" TO W-LIT
                   PERFORM B-W
                   PERFORM B-X
               END-IF
           END-IF.
      * REL-OP := the relational operator at CT
       PARSE-RELOP.
           EVALUATE TRUE
               WHEN CT-TYP = "O" AND CT-TXT = "="
                   MOVE "==" TO REL-OP
                   PERFORM ADVANCE
               WHEN CT-TYP = "O" AND (CT-TXT = "<" OR CT-TXT = ">"
                      OR CT-TXT = "<=" OR CT-TXT = ">=")
                   MOVE CT-TXT TO REL-OP
                   PERFORM ADVANCE
               WHEN CT-TYP = "W" AND CT-TXT = "EQUAL"
                   MOVE "==" TO REL-OP
                   PERFORM ADVANCE
                   IF CT-TXT = "TO"
                       PERFORM ADVANCE
                   END-IF
               WHEN CT-TYP = "W" AND (CT-TXT = "GREATER"
                      OR CT-TXT = "LESS")
                   IF CT-TXT = "GREATER"
                       MOVE ">" TO REL-OP
                   ELSE
                       MOVE "<" TO REL-OP
                   END-IF
                   PERFORM ADVANCE
                   IF CT-TXT = "THAN"
                       PERFORM ADVANCE
                   END-IF
                   IF CT-TXT = "OR" AND NT-TXT = "EQUAL"
                       PERFORM ADVANCE
                       PERFORM ADVANCE
                       IF CT-TXT = "TO"
                           PERFORM ADVANCE
                       END-IF
                       IF REL-OP = ">"
                           MOVE ">=" TO REL-OP
                       ELSE
                           MOVE "<=" TO REL-OP
                       END-IF
                   END-IF
               WHEN OTHER
                   MOVE "expected a relational operator" TO ER-MSG
                   PERFORM FATAL
           END-EVALUATE.
      *
       COND-CLASS.
           IF CL-KND NOT = "D"
               MOVE "class test needs a data item" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE 5 TO B-IX
           PERFORM B-CLR
           IF CT-TXT = "NUMERIC"
               MOVE "rt_isnum(" TO W-LIT
           ELSE
               MOVE "rt_isalpha(" TO W-LIT
           END-IF
           PERFORM B-W
           MOVE CL-ADR TO X-TXT
           MOVE CL-AL TO X-LEN
           PERFORM B-X
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE CL-LNX TO X-TXT
           MOVE CL-NL TO X-LEN
           PERFORM B-X
           IF CT-TXT = "NUMERIC"
               MOVE ",~" TO W-LIT
               PERFORM B-W
               IF CL-CLS = "N"
                   MOVE CL-SGN TO W-LIT
               ELSE
                   MOVE "0" TO W-LIT
               END-IF
               PERFORM B-W
           END-IF
           MOVE ")" TO W-LIT
           PERFORM B-W
           PERFORM ADVANCE.
      *
       COND-SIGN.
           IF CL-VL = 0
               MOVE "sign test needs a numeric operand" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF CL-DIV NOT = "N"
               MOVE CL-VAL TO TD-TXT
               MOVE CL-VL TO TD-L
               MOVE CL-DIV TO TD-DIV
               MOVE CL-SCL TO TD-SCL
               PERFORM TO-DEC
               MOVE 5 TO B-IX
               PERFORM B-CLR
               MOVE "(rt_dcmp(" TO W-LIT
               PERFORM B-W
               MOVE DX-TXT TO X-TXT
               MOVE DX-L TO X-LEN
               PERFORM B-X
               MOVE ",~rt_dk(0,~0))" TO W-LIT
               PERFORM B-W
           ELSE
               MOVE 5 TO B-IX
               PERFORM B-CLR
               MOVE "(" TO W-LIT
               PERFORM B-W
               MOVE CL-VAL TO X-TXT
               MOVE CL-VL TO X-LEN
               PERFORM B-X
           END-IF
           EVALUATE CT-TXT
               WHEN "POSITIVE"
                   MOVE "~>~0)" TO W-LIT
               WHEN "NEGATIVE"
                   MOVE "~<~0)" TO W-LIT
               WHEN OTHER
                   MOVE "~==~0)" TO W-LIT
           END-EVALUATE
           PERFORM B-W
           PERFORM ADVANCE.
      * a condition name: its item equals any of its values
       COND-88.
           PERFORM PARSE-OPND
           MOVE R-GRP TO CL-GRP
           MOVE CL-PCL TO CL-CLS
           MOVE R-ITM TO W-DI
           MOVE D-VN(W-DI) TO W-VN
           MOVE P-TI TO W-SVTI
           MOVE D-VT(W-DI) TO P-TI
           PERFORM LOAD-TOKS
           MOVE 5 TO B-IX
           PERFORM B-CLR
           MOVE "(" TO W-LIT
           PERFORM B-W
           PERFORM VARYING W-VI FROM 1 BY 1 UNTIL W-VI > W-VN
               PERFORM PARSE-OPND
               MOVE R-GRP TO CR-GRP
               MOVE "==" TO REL-OP
               PERFORM GEN-RELATION
               MOVE 5 TO B-IX
               IF W-VI > 1
                   MOVE "~||~" TO W-LIT
                   PERFORM B-W
               END-IF
               MOVE G-TXT TO X-TXT
               MOVE G-L TO X-LEN
               PERFORM B-X
           END-PERFORM
           MOVE ")" TO W-LIT
           PERFORM B-W
           MOVE W-SVTI TO P-TI
           PERFORM LOAD-TOKS.
      * G-TXT := C text comparing CL-GRP with CR-GRP by REL-OP
       GEN-RELATION.
           IF CL-KND = "F" AND CR-KND = "F"
               MOVE "comparing two figurative constants" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF CL-KND = "F"
               MOVE CL-GRP TO TM-GRP
               MOVE CR-GRP TO CL-GRP
               MOVE TM-GRP TO CR-GRP
               EVALUATE REL-OP
                   WHEN "<"
                       MOVE ">" TO REL-OP
                   WHEN ">"
                       MOVE "<" TO REL-OP
                   WHEN "<="
                       MOVE ">=" TO REL-OP
                   WHEN ">="
                       MOVE "<=" TO REL-OP
                   WHEN OTHER
                       CONTINUE
               END-EVALUATE
           END-IF
           MOVE "N" TO W-DEC
           IF CL-VL > 0 AND CR-VL > 0
               IF CL-DIV NOT = "N" OR CR-DIV NOT = "N"
                   MOVE "Y" TO W-DEC
               END-IF
               IF CR-KND NOT = "F" AND CR-SCL NOT = CL-SCL
                   MOVE "Y" TO W-DEC
               END-IF
           END-IF
           IF W-DEC = "Y"
               PERFORM REL-DEC
           END-IF
           MOVE 4 TO B-IX
           PERFORM B-CLR
           EVALUATE TRUE
               WHEN W-DEC = "Y"
                   MOVE "(rt_dcmp(" TO W-LIT
                   PERFORM B-W
                   MOVE DA-TXT TO X-TXT
                   MOVE DA-L TO X-LEN
                   PERFORM B-X
                   MOVE ",~" TO W-LIT
                   PERFORM B-W
                   MOVE DX-TXT TO X-TXT
                   MOVE DX-L TO X-LEN
                   PERFORM B-X
                   MOVE ")" TO W-LIT
                   PERFORM B-W
                   PERFORM G-OP
                   MOVE "0)" TO W-LIT
                   PERFORM B-W
               WHEN CR-KND = "F" AND CR-FIG = "48" AND CL-VL > 0
                   MOVE "(" TO W-LIT
                   PERFORM B-W
                   PERFORM G-LVAL
                   PERFORM G-OP
                   MOVE "0)" TO W-LIT
                   PERFORM B-W
               WHEN CR-KND = "F" AND CL-AL = 0
                   MOVE "cannot compare that with a figurative"
                       TO ER-MSG
                   PERFORM FATAL
               WHEN CR-KND = "F" AND CR-FIG = "ALL"
                   MOVE "(rt_cmpall(" TO W-LIT
                   PERFORM B-W
                   PERFORM G-LADR
                   MOVE ",~" TO W-LIT
                   PERFORM B-W
                   PERFORM G-RADR
                   MOVE ")" TO W-LIT
                   PERFORM B-W
                   PERFORM G-OP
                   MOVE "0)" TO W-LIT
                   PERFORM B-W
               WHEN CR-KND = "F"
                   MOVE "(rt_cmpf(" TO W-LIT
                   PERFORM B-W
                   PERFORM G-LADR
                   MOVE ",~" TO W-LIT
                   PERFORM B-W
                   MOVE CR-FIG TO W-LIT
                   PERFORM B-W
                   MOVE ")" TO W-LIT
                   PERFORM B-W
                   PERFORM G-OP
                   MOVE "0)" TO W-LIT
                   PERFORM B-W
               WHEN CL-VL > 0 AND CR-VL > 0
                   MOVE "(" TO W-LIT
                   PERFORM B-W
                   PERFORM G-LVAL
                   PERFORM G-OP
                   MOVE CR-VAL TO X-TXT
                   MOVE CR-VL TO X-LEN
                   PERFORM B-X
                   MOVE ")" TO W-LIT
                   PERFORM B-W
               WHEN CL-AL > 0 AND CR-AL > 0
                   IF (CL-VL > 0 AND CL-SCL NOT = 0)
                      OR (CR-VL > 0 AND CR-SCL NOT = 0)
                       MOVE "a decimal compared as alphanumeric"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   IF (CL-KND = "D" AND CL-CLS = "N"
                       AND CL-USE NOT = "D")
                     OR (CR-KND = "D" AND CR-CLS = "N"
                         AND CR-USE NOT = "D")
                       MOVE "packed or binary compared as alphanumeric"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   IF (CL-KND = "D" AND CL-CLS = "N" AND CL-SGN = "1")
                     OR (CR-KND = "D" AND CR-CLS = "N"
                         AND CR-SGN = "1")
                       MOVE "signed item compared as alphanumeric"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE "(rt_cmpa(" TO W-LIT
                   PERFORM B-W
                   PERFORM G-LADR
                   MOVE ",~" TO W-LIT
                   PERFORM B-W
                   PERFORM G-RADR
                   MOVE ")" TO W-LIT
                   PERFORM B-W
                   PERFORM G-OP
                   MOVE "0)" TO W-LIT
                   PERFORM B-W
               WHEN OTHER
                   MOVE "these operands cannot be compared" TO ER-MSG
                   PERFORM FATAL
           END-EVALUATE
           PERFORM B-TOX
           MOVE X-TXT TO G-TXT
           MOVE X-LEN TO G-L.
      * DA := CL as an rtd, DX := CR as an rtd
       REL-DEC.
           MOVE CL-VAL TO TD-TXT
           MOVE CL-VL TO TD-L
           MOVE CL-DIV TO TD-DIV
           MOVE CL-SCL TO TD-SCL
           PERFORM TO-DEC
           MOVE DX-TXT TO DA-TXT
           MOVE DX-L TO DA-L
           MOVE CR-VAL TO TD-TXT
           MOVE CR-VL TO TD-L
           MOVE CR-DIV TO TD-DIV
           MOVE CR-SCL TO TD-SCL
           PERFORM TO-DEC.
      *
       G-LVAL.
           MOVE CL-VAL TO X-TXT
           MOVE CL-VL TO X-LEN
           PERFORM B-X.
      *
       G-OP.
           MOVE "~" TO W-LIT
           PERFORM B-W
           MOVE REL-OP TO W-LIT
           PERFORM B-W
           MOVE "~" TO W-LIT
           PERFORM B-W.
      * address, length of CL
       G-LADR.
           MOVE CL-ADR TO X-TXT
           MOVE CL-AL TO X-LEN
           PERFORM B-X
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE CL-LNX TO X-TXT
           MOVE CL-NL TO X-LEN
           PERFORM B-X.
      * address, length of CR
       G-RADR.
           MOVE CR-ADR TO X-TXT
           MOVE CR-AL TO X-LEN
           PERFORM B-X
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE CR-LNX TO X-TXT
           MOVE CR-NL TO X-LEN
           PERFORM B-X.
      *================================================================
      * C prologue, storage and initial values
      *================================================================
       GEN-PROLOGUE.
           MOVE "/*~Generated~by~ourobol.~Do~not~edit.~*/" TO W-LIT
           PERFORM O-LINE0
           MOVE "#include~""ouro.h""" TO W-LIT
           PERFORM O-LINE0
           MOVE 0 TO OUT-L
           MOVE "static~unsigned~char~ws[" TO W-LIT
           PERFORM O-W
           MOVE WS-SIZE TO W-NUM
           PERFORM O-N
           MOVE "];" TO W-LIT
           PERFORM O-W
           PERFORM O-NL
           MOVE 0 TO OUT-L
           MOVE "static~struct~rt_file~rt_f[" TO W-LIT
           PERFORM O-W
           COMPUTE W-NUM = F-N + 1
           PERFORM O-N
           MOVE "]~=~{" TO W-LIT
           PERFORM O-W
           PERFORM O-NL
           MOVE "~~~~{~"""",~0~}," TO W-LIT
           PERFORM O-LINE0
           PERFORM VARYING W-FK FROM 1 BY 1 UNTIL W-FK > F-N
               MOVE F-ASG(W-FK) TO L-IX
               PERFORM LOAD-ONE
               MOVE 0 TO OUT-L
               MOVE "~~~~{~""" TO W-LIT
               PERFORM O-W
               MOVE 6 TO B-IX
               PERFORM B-CLR
               MOVE L-TXT TO X-TXT
               MOVE L-LEN TO X-LEN
               PERFORM B-ESC
               PERFORM B-TOX
               PERFORM O-X
               MOVE """,~0~}," TO W-LIT
               PERFORM O-W
               PERFORM O-NL
           END-PERFORM
           MOVE "};" TO W-LIT
           PERFORM O-LINE0
           MOVE "int~main(void)" TO W-LIT
           PERFORM O-LINE0
           MOVE "{" TO W-LIT
           PERFORM O-LINE0.
      * every elementary item gets SPACES or ZERO, or its VALUE
       GEN-INIT.
           PERFORM VARYING W-IK FROM 1 BY 1 UNTIL W-IK > D-N
               MOVE "Y" TO W-INIT
               IF D-CLS(W-IK) = "C"
                   MOVE "N" TO W-INIT
               END-IF
               IF D-CLS(W-IK) = "G" AND D-VT(W-IK) = 0
                   MOVE "N" TO W-INIT
               END-IF
               MOVE W-IK TO W-K
               PERFORM UNTIL W-K = 0
                   IF D-RED(W-K) > 0
                       MOVE "N" TO W-INIT
                   END-IF
                   IF W-K NOT = W-IK AND D-VT(W-K) > 0
                       MOVE "N" TO W-INIT
                   END-IF
                   MOVE D-PAR(W-K) TO W-K
               END-PERFORM
               IF W-INIT = "Y"
                   PERFORM INIT-ITEM
               END-IF
           END-PERFORM.
      *
       INIT-ITEM.
           IF D-VT(W-IK) > 0
               MOVE D-VT(W-IK) TO P-TI
               PERFORM LOAD-TOKS
               PERFORM PARSE-OPND
               MOVE R-GRP TO S1-GRP
           ELSE
               MOVE SPACES TO S1-GRP
               MOVE "F" TO S1-KND
               MOVE "F" TO S1-CLS
               MOVE "D" TO S1-USE
               MOVE 0 TO S1-AL
               MOVE 0 TO S1-NL
               MOVE 0 TO S1-VL
               MOVE 0 TO S1-LTL
               MOVE 0 TO S1-ITM
               MOVE 0 TO S1-SCL
               MOVE "N" TO S1-DIV
               IF D-CLS(W-IK) = "N"
                   MOVE "48" TO S1-FIG
               ELSE
                   MOVE "32" TO S1-FIG
               END-IF
           END-IF
           MOVE 0 TO DM-N
           MOVE W-IK TO W-K
           PERFORM UNTIL W-K = 0
               IF D-OCC(W-K) > 0
                   ADD 1 TO DM-N
                   MOVE W-K TO DM-IX(DM-N)
               END-IF
               MOVE D-PAR(W-K) TO W-K
           END-PERFORM
           PERFORM O-START
           MOVE DM-N TO W-J
           PERFORM UNTIL W-J = 0
               MOVE "for~(int~i" TO W-LIT
               PERFORM O-W
               MOVE W-J TO W-NUM
               PERFORM O-N
               MOVE "~=~0;~i" TO W-LIT
               PERFORM O-W
               PERFORM O-N
               MOVE "~<~" TO W-LIT
               PERFORM O-W
               MOVE DM-IX(W-J) TO W-K
               MOVE D-OCC(W-K) TO W-NUM
               PERFORM O-N
               MOVE ";~i" TO W-LIT
               PERFORM O-W
               MOVE W-J TO W-NUM
               PERFORM O-N
               MOVE "++)~" TO W-LIT
               PERFORM O-W
               SUBTRACT 1 FROM W-J
           END-PERFORM
           IF DM-N > 0
               PERFORM O-NL
           ELSE
               MOVE 0 TO OUT-L
           END-IF
           MOVE SPACES TO R-GRP
           MOVE "D" TO R-KND
           MOVE D-CLS(W-IK) TO R-CLS
           MOVE D-CLS(W-IK) TO R-PCL
           MOVE W-IK TO R-ITM
           MOVE W-IK TO W-FX
           PERFORM FMT-OF
           MOVE W-FMT TO R-SGN
           MOVE D-USE(W-IK) TO R-USE
           MOVE "N" TO R-RM
           MOVE 0 TO R-LTL
           MOVE 0 TO R-VL
           MOVE "N" TO R-DIV
           MOVE D-SCL(W-IK) TO R-SCL
           MOVE 1 TO B-IX
           PERFORM B-CLR
           MOVE "(ws~+~" TO W-LIT
           PERFORM B-W
           MOVE D-OFF(W-IK) TO W-NUM
           PERFORM B-N
           MOVE DM-N TO W-J
           PERFORM UNTIL W-J = 0
               MOVE "~+~i" TO W-LIT
               PERFORM B-W
               MOVE W-J TO W-NUM
               PERFORM B-N
               MOVE "~*~" TO W-LIT
               PERFORM B-W
               MOVE DM-IX(W-J) TO W-K
               MOVE D-LEN(W-K) TO W-NUM
               PERFORM B-N
               SUBTRACT 1 FROM W-J
           END-PERFORM
           MOVE ")" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           MOVE X-TXT TO R-ADR
           MOVE X-LEN TO R-AL
           MOVE D-LEN(W-IK) TO W-NUM
           PERFORM NUM-TO-TXT
           MOVE N-TXT TO R-LNX
           MOVE N-L TO R-NL
           IF DM-N > 0
               ADD 1 TO SC-N
               PERFORM GEN-MOVE
               SUBTRACT 1 FROM SC-N
           ELSE
               PERFORM GEN-MOVE
           END-IF.
      *================================================================
      * MOVE S1-GRP TO R-GRP: one line of C
      *================================================================
       GEN-MOVE.
           PERFORM O-START
           EVALUATE TRUE
               WHEN R-KND = "S"
                   IF S1-VL = 0
                       MOVE "RETURN-CODE takes a number" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE "rt_rc~=~" TO W-LIT
                   PERFORM O-W
                   IF S1-SCL NOT = 0
                       MOVE "rt_dint(rt_dk(" TO W-LIT
                       PERFORM O-W
                       PERFORM O-S1VAL
                       MOVE ",~" TO W-LIT
                       PERFORM O-W
                       MOVE S1-SCL TO W-NUM
                       PERFORM O-N
                       MOVE "))" TO W-LIT
                       PERFORM O-W
                   ELSE
                       PERFORM O-S1VAL
                   END-IF
                   MOVE ";" TO W-LIT
                   PERFORM O-W
               WHEN R-KND NOT = "D" OR R-CLS = "C"
                   MOVE "cannot store into that" TO ER-MSG
                   PERFORM FATAL
               WHEN R-CLS = "N" AND R-RM = "N"
                   PERFORM GEN-MOVE-NUM
               WHEN OTHER
                   PERFORM GEN-MOVE-ALN
           END-EVALUATE
           PERFORM O-NL.
      *
       GEN-MOVE-NUM.
           EVALUATE TRUE
               WHEN S1-KND = "F" AND S1-FIG = "48"
                   MOVE "rt_sz(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RALS
                   MOVE ",~0LL);" TO W-LIT
                   PERFORM O-W
               WHEN S1-KND = "F"
                   MOVE "figurative MOVE to a numeric item" TO ER-MSG
                   PERFORM FATAL
               WHEN S1-VL > 0 AND S1-SCL NOT = R-SCL
                   MOVE "rt_dsz(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RALS
                   PERFORM O-MVFLAG
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   MOVE R-SCL TO W-NUM
                   PERFORM O-N
                   MOVE ",~0,~rt_dk(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1VAL
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   MOVE S1-SCL TO W-NUM
                   PERFORM O-N
                   MOVE "));" TO W-LIT
                   PERFORM O-W
               WHEN S1-VL > 0
                   MOVE "rt_sz(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RALS
                   PERFORM O-MVFLAG
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1VAL
                   MOVE ");" TO W-LIT
                   PERFORM O-W
      * a data item's text is read as GnuCOBOL reads it at run time;
      * a literal's is copied, right-aligned, as cobc does
               WHEN S1-AL > 0 AND (R-SCL NOT = 0 OR S1-KND = "D")
                   MOVE "rt_mvanv(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RALS
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   MOVE R-SCL TO W-NUM
                   PERFORM O-N
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1ADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1LEN
                   MOVE ");" TO W-LIT
                   PERFORM O-W
               WHEN S1-AL > 0
                   MOVE "rt_mvan(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RALS
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1ADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1LEN
                   MOVE ");" TO W-LIT
                   PERFORM O-W
               WHEN OTHER
                   MOVE "cannot MOVE that" TO ER-MSG
                   PERFORM FATAL
           END-EVALUATE.
      *
       GEN-MOVE-ALN.
           IF S1-SCL NOT = 0 AND (R-CLS NOT = "G" OR S1-KND NOT = "D")
               MOVE "a number with decimal places moved to alphanumeric"
                   TO ER-MSG
               PERFORM FATAL
           END-IF
           EVALUATE TRUE
               WHEN S1-KND = "F" AND S1-FIG = "ALL"
                   MOVE "rt_fillall(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RLEN
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1ADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1LEN
                   MOVE ");" TO W-LIT
                   PERFORM O-W
               WHEN S1-KND = "F"
                   MOVE "rt_fill(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RLEN
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   MOVE S1-FIG TO W-LIT
                   PERFORM O-W
                   MOVE ");" TO W-LIT
                   PERFORM O-W
               WHEN S1-KND = "D" AND S1-CLS = "N" AND S1-RM = "N"
                    AND S1-USE NOT = "D" AND R-CLS = "G"
                   MOVE "rt_mva(" TO W-LIT
                   PERFORM O-W
                   PERFORM GEN-MOVE-ARGS
               WHEN S1-KND = "D" AND S1-CLS = "N" AND S1-RM = "N"
                    AND S1-USE NOT = "D"
                   MOVE "rt_mvnx(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RLEN
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1ADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-S1LEN
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   MOVE S1-SGN TO W-LIT
                   PERFORM O-W
                   MOVE ");" TO W-LIT
                   PERFORM O-W
               WHEN S1-KND = "D" AND S1-CLS = "N" AND S1-RM = "N"
                   MOVE "rt_mvna(" TO W-LIT
                   PERFORM O-W
                   PERFORM GEN-MOVE-ARGS
               WHEN S1-AL > 0
                   MOVE "rt_mva(" TO W-LIT
                   PERFORM O-W
                   PERFORM GEN-MOVE-ARGS
               WHEN OTHER
                   MOVE "cannot MOVE that to alphanumeric" TO ER-MSG
                   PERFORM FATAL
           END-EVALUATE.
      *
       GEN-MOVE-ARGS.
           PERFORM O-RADR
           MOVE ",~" TO W-LIT
           PERFORM O-W
           PERFORM O-RLEN
           MOVE ",~" TO W-LIT
           PERFORM O-W
           PERFORM O-S1ADR
           MOVE ",~" TO W-LIT
           PERFORM O-W
           PERFORM O-S1LEN
           MOVE ");" TO W-LIT
           PERFORM O-W.
      * store V-TXT(1:V-L) into the numeric item R-GRP
       GEN-STORE.
           MOVE V-TXT TO TD-TXT
           MOVE V-L TO TD-L
           MOVE V-DIV TO TD-DIV
           MOVE V-SCL TO TD-SCL
           EVALUATE TRUE
               WHEN R-KND = "S"
                   IF TD-DIV = "N" AND TD-SCL = 0
                       MOVE TD-TXT TO ST-TXT
                       MOVE TD-L TO ST-L
                   ELSE
                       PERFORM TO-DEC
                       MOVE 7 TO B-IX
                       PERFORM B-CLR
                       MOVE "rt_dint(" TO W-LIT
                       PERFORM B-W
                       MOVE DX-TXT TO X-TXT
                       MOVE DX-L TO X-LEN
                       PERFORM B-X
                       MOVE ")" TO W-LIT
                       PERFORM B-W
                       PERFORM B-TOX
                       MOVE X-TXT TO ST-TXT
                       MOVE X-LEN TO ST-L
                   END-IF
                   PERFORM O-START
                   MOVE "rt_rc~=~" TO W-LIT
                   PERFORM O-W
               WHEN R-KND = "D" AND R-CLS = "N" AND R-RM = "N"
                   PERFORM MK-STORE
                   PERFORM O-START
               WHEN OTHER
                   MOVE "receiving item is not numeric" TO ER-MSG
                   PERFORM FATAL
           END-EVALUATE
           MOVE ST-TXT TO X-TXT
           MOVE ST-L TO X-LEN
           PERFORM O-X
           MOVE ";" TO W-LIT
           PERFORM O-W
           PERFORM O-NL.
      *================================================================
      * PROCEDURE DIVISION
      *================================================================
       GEN-PROC.
           MOVE P-PROC TO P-TI
           PERFORM LOAD-TOKS
           MOVE 0 TO SC-N
           MOVE "N" TO W-PDONE
           PERFORM UNTIL W-PDONE = "Y"
               EVALUATE TRUE
                   WHEN CT-TYP = "E"
                       MOVE "Y" TO W-PDONE
                   WHEN CT-TXT = "END" AND NT-TXT = "PROGRAM"
                       MOVE "Y" TO W-PDONE
                   WHEN CT-COL < 12 AND CT-TYP = "W"
                       PERFORM GEN-PARA-HEAD
                   WHEN CT-TYP = "."
                       PERFORM CLOSE-ALL
                       PERFORM ADVANCE
                   WHEN OTHER
                       PERFORM GEN-STATEMENT
               END-EVALUATE
           END-PERFORM
           PERFORM CLOSE-ALL
           PERFORM END-PARA
           PERFORM END-SECTION
           MOVE "rt_stop();" TO W-LIT
           PERFORM O-LINE
           MOVE "return~0;" TO W-LIT
           PERFORM O-LINE
           MOVE "}" TO W-LIT
           PERFORM O-LINE0.
      *
       GEN-PARA-HEAD.
           IF SC-N > 0
               MOVE "period missing before a paragraph" TO ER-MSG
               PERFORM FATAL
           END-IF
           ADD 1 TO W-PIX
           PERFORM END-PARA
           IF P-SEC(W-PIX) = "Y"
               PERFORM END-SECTION
               MOVE W-PIX TO W-CURS
               PERFORM ADVANCE
           ELSE
               MOVE W-PIX TO W-CURP
           END-IF
           MOVE 0 TO OUT-L
           MOVE "P_" TO W-LIT
           PERFORM O-W
           MOVE W-PIX TO W-NUM
           PERFORM O-N
           MOVE ":~rt_where~=~""" TO W-LIT
           PERFORM O-W
           MOVE CT-TXT TO X-TXT
           MOVE CT-LEN TO X-LEN
           IF P-SEC(W-PIX) = "Y"
               MOVE P-NAME(W-PIX) TO X-TXT
               MOVE 31 TO X-LEN
               PERFORM UNTIL X-TXT(X-LEN:1) NOT = SPACE
                   SUBTRACT 1 FROM X-LEN
               END-PERFORM
           END-IF
           PERFORM O-X
           MOVE """;" TO W-LIT
           PERFORM O-W
           PERFORM O-NL
           PERFORM ADVANCE
           PERFORM EXPECT-PERIOD.
      * the end of paragraph W-CURP returns to its PERFORM, if any
       END-PARA.
           IF W-CURP > 0
               MOVE W-CURP TO W-NUM
               PERFORM END-LABEL
               MOVE 0 TO W-CURP
           END-IF.
      *
       END-SECTION.
           IF W-CURS > 0
               MOVE W-CURS TO W-NUM
               PERFORM END-LABEL
               MOVE 0 TO W-CURS
           END-IF.
      *
       END-LABEL.
           MOVE 0 TO OUT-L
           MOVE "E_" TO W-LIT
           PERFORM O-W
           PERFORM O-N
           MOVE ":~if~(rt_sp~&&~rt_stk[rt_sp~-~1].end~==~" TO W-LIT
           PERFORM O-W
           PERFORM O-N
           MOVE ")~goto~*rt_stk[--rt_sp].ret;" TO W-LIT
           PERFORM O-W
           PERFORM O-NL.
      *
       GEN-STATEMENT.
           IF CT-TYP NOT = "W"
               MOVE "expected a statement" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE CT-TXT TO W-VERB
           IF SC-N > 0
               IF SC-TYP(SC-N) = "V" AND SC-ST(SC-N) = 1
                  AND W-VERB NOT = "WHEN"
                  AND W-VERB NOT = "END-EVALUATE"
                   MOVE ")~{" TO W-LIT
                   SUBTRACT 1 FROM SC-N
                   PERFORM O-LINE
                   ADD 1 TO SC-N
                   MOVE 2 TO SC-ST(SC-N)
               END-IF
           END-IF
           EVALUATE W-VERB
               WHEN "MOVE"
                   PERFORM ST-MOVE
               WHEN "COMPUTE"
                   PERFORM ST-COMPUTE
               WHEN "ADD"
                   PERFORM ST-ADD
               WHEN "SUBTRACT"
                   PERFORM ST-SUBTRACT
               WHEN "MULTIPLY"
                   PERFORM ST-MULTIPLY
               WHEN "DIVIDE"
                   PERFORM ST-DIVIDE
               WHEN "IF"
                   PERFORM ST-IF
               WHEN "ELSE"
                   PERFORM ST-ELSE
               WHEN "END-IF"
                   MOVE "I" TO W-TT
                   PERFORM POP-UNTIL
                   PERFORM ADVANCE
               WHEN "EVALUATE"
                   PERFORM ST-EVALUATE
               WHEN "WHEN"
                   PERFORM ST-WHEN
               WHEN "END-EVALUATE"
                   MOVE "V" TO W-TT
                   PERFORM POP-UNTIL
                   PERFORM ADVANCE
               WHEN "PERFORM"
                   PERFORM ST-PERFORM
               WHEN "END-PERFORM"
                   MOVE "P" TO W-TT
                   PERFORM POP-UNTIL
                   PERFORM ADVANCE
               WHEN "GO"
                   PERFORM ST-GO
               WHEN "DISPLAY"
                   PERFORM ST-DISPLAY
               WHEN "OPEN"
                   PERFORM ST-OPEN
               WHEN "CLOSE"
                   PERFORM ST-CLOSE
               WHEN "READ"
                   PERFORM ST-READ
               WHEN "NOT"
                   IF NT-TXT = "ON" OR NT-TXT = "OVERFLOW"
                       PERFORM ST-NOT-OVERFLOW
                   ELSE
                       PERFORM ST-NOT-AT-END
                   END-IF
               WHEN "STRING"
                   PERFORM ST-STRING
               WHEN "UNSTRING"
                   PERFORM ST-UNSTRING
               WHEN "INSPECT"
                   PERFORM ST-INSPECT
               WHEN "END-STRING"
               WHEN "END-UNSTRING"
                   MOVE "S" TO W-TT
                   PERFORM POP-UNTIL
                   PERFORM ADVANCE
               WHEN "END-READ"
                   MOVE "R" TO W-TT
                   PERFORM POP-UNTIL
                   PERFORM ADVANCE
               WHEN "WRITE"
                   PERFORM ST-WRITE
               WHEN "STOP"
                   PERFORM ADVANCE
                   MOVE "RUN" TO W-NAME
                   PERFORM EXPECT-WORD
                   MOVE "rt_stop();" TO W-LIT
                   PERFORM O-LINE
               WHEN "GOBACK"
                   PERFORM ADVANCE
                   MOVE "rt_stop();" TO W-LIT
                   PERFORM O-LINE
               WHEN "EXIT"
                   PERFORM ST-EXIT
               WHEN "CONTINUE"
                   PERFORM ADVANCE
               WHEN "SET"
                   PERFORM ST-SET
               WHEN "END-ADD"
               WHEN "END-SUBTRACT"
               WHEN "END-MULTIPLY"
               WHEN "END-DIVIDE"
               WHEN "END-COMPUTE"
               WHEN "END-DISPLAY"
               WHEN "END-WRITE"
                   PERFORM ADVANCE
               WHEN OTHER
                   MOVE "unsupported statement" TO ER-MSG
                   PERFORM FATAL
           END-EVALUATE.
      *----------------------------------------------------------------
      * scopes
      *----------------------------------------------------------------
       PUSH-SCOPE.
           IF SC-N >= 60
               MOVE "statements nested too deeply" TO ER-MSG
               PERFORM FATAL
           END-IF
           ADD 1 TO SC-N
           MOVE W-TT TO SC-TYP(SC-N)
           MOVE W-ST TO SC-ST(SC-N)
           MOVE SPACE TO SC-SK(SC-N).
      * close the innermost scope, writing its closing brace
       CLOSE-TOP.
           MOVE SC-TYP(SC-N) TO W-TT
           MOVE SC-ST(SC-N) TO W-ST
           SUBTRACT 1 FROM SC-N
           EVALUATE TRUE
               WHEN W-TT = "V" AND W-ST = 0
                   CONTINUE
               WHEN W-TT = "S" AND W-ST = 0
                   CONTINUE
               WHEN W-TT = "V" AND W-ST = 1
                   MOVE ")~{}" TO W-LIT
                   PERFORM O-LINE
               WHEN W-TT = "P" AND W-ST = 2
                   MOVE "}~while~(0);" TO W-LIT
                   PERFORM O-LINE
               WHEN OTHER
                   MOVE "}" TO W-LIT
                   PERFORM O-LINE
           END-EVALUATE.
      *
       CLOSE-ALL.
           PERFORM UNTIL SC-N = 0
               PERFORM CLOSE-TOP
           END-PERFORM.
      * close scopes up to and including the innermost of type W-TT
      * (I also matches E); IF and READ close implicitly on the way
       POP-UNTIL.
           MOVE W-TT TO W-MODE
           MOVE "N" TO W-STOP
           PERFORM UNTIL W-STOP = "Y"
               IF SC-N = 0
                   MOVE "scope terminator without its statement"
                       TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE SC-TYP(SC-N) TO W-TT
               IF W-TT = W-MODE OR (W-MODE = "I" AND W-TT = "E")
                   MOVE "Y" TO W-STOP
               ELSE
                   IF W-TT NOT = "I" AND W-TT NOT = "E"
                      AND W-TT NOT = "R" AND W-TT NOT = "S"
                       MOVE "scope terminator crosses an open END-"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
               END-IF
               PERFORM CLOSE-TOP
           END-PERFORM.
      *----------------------------------------------------------------
      * MOVE
      *----------------------------------------------------------------
       ST-MOVE.
           PERFORM ADVANCE
           IF CT-TXT = "CORRESPONDING" OR CT-TXT = "CORR"
               MOVE "MOVE CORRESPONDING is not supported" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM PARSE-OPND
           MOVE R-GRP TO S1-GRP
           MOVE "TO" TO W-NAME
           PERFORM EXPECT-WORD
           PERFORM IS-DATA-WORD
           IF W-YES NOT = "Y"
               MOVE "MOVE needs a receiving item" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM UNTIL W-YES NOT = "Y"
               PERFORM PARSE-OPND
               PERFORM GEN-MOVE
               PERFORM IS-DATA-WORD
           END-PERFORM.
      *----------------------------------------------------------------
      * arithmetic statements
      *----------------------------------------------------------------
      * parse receiving items into DL-TABLE
      * (literals are let through: the BY operand of MULTIPLY and
      * the INTO operand of DIVIDE come from the same list, and
      * GEN-STORE refuses a literal that is stored into)
       PARSE-TARGETS.
           MOVE 0 TO DL-N
           PERFORM IS-OPND-START
           IF W-YES NOT = "Y"
               MOVE "expected a receiving item" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM UNTIL W-YES NOT = "Y"
               PERFORM PARSE-OPND
               IF DL-N >= 16
                   MOVE "too many receiving items" TO ER-MSG
                   PERFORM FATAL
               END-IF
               ADD 1 TO DL-N
               MOVE R-GRP TO DL-ENT(DL-N)
               MOVE "N" TO DL-RND(DL-N)
               IF CT-TXT = "ROUNDED"
                   MOVE "Y" TO DL-RND(DL-N)
                   PERFORM ADVANCE
                   IF CT-TXT = "MODE"
                       MOVE "ROUNDED MODE is not supported" TO ER-MSG
                       PERFORM FATAL
                   END-IF
               END-IF
               PERFORM IS-OPND-START
           END-PERFORM.
      *
       CHECK-NO-SIZE-ERROR.
           IF CT-TXT = "ON" OR CT-TXT = "SIZE"
              OR (CT-TXT = "NOT" AND (NT-TXT = "ON"
                  OR NT-TXT = "SIZE"))
               MOVE "ON SIZE ERROR is not supported (ROADMAP)"
                   TO ER-MSG
               PERFORM FATAL
           END-IF.
      * SU-TXT := the numeric operand in R-GRP
       SUM-FIRST.
           PERFORM NEED-NUMERIC
           MOVE R-VAL TO SU-TXT
           MOVE R-VL TO SU-L
           MOVE R-DIV TO SU-DIV
           MOVE R-SCL TO SU-SCL.
      * SU := SU op R, op in W-LIT as for COMBINE
       SUM-NEXT.
           PERFORM NEED-NUMERIC
           PERFORM SU-TO-OA
           MOVE R-VAL TO OB-TXT
           MOVE R-VL TO OB-L
           MOVE R-DIV TO OB-DIV
           MOVE R-SCL TO OB-SCL
           PERFORM COMBINE
           PERFORM OA-TO-SU.
      *
       SU-TO-OA.
           MOVE SU-TXT TO OA-TXT
           MOVE SU-L TO OA-L
           MOVE SU-DIV TO OA-DIV
           MOVE SU-SCL TO OA-SCL.
      *
       OA-TO-SU.
           IF OA-L > 3900
               MOVE "expression too long" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE OA-TXT TO SU-TXT
           MOVE OA-L TO SU-L
           MOVE OA-DIV TO SU-DIV
           MOVE OA-SCL TO SU-SCL.
      *
       NEED-NUMERIC.
           IF R-VL = 0
               MOVE "operand is not numeric" TO ER-MSG
               PERFORM FATAL
           END-IF.
      * { rtn rt_v = SU-TXT; or rtd when SU or a receiving item in
      * DL-TABLE has decimal places, or a receiving item is ROUNDED
      * (W-DEC := Y then)
       OPEN-VALUE-BLOCK.
           MOVE "N" TO W-DEC
           IF SU-DIV = "D" OR SU-SCL NOT = 0
               MOVE "Y" TO W-DEC
           END-IF
           PERFORM VARYING W-K FROM 1 BY 1 UNTIL W-K > DL-N
               MOVE DL-ENT(W-K) TO R-GRP
               IF R-SCL NOT = 0 OR DL-RND(W-K) = "Y"
                   MOVE "Y" TO W-DEC
               END-IF
           END-PERFORM
           IF W-DEC = "Y" AND SU-DIV NOT = "D"
               PERFORM SU-TO-OA
               PERFORM OA-TO-DEC
               PERFORM OA-TO-SU
           END-IF
           PERFORM O-START
           IF W-DEC = "Y"
               MOVE "{~rtd~rt_v~=~" TO W-LIT
           ELSE
               MOVE "{~rtn~rt_v~=~" TO W-LIT
           END-IF
           PERFORM O-W
           MOVE SU-TXT TO X-TXT
           MOVE SU-L TO X-LEN
           PERFORM O-X
           MOVE ";" TO W-LIT
           PERFORM O-W
           PERFORM O-NL
           MOVE "{" TO W-TT
           MOVE 0 TO W-ST
           ADD 1 TO SC-N.
      *
       CLOSE-VALUE-BLOCK.
           SUBTRACT 1 FROM SC-N
           MOVE "}" TO W-LIT
           PERFORM O-LINE.
      * each receiving item := rt_xxx(item, rt_v), xxx in W-LIT, or
      * rt_v when W-LIT is spaces
       STORE-TARGETS.
           MOVE W-LIT TO W-NAME
           PERFORM VARYING W-I FROM 1 BY 1 UNTIL W-I > DL-N
               MOVE DL-ENT(W-I) TO R-GRP
               MOVE DL-RND(W-I) TO W-RND
               IF W-NAME = SPACES
                   MOVE "rt_v" TO V-TXT
                   MOVE 4 TO V-L
                   IF W-DEC = "Y"
                       MOVE "D" TO V-DIV
                   ELSE
                       MOVE "N" TO V-DIV
                   END-IF
                   MOVE 0 TO V-SCL
               ELSE
                   PERFORM NEED-NUMERIC
                   MOVE R-VAL TO OA-TXT
                   MOVE R-VL TO OA-L
                   MOVE R-DIV TO OA-DIV
                   MOVE R-SCL TO OA-SCL
                   MOVE "rt_v" TO OB-TXT
                   MOVE 4 TO OB-L
                   IF W-DEC = "Y"
                       MOVE "D" TO OB-DIV
                   ELSE
                       MOVE "N" TO OB-DIV
                   END-IF
                   MOVE 0 TO OB-SCL
                   MOVE W-NAME TO W-LIT
                   PERFORM COMBINE
                   MOVE OA-TXT TO V-TXT
                   MOVE OA-L TO V-L
                   MOVE OA-DIV TO V-DIV
                   MOVE OA-SCL TO V-SCL
               END-IF
               MOVE W-I TO W-SVTI2
               IF W-NAME = "rt_add(" OR W-NAME = "rt_sub("
                   MOVE "Y" TO W-WRAP
               END-IF
               PERFORM GEN-STORE
               MOVE "N" TO W-WRAP
               MOVE W-SVTI2 TO W-I
           END-PERFORM.
      *
       ST-COMPUTE.
           PERFORM ADVANCE
           PERFORM PARSE-TARGETS
           IF CT-TXT = "EQUAL" OR (CT-TYP = "O" AND CT-TXT = "=")
               PERFORM ADVANCE
           ELSE
               MOVE "expected = in COMPUTE" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM PARSE-EXPR
           PERFORM SUM-FIRST
           PERFORM CHECK-NO-SIZE-ERROR
           PERFORM OPEN-VALUE-BLOCK
           MOVE SPACES TO W-LIT
           PERFORM STORE-TARGETS
           PERFORM CLOSE-VALUE-BLOCK.
      * ADD a b TO c d / ADD a b [TO c] GIVING d
       ST-ADD.
           PERFORM ADVANCE
           IF CT-TXT = "CORRESPONDING" OR CT-TXT = "CORR"
               MOVE "ADD CORRESPONDING is not supported" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM PARSE-OPND
           PERFORM SUM-FIRST
           PERFORM UNTIL CT-TXT = "TO" OR CT-TXT = "GIVING"
               PERFORM PARSE-OPND
               MOVE "rt_add(" TO W-LIT
               PERFORM SUM-NEXT
           END-PERFORM
           MOVE "N" TO W-GIV
           IF CT-TXT = "TO"
               PERFORM ADVANCE
               PERFORM PARSE-TARGETS
               IF CT-TXT = "GIVING"
                   PERFORM VARYING W-J FROM 1 BY 1 UNTIL W-J > DL-N
                       MOVE DL-ENT(W-J) TO R-GRP
                       MOVE "rt_add(" TO W-LIT
                       PERFORM SUM-NEXT
                   END-PERFORM
                   MOVE "Y" TO W-GIV
               END-IF
           ELSE
               MOVE "Y" TO W-GIV
           END-IF
           IF W-GIV = "Y"
               PERFORM ADVANCE
               PERFORM PARSE-TARGETS
           END-IF
           PERFORM CHECK-NO-SIZE-ERROR
           PERFORM OPEN-VALUE-BLOCK
           IF W-GIV = "Y"
               MOVE SPACES TO W-LIT
           ELSE
               MOVE "rt_add(" TO W-LIT
           END-IF
           PERFORM STORE-TARGETS
           PERFORM CLOSE-VALUE-BLOCK.
      * SUBTRACT a b FROM c d / SUBTRACT a FROM b GIVING c
       ST-SUBTRACT.
           PERFORM ADVANCE
           PERFORM PARSE-OPND
           PERFORM SUM-FIRST
           PERFORM UNTIL CT-TXT = "FROM"
               PERFORM PARSE-OPND
               MOVE "rt_add(" TO W-LIT
               PERFORM SUM-NEXT
           END-PERFORM
           PERFORM ADVANCE
           PERFORM PARSE-TARGETS
           IF CT-TXT = "GIVING"
               IF DL-N NOT = 1
                   MOVE "SUBTRACT ... GIVING takes one FROM item"
                       TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE DL-ENT(1) TO R-GRP
               PERFORM NEED-NUMERIC
               MOVE R-VAL TO OA-TXT
               MOVE R-VL TO OA-L
               MOVE R-DIV TO OA-DIV
               MOVE R-SCL TO OA-SCL
               MOVE SU-TXT TO OB-TXT
               MOVE SU-L TO OB-L
               MOVE SU-DIV TO OB-DIV
               MOVE SU-SCL TO OB-SCL
               MOVE "rt_sub(" TO W-LIT
               PERFORM COMBINE
               PERFORM OA-TO-SU
               PERFORM ADVANCE
               PERFORM PARSE-TARGETS
               PERFORM CHECK-NO-SIZE-ERROR
               PERFORM OPEN-VALUE-BLOCK
               MOVE SPACES TO W-LIT
           ELSE
               PERFORM CHECK-NO-SIZE-ERROR
               PERFORM OPEN-VALUE-BLOCK
               MOVE "rt_sub(" TO W-LIT
           END-IF
           PERFORM STORE-TARGETS
           PERFORM CLOSE-VALUE-BLOCK.
      * MULTIPLY a BY b c / MULTIPLY a BY b GIVING c
       ST-MULTIPLY.
           PERFORM ADVANCE
           PERFORM PARSE-OPND
           PERFORM SUM-FIRST
           MOVE "BY" TO W-NAME
           PERFORM EXPECT-WORD
           PERFORM PARSE-TARGETS
           IF CT-TXT = "GIVING"
               IF DL-N NOT = 1
                   MOVE "MULTIPLY ... GIVING takes one BY operand"
                       TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE DL-ENT(1) TO R-GRP
               MOVE "rt_mul(" TO W-LIT
               PERFORM SUM-NEXT
               PERFORM ADVANCE
               PERFORM PARSE-TARGETS
               PERFORM CHECK-NO-SIZE-ERROR
               PERFORM OPEN-VALUE-BLOCK
               MOVE SPACES TO W-LIT
           ELSE
               PERFORM CHECK-NO-SIZE-ERROR
               PERFORM OPEN-VALUE-BLOCK
               MOVE "rt_mul(" TO W-LIT
           END-IF
           PERFORM STORE-TARGETS
           PERFORM CLOSE-VALUE-BLOCK.
      * DIVIDE a INTO b / DIVIDE a INTO b GIVING c / DIVIDE a BY b
      * GIVING c, each GIVING form with an optional REMAINDER r
       ST-DIVIDE.
           PERFORM ADVANCE
           PERFORM PARSE-OPND
           PERFORM NEED-NUMERIC
           MOVE R-GRP TO S1-GRP
           IF CT-TXT = "INTO"
               MOVE "N" TO W-DIVBY
           ELSE
               IF CT-TXT = "BY"
                   MOVE "Y" TO W-DIVBY
               ELSE
                   MOVE "expected INTO or BY" TO ER-MSG
                   PERFORM FATAL
               END-IF
           END-IF
           PERFORM ADVANCE
           PERFORM PARSE-TARGETS
           IF CT-TXT NOT = "GIVING"
               IF W-DIVBY = "Y"
                   MOVE "DIVIDE ... BY needs GIVING" TO ER-MSG
                   PERFORM FATAL
               END-IF
               PERFORM CHECK-NO-SIZE-ERROR
               MOVE S1-VAL TO SU-TXT
               MOVE S1-VL TO SU-L
               MOVE S1-DIV TO SU-DIV
               MOVE S1-SCL TO SU-SCL
               PERFORM OPEN-VALUE-BLOCK
               MOVE "rt_div(" TO W-LIT
               PERFORM STORE-TARGETS
               PERFORM CLOSE-VALUE-BLOCK
           ELSE
               IF DL-N NOT = 1
                   MOVE "DIVIDE ... GIVING takes one operand"
                       TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE DL-ENT(1) TO R-GRP
               PERFORM NEED-NUMERIC
               IF W-DIVBY = "Y"
                   MOVE R-VAL TO FR-TXT
                   MOVE R-VL TO FR-L
                   MOVE R-DIV TO FR-DIV
                   MOVE R-SCL TO FR-SCL
                   MOVE S1-VAL TO BY-TXT
                   MOVE S1-VL TO BY-L
                   MOVE S1-DIV TO BY-DIV
                   MOVE S1-SCL TO BY-SCL
               ELSE
                   MOVE S1-VAL TO FR-TXT
                   MOVE S1-VL TO FR-L
                   MOVE S1-DIV TO FR-DIV
                   MOVE S1-SCL TO FR-SCL
                   MOVE R-VAL TO BY-TXT
                   MOVE R-VL TO BY-L
                   MOVE R-DIV TO BY-DIV
                   MOVE R-SCL TO BY-SCL
               END-IF
               MOVE BY-TXT TO OA-TXT
               MOVE BY-L TO OA-L
               MOVE BY-DIV TO OA-DIV
               MOVE BY-SCL TO OA-SCL
               MOVE FR-TXT TO OB-TXT
               MOVE FR-L TO OB-L
               MOVE FR-DIV TO OB-DIV
               MOVE FR-SCL TO OB-SCL
               MOVE "rt_div(" TO W-LIT
               PERFORM COMBINE
               PERFORM OA-TO-SU
               MOVE "GIVING" TO W-NAME
               PERFORM EXPECT-WORD
               PERFORM PARSE-TARGETS
               MOVE "N" TO W-REM
               IF CT-TXT = "REMAINDER"
                   IF DL-N NOT = 1
                       MOVE "REMAINDER needs one GIVING item"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   MOVE "Y" TO W-REM
                   MOVE DL-ENT(1) TO SV-GRP
                   PERFORM ADVANCE
                   PERFORM PARSE-OPND
                   MOVE R-GRP TO TM-GRP
               END-IF
               PERFORM CHECK-NO-SIZE-ERROR
               PERFORM OPEN-VALUE-BLOCK
               IF W-REM = "Y"
                   PERFORM SAVE-DIV-OPERANDS
               END-IF
               MOVE SPACES TO W-LIT
               PERFORM STORE-TARGETS
               IF W-REM = "Y"
                   PERFORM GEN-REMAINDER
               END-IF
               PERFORM CLOSE-VALUE-BLOCK
           END-IF.
      * rtd rt_ra = dividend, rt_rb = divisor; (dividend in BY,
      * divisor in FR), read before the quotient is stored, since the
      * GIVING item may be one of them
       SAVE-DIV-OPERANDS.
           MOVE BY-TXT TO TD-TXT
           MOVE BY-L TO TD-L
           MOVE BY-DIV TO TD-DIV
           MOVE BY-SCL TO TD-SCL
           PERFORM TO-DEC
           MOVE DX-TXT TO DA-TXT
           MOVE DX-L TO DA-L
           MOVE FR-TXT TO TD-TXT
           MOVE FR-L TO TD-L
           MOVE FR-DIV TO TD-DIV
           MOVE FR-SCL TO TD-SCL
           PERFORM TO-DEC
           PERFORM O-START
           MOVE "rtd~rt_ra~=~" TO W-LIT
           PERFORM O-W
           MOVE DA-TXT TO X-TXT
           MOVE DA-L TO X-LEN
           PERFORM O-X
           MOVE ",~rt_rb~=~" TO W-LIT
           PERFORM O-W
           MOVE DX-TXT TO X-TXT
           MOVE DX-L TO X-LEN
           PERFORM O-X
           MOVE ";" TO W-LIT
           PERFORM O-W
           PERFORM O-NL.
      * remainder := dividend - quotient * divisor, the quotient cut
      * to the decimal places of its GIVING item (in SV-GRP), from the
      * operands SAVE-DIV-OPERANDS kept; remainder item in TM-GRP
       GEN-REMAINDER.
           MOVE SV-GRP TO R-GRP
           MOVE 6 TO B-IX
           PERFORM B-CLR
           MOVE "rt_drem(rt_ra,~rt_rb,~" TO W-LIT
           PERFORM B-W
           MOVE R-SCL TO W-NUM
           PERFORM B-N
           MOVE ")" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           MOVE X-TXT TO V-TXT
           MOVE X-LEN TO V-L
           MOVE "D" TO V-DIV
           MOVE 0 TO V-SCL
           MOVE "N" TO W-RND
           MOVE TM-GRP TO R-GRP
           PERFORM GEN-STORE.
      *----------------------------------------------------------------
      * IF / ELSE
      *----------------------------------------------------------------
       ST-IF.
           PERFORM ADVANCE
           PERFORM PARSE-COND
           IF CT-TXT = "THEN"
               PERFORM ADVANCE
           END-IF
           PERFORM O-START
           MOVE "if~(" TO W-LIT
           PERFORM O-W
           MOVE C-TXT TO X-TXT
           MOVE C-L TO X-LEN
           PERFORM O-X
           MOVE ")~{" TO W-LIT
           PERFORM O-W
           PERFORM O-NL
           MOVE "I" TO W-TT
           MOVE 0 TO W-ST
           PERFORM PUSH-SCOPE.
      *
       ST-ELSE.
           MOVE "N" TO W-STOP
           PERFORM UNTIL W-STOP = "Y"
               IF SC-N = 0
                   MOVE "ELSE without IF" TO ER-MSG
                   PERFORM FATAL
               END-IF
               EVALUATE SC-TYP(SC-N)
                   WHEN "I"
                       MOVE "Y" TO W-STOP
                   WHEN "E"
                   WHEN "R"
                   WHEN "S"
                       PERFORM CLOSE-TOP
                   WHEN OTHER
                       MOVE "ELSE inside an unterminated statement"
                           TO ER-MSG
                       PERFORM FATAL
               END-EVALUATE
           END-PERFORM
           MOVE "E" TO SC-TYP(SC-N)
           SUBTRACT 1 FROM SC-N
           MOVE "}~else~{" TO W-LIT
           PERFORM O-LINE
           ADD 1 TO SC-N
           PERFORM ADVANCE.
      *----------------------------------------------------------------
      * EVALUATE. SC-SK: T for TRUE, F for FALSE, X for a subject
      * (kept in SC-SUBJ). SC-ST: 0 before any WHEN, 1 inside a
      * WHEN's conditions, 2 inside its statements, 3 after OTHER.
      *----------------------------------------------------------------
       ST-EVALUATE.
           PERFORM ADVANCE
           MOVE "V" TO W-TT
           MOVE 0 TO W-ST
           EVALUATE TRUE
               WHEN CT-TYP = "W" AND CT-TXT = "TRUE"
                   PERFORM ADVANCE
                   PERFORM PUSH-SCOPE
                   MOVE "T" TO SC-SK(SC-N)
               WHEN CT-TYP = "W" AND CT-TXT = "FALSE"
                   PERFORM ADVANCE
                   PERFORM PUSH-SCOPE
                   MOVE "F" TO SC-SK(SC-N)
               WHEN OTHER
                   PERFORM PARSE-EXPR
                   PERFORM PUSH-SCOPE
                   MOVE "X" TO SC-SK(SC-N)
                   MOVE R-GRP TO SC-SUBJ(SC-N)
           END-EVALUATE
           IF CT-TXT = "ALSO"
               MOVE "EVALUATE ... ALSO is not supported" TO ER-MSG
               PERFORM FATAL
           END-IF.
      *
       ST-WHEN.
           MOVE "N" TO W-STOP
           PERFORM UNTIL W-STOP = "Y"
               IF SC-N = 0
                   MOVE "WHEN outside EVALUATE" TO ER-MSG
                   PERFORM FATAL
               END-IF
               EVALUATE SC-TYP(SC-N)
                   WHEN "V"
                       MOVE "Y" TO W-STOP
                   WHEN "I"
                   WHEN "E"
                   WHEN "R"
                   WHEN "S"
                       PERFORM CLOSE-TOP
                   WHEN OTHER
                       MOVE "WHEN inside an unterminated statement"
                           TO ER-MSG
                       PERFORM FATAL
               END-EVALUATE
           END-PERFORM
           IF SC-ST(SC-N) = 3
               MOVE "WHEN after WHEN OTHER" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM ADVANCE
           IF CT-TXT = "OTHER" AND CT-TYP = "W"
               PERFORM ADVANCE
               EVALUATE SC-ST(SC-N)
                   WHEN 0
                       MOVE "{" TO W-LIT
                   WHEN 1
                       MOVE "||~1)~{" TO W-LIT
                   WHEN OTHER
                       MOVE "}~else~{" TO W-LIT
               END-EVALUATE
               SUBTRACT 1 FROM SC-N
               PERFORM O-LINE
               ADD 1 TO SC-N
               MOVE 3 TO SC-ST(SC-N)
           ELSE
               PERFORM WHEN-COND
               SUBTRACT 1 FROM SC-N
               PERFORM O-START
               ADD 1 TO SC-N
               EVALUATE SC-ST(SC-N)
                   WHEN 0
                       MOVE "if~(" TO W-LIT
                   WHEN 1
                       MOVE "~~~~||~" TO W-LIT
                   WHEN OTHER
                       MOVE "}~else~if~(" TO W-LIT
               END-EVALUATE
               PERFORM O-W
               MOVE WH-TXT TO X-TXT
               MOVE WH-L TO X-LEN
               PERFORM O-X
               PERFORM O-NL
               MOVE 1 TO SC-ST(SC-N)
           END-IF.
      * WH-TXT := the C condition of one WHEN
       WHEN-COND.
           MOVE SC-SK(SC-N) TO W-TT
           EVALUATE TRUE
               WHEN W-TT = "T" OR W-TT = "F"
                   PERFORM PARSE-COND
                   MOVE 6 TO B-IX
                   PERFORM B-CLR
                   IF W-TT = "F"
                       MOVE "!" TO W-LIT
                       PERFORM B-W
                   END-IF
                   MOVE C-TXT TO X-TXT
                   MOVE C-L TO X-LEN
                   PERFORM B-X
               WHEN CT-TXT = "ANY" AND CT-TYP = "W"
                   PERFORM ADVANCE
                   MOVE 6 TO B-IX
                   PERFORM B-CLR
                   MOVE "1" TO W-LIT
                   PERFORM B-W
               WHEN OTHER
                   MOVE "N" TO W-NEG
                   IF CT-TXT = "NOT" AND CT-TYP = "W"
                       MOVE "Y" TO W-NEG
                       PERFORM ADVANCE
                   END-IF
                   PERFORM PARSE-EXPR
                   MOVE R-GRP TO CR-GRP
                   MOVE SC-SUBJ(SC-N) TO CL-GRP
                   IF CT-TXT = "THRU" OR CT-TXT = "THROUGH"
                       MOVE ">=" TO REL-OP
                       PERFORM GEN-RELATION
                       MOVE G-TXT TO WH-TXT
                       MOVE G-L TO WH-L
                       PERFORM ADVANCE
                       PERFORM PARSE-EXPR
                       MOVE R-GRP TO CR-GRP
                       MOVE SC-SUBJ(SC-N) TO CL-GRP
                       MOVE "<=" TO REL-OP
                       PERFORM GEN-RELATION
                       MOVE 6 TO B-IX
                       PERFORM B-CLR
                       MOVE "(" TO W-LIT
                       PERFORM B-W
                       MOVE WH-TXT TO X-TXT
                       MOVE WH-L TO X-LEN
                       PERFORM B-X
                       MOVE "~&&~" TO W-LIT
                       PERFORM B-W
                       MOVE G-TXT TO X-TXT
                       MOVE G-L TO X-LEN
                       PERFORM B-X
                       MOVE ")" TO W-LIT
                       PERFORM B-W
                   ELSE
                       MOVE "==" TO REL-OP
                       PERFORM GEN-RELATION
                       MOVE 6 TO B-IX
                       PERFORM B-CLR
                       MOVE G-TXT TO X-TXT
                       MOVE G-L TO X-LEN
                       PERFORM B-X
                   END-IF
                   IF W-NEG = "Y"
                       PERFORM B-TOX
                       PERFORM B-CLR
                       MOVE "!" TO W-LIT
                       PERFORM B-W
                       PERFORM B-X
                   END-IF
           END-EVALUATE
           IF CT-TXT = "ALSO"
               MOVE "WHEN ... ALSO is not supported" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE 6 TO B-IX
           PERFORM B-TOX
           MOVE X-TXT TO WH-TXT
           MOVE X-LEN TO WH-L.
      *----------------------------------------------------------------
      * PERFORM
      *----------------------------------------------------------------
       ST-PERFORM.
           PERFORM ADVANCE
           MOVE 0 TO W-FOUND
           IF CT-TYP = "W"
               PERFORM FIND-PARA-Q
           END-IF
           IF W-FOUND > 0
               MOVE W-FOUND TO W-P1
               MOVE W-FOUND TO W-P2
               PERFORM ADVANCE
               IF CT-TXT = "THRU" OR CT-TXT = "THROUGH"
                   PERFORM ADVANCE
                   PERFORM FIND-PARA
                   MOVE W-FOUND TO W-P2
                   PERFORM ADVANCE
               END-IF
               PERFORM LOOP-HEAD
               IF W-LH = "Y"
                   PERFORM O-START
                   MOVE 6 TO B-IX
                   PERFORM B-TOX
                   PERFORM O-X
                   MOVE "~{" TO W-LIT
                   PERFORM O-W
                   PERFORM O-NL
                   ADD 1 TO SC-N
               END-IF
               ADD 1 TO W-RN
               PERFORM O-START
               MOVE "{~rt_push(&&R_" TO W-LIT
               PERFORM O-W
               MOVE W-RN TO W-NUM
               PERFORM O-N
               MOVE ",~" TO W-LIT
               PERFORM O-W
               MOVE W-P2 TO W-NUM
               PERFORM O-N
               MOVE ");~goto~P_" TO W-LIT
               PERFORM O-W
               MOVE W-P1 TO W-NUM
               PERFORM O-N
               MOVE ";~R_" TO W-LIT
               PERFORM O-W
               MOVE W-RN TO W-NUM
               PERFORM O-N
               MOVE ":~;~}" TO W-LIT
               PERFORM O-W
               PERFORM O-NL
               IF W-LH = "Y"
                   SUBTRACT 1 FROM SC-N
                   MOVE "}" TO W-LIT
                   PERFORM O-LINE
               END-IF
           ELSE
               PERFORM LOOP-HEAD
               PERFORM O-START
               IF W-LH = "Y"
                   MOVE 6 TO B-IX
                   PERFORM B-TOX
                   PERFORM O-X
                   MOVE "~{" TO W-LIT
                   PERFORM O-W
                   MOVE 1 TO W-ST
               ELSE
                   MOVE "do~{" TO W-LIT
                   PERFORM O-W
                   MOVE 2 TO W-ST
               END-IF
               PERFORM O-NL
               MOVE "P" TO W-TT
               PERFORM PUSH-SCOPE
           END-IF.
      * the loop phrase of a PERFORM, as a C "for (...)" in
      * builder 6; W-LH := "Y" when there is one
       LOOP-HEAD.
           MOVE "N" TO W-LH
           MOVE "N" TO W-AFTER
           IF CT-TXT = "WITH" AND CT-TYP = "W"
               PERFORM ADVANCE
           END-IF
           IF CT-TXT = "TEST" AND CT-TYP = "W"
               PERFORM ADVANCE
               IF CT-TXT = "AFTER"
                   MOVE "Y" TO W-AFTER
               ELSE
                   IF CT-TXT NOT = "BEFORE"
                       MOVE "expected BEFORE or AFTER" TO ER-MSG
                       PERFORM FATAL
                   END-IF
               END-IF
               PERFORM ADVANCE
           END-IF
           EVALUATE TRUE
               WHEN CT-TXT = "UNTIL" AND CT-TYP = "W"
                   PERFORM ADVANCE
                   PERFORM PARSE-COND
                   MOVE "Y" TO W-LH
                   MOVE 6 TO B-IX
                   PERFORM B-CLR
                   IF W-AFTER = "Y"
                       PERFORM NEW-TIMER
                       MOVE "for~(rt_tm[" TO W-LIT
                       PERFORM B-W
                       PERFORM B-N
                       MOVE "]~=~1;~rt_tm[" TO W-LIT
                       PERFORM B-W
                       PERFORM B-N
                       MOVE "]~||~!" TO W-LIT
                       PERFORM B-W
                       MOVE C-TXT TO X-TXT
                       MOVE C-L TO X-LEN
                       PERFORM B-X
                       MOVE ";~rt_tm[" TO W-LIT
                       PERFORM B-W
                       PERFORM B-N
                       MOVE "]~=~0)" TO W-LIT
                       PERFORM B-W
                   ELSE
                       MOVE "for~(;~!" TO W-LIT
                       PERFORM B-W
                       MOVE C-TXT TO X-TXT
                       MOVE C-L TO X-LEN
                       PERFORM B-X
                       MOVE ";~)" TO W-LIT
                       PERFORM B-W
                   END-IF
               WHEN CT-TXT = "VARYING" AND CT-TYP = "W"
                   IF W-AFTER = "Y"
                       MOVE "VARYING WITH TEST AFTER (ROADMAP)"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM LOOP-VARYING
               WHEN (CT-TYP = "N" OR CT-TYP = "W")
                    AND NT-TXT = "TIMES"
                   PERFORM PARSE-OPND
                   PERFORM NEED-NUMERIC
                   IF R-SCL NOT = 0 OR R-DIV NOT = "N"
                       MOVE "TIMES needs an integer" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM ADVANCE
                   MOVE "Y" TO W-LH
                   PERFORM NEW-TIMER
                   MOVE 6 TO B-IX
                   PERFORM B-CLR
                   MOVE "for~(rt_tm[" TO W-LIT
                   PERFORM B-W
                   PERFORM B-N
                   MOVE "]~=~" TO W-LIT
                   PERFORM B-W
                   MOVE R-VAL TO X-TXT
                   MOVE R-VL TO X-LEN
                   PERFORM B-X
                   MOVE ";~rt_tm[" TO W-LIT
                   PERFORM B-W
                   PERFORM B-N
                   MOVE "]~>~0;~rt_tm[" TO W-LIT
                   PERFORM B-W
                   PERFORM B-N
                   MOVE "]--)" TO W-LIT
                   PERFORM B-W
               WHEN OTHER
                   IF W-AFTER = "Y"
                       MOVE "TEST AFTER needs UNTIL" TO ER-MSG
                       PERFORM FATAL
                   END-IF
           END-EVALUATE.
      * W-NUM := a fresh counter in rt_tm[]
       NEW-TIMER.
           ADD 1 TO W-TM
           IF W-TM > 16383
               MOVE "too many PERFORM loops (limit 16383)" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE W-TM TO W-NUM.
      *
       LOOP-VARYING.
           PERFORM ADVANCE
           PERFORM PARSE-OPND
           IF R-KND NOT = "D" OR R-CLS NOT = "N" OR R-RM = "Y"
               MOVE "VARYING needs a numeric data item" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE R-GRP TO SV-GRP
           MOVE "FROM" TO W-NAME
           PERFORM EXPECT-WORD
           PERFORM PARSE-EXPR
           PERFORM NEED-NUMERIC
           MOVE R-VAL TO FR-TXT
           MOVE R-VL TO FR-L
           MOVE R-DIV TO FR-DIV
           MOVE R-SCL TO FR-SCL
           MOVE "BY" TO W-NAME
           PERFORM EXPECT-WORD
           PERFORM PARSE-EXPR
           PERFORM NEED-NUMERIC
           MOVE R-VAL TO BY-TXT
           MOVE R-VL TO BY-L
           MOVE R-DIV TO BY-DIV
           MOVE R-SCL TO BY-SCL
           MOVE "UNTIL" TO W-NAME
           PERFORM EXPECT-WORD
           PERFORM PARSE-COND
           IF CT-TXT = "AFTER"
               MOVE "PERFORM VARYING ... AFTER (ROADMAP)" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE SV-GRP TO R-GRP
           MOVE "Y" TO W-LH
           MOVE "N" TO W-RND
           MOVE FR-TXT TO TD-TXT
           MOVE FR-L TO TD-L
           MOVE FR-DIV TO TD-DIV
           MOVE FR-SCL TO TD-SCL
           PERFORM MK-STORE
           MOVE ST-TXT TO LV-I-TXT
           MOVE ST-L TO LV-I-L
           MOVE R-VAL TO OA-TXT
           MOVE R-VL TO OA-L
           MOVE R-DIV TO OA-DIV
           MOVE R-SCL TO OA-SCL
           MOVE BY-TXT TO OB-TXT
           MOVE BY-L TO OB-L
           MOVE BY-DIV TO OB-DIV
           MOVE BY-SCL TO OB-SCL
           MOVE "rt_add(" TO W-LIT
           PERFORM COMBINE
           MOVE OA-TXT TO TD-TXT
           MOVE OA-L TO TD-L
           MOVE OA-DIV TO TD-DIV
           MOVE OA-SCL TO TD-SCL
           PERFORM MK-STORE
           MOVE 6 TO B-IX
           PERFORM B-CLR
           MOVE "for~(" TO W-LIT
           PERFORM B-W
           MOVE LV-I-TXT TO X-TXT
           MOVE LV-I-L TO X-LEN
           PERFORM B-X
           MOVE ";~!" TO W-LIT
           PERFORM B-W
           MOVE C-TXT TO X-TXT
           MOVE C-L TO X-LEN
           PERFORM B-X
           MOVE ";~" TO W-LIT
           PERFORM B-W
           MOVE ST-TXT TO X-TXT
           MOVE ST-L TO X-LEN
           PERFORM B-X
           MOVE ")" TO W-LIT
           PERFORM B-W.
      * address, length, sign of R into the current builder
       B-RALS.
           MOVE R-ADR TO X-TXT
           MOVE R-AL TO X-LEN
           PERFORM B-X
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE R-LNX TO X-TXT
           MOVE R-NL TO X-LEN
           PERFORM B-X
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE R-SGN TO W-LIT
           PERFORM B-W.
      *----------------------------------------------------------------
      * GO TO, EXIT, SET
      *----------------------------------------------------------------
       ST-GO.
           PERFORM ADVANCE
           IF CT-TXT = "TO"
               PERFORM ADVANCE
           END-IF
           PERFORM FIND-PARA
           PERFORM ADVANCE
           IF CT-TXT = "DEPENDING"
               MOVE "GO TO DEPENDING is not supported" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM O-START
           MOVE "goto~P_" TO W-LIT
           PERFORM O-W
           MOVE W-FOUND TO W-NUM
           PERFORM O-N
           MOVE ";" TO W-LIT
           PERFORM O-W
           PERFORM O-NL.
      *
       ST-EXIT.
           PERFORM ADVANCE
           EVALUATE TRUE
               WHEN CT-TXT = "PARAGRAPH"
                   IF W-CURP = 0
                       MOVE "EXIT PARAGRAPH outside a paragraph"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM ADVANCE
                   MOVE W-CURP TO W-NUM
                   PERFORM GEN-GOTO-END
               WHEN CT-TXT = "SECTION"
                   IF W-CURS = 0
                       MOVE "EXIT SECTION outside a section" TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM ADVANCE
                   MOVE W-CURS TO W-NUM
                   PERFORM GEN-GOTO-END
               WHEN CT-TXT = "PERFORM"
                   MOVE "N" TO W-YES
                   PERFORM VARYING W-K FROM 1 BY 1 UNTIL W-K > SC-N
                       IF SC-TYP(W-K) = "P"
                           MOVE "Y" TO W-YES
                       END-IF
                   END-PERFORM
                   IF W-YES = "N"
                       MOVE "EXIT PERFORM outside an inline PERFORM"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM ADVANCE
                   IF CT-TXT = "CYCLE"
                       PERFORM ADVANCE
                       MOVE "continue;" TO W-LIT
                   ELSE
                       MOVE "break;" TO W-LIT
                   END-IF
                   PERFORM O-LINE
               WHEN CT-TXT = "PROGRAM"
                   MOVE "EXIT PROGRAM is not supported (ROADMAP: CALL)"
                       TO ER-MSG
                   PERFORM FATAL
               WHEN OTHER
                   CONTINUE
           END-EVALUATE.
      *
       GEN-GOTO-END.
           PERFORM O-START
           MOVE "goto~E_" TO W-LIT
           PERFORM O-W
           PERFORM O-N
           MOVE ";" TO W-LIT
           PERFORM O-W
           PERFORM O-NL.
      * SET condition-name TO TRUE
       ST-SET.
           PERFORM ADVANCE
           PERFORM FIND-DATA
           IF D-CLS(W-FOUND) NOT = "C"
               MOVE "only SET condition-name TO TRUE is supported"
                   TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM PARSE-OPND
           MOVE "TO" TO W-NAME
           PERFORM EXPECT-WORD
           MOVE "TRUE" TO W-NAME
           PERFORM EXPECT-WORD
           MOVE R-PCL TO R-CLS
           MOVE R-GRP TO SV-GRP
           MOVE R-ITM TO W-DI
           MOVE P-TI TO W-SVTI
           MOVE D-VT(W-DI) TO P-TI
           PERFORM LOAD-TOKS
           PERFORM PARSE-OPND
           MOVE R-GRP TO S1-GRP
           MOVE W-SVTI TO P-TI
           PERFORM LOAD-TOKS
           MOVE SV-GRP TO R-GRP
           PERFORM GEN-MOVE.
      *----------------------------------------------------------------
      * DISPLAY
      *----------------------------------------------------------------
       ST-DISPLAY.
           PERFORM ADVANCE
           MOVE "Y" TO W-NL
           PERFORM IS-OPND-START
           PERFORM UNTIL W-YES NOT = "Y"
               PERFORM PARSE-OPND
               PERFORM DISPLAY-ONE
               PERFORM IS-OPND-START
           END-PERFORM
           IF CT-TXT = "UPON"
               PERFORM ADVANCE
               IF CT-TXT NOT = "CONSOLE" AND CT-TXT NOT = "SYSOUT"
                   MOVE "DISPLAY UPON only CONSOLE or SYSOUT" TO ER-MSG
                   PERFORM FATAL
               END-IF
               PERFORM ADVANCE
           END-IF
           IF CT-TXT = "WITH"
               PERFORM ADVANCE
           END-IF
           IF CT-TXT = "NO"
               PERFORM ADVANCE
               MOVE "ADVANCING" TO W-NAME
               PERFORM EXPECT-WORD
               MOVE "N" TO W-NL
           END-IF
           IF W-NL = "Y"
               MOVE "rt_nl();" TO W-LIT
               PERFORM O-LINE
           END-IF.
      *
       DISPLAY-ONE.
           PERFORM O-START
           EVALUATE TRUE
               WHEN R-KND = "N"
                   MOVE "rt_disps(""" TO W-LIT
                   PERFORM O-W
                   MOVE R-LIT TO X-TXT
                   MOVE R-LTL TO X-LEN
                   PERFORM O-X
                   MOVE """);" TO W-LIT
                   PERFORM O-W
               WHEN R-KND = "F" AND R-FIG = "ALL"
                   MOVE "rt_disp(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RLEN
                   MOVE ");" TO W-LIT
                   PERFORM O-W
               WHEN R-KND = "F" AND R-FIG = "32"
                   MOVE "rt_disps(""~"");" TO W-LIT
                   PERFORM O-W
               WHEN R-KND = "F" AND R-FIG = "48"
                   MOVE "rt_disps(""0"");" TO W-LIT
                   PERFORM O-W
               WHEN R-KND = "F" AND R-FIG = "34"
                   MOVE "rt_disps(""\"""");" TO W-LIT
                   PERFORM O-W
               WHEN R-KND = "F" OR R-KND = "S"
                   MOVE "cannot DISPLAY that" TO ER-MSG
                   PERFORM FATAL
               WHEN R-KND = "D" AND R-CLS = "N" AND R-RM = "N"
                    AND R-USE NOT = "D"
                   MOVE "rt_dispd(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RALS
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
      * GnuCOBOL prints COMP-5 and the like without a decimal point
                   IF R-USE = "N" OR R-USE = "U"
                       MOVE 0 TO W-NUM
                   ELSE
                       MOVE R-SCL TO W-NUM
                   END-IF
                   PERFORM O-N
                   MOVE ");" TO W-LIT
                   PERFORM O-W
               WHEN R-KND = "D" AND R-CLS = "N" AND R-RM = "N"
                    AND R-SCL NOT = 0
                   MOVE "rt_dispd(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RALS
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   MOVE R-SCL TO W-NUM
                   PERFORM O-N
                   MOVE ");" TO W-LIT
                   PERFORM O-W
               WHEN R-KND = "D" AND R-CLS = "N" AND R-RM = "N"
                    AND R-SGN = "1"
                   MOVE "rt_dispsn(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RLEN
                   MOVE ");" TO W-LIT
                   PERFORM O-W
               WHEN R-KND = "D" AND R-CLS = "C"
                   MOVE "cannot DISPLAY a condition name" TO ER-MSG
                   PERFORM FATAL
               WHEN OTHER
                   MOVE "rt_disp(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RADR
                   MOVE ",~" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RLEN
                   MOVE ");" TO W-LIT
                   PERFORM O-W
           END-EVALUATE
           PERFORM O-NL.
      *----------------------------------------------------------------
      * files
      *----------------------------------------------------------------
       ST-OPEN.
           PERFORM ADVANCE
           MOVE "N" TO W-STOP
           IF CT-TXT NOT = "INPUT" AND CT-TXT NOT = "OUTPUT"
              AND CT-TXT NOT = "EXTEND"
               MOVE "OPEN needs INPUT, OUTPUT or EXTEND" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM UNTIL CT-TXT NOT = "INPUT"
                     AND CT-TXT NOT = "OUTPUT"
                     AND CT-TXT NOT = "EXTEND"
               EVALUATE CT-TXT
                   WHEN "INPUT"
                       MOVE "r" TO W-MODE
                   WHEN "OUTPUT"
                       MOVE "w" TO W-MODE
                   WHEN OTHER
                       MOVE "a" TO W-MODE
               END-EVALUATE
               PERFORM ADVANCE
               PERFORM FIND-FILE
               PERFORM UNTIL W-FOUND = 0
                   MOVE W-FOUND TO W-FK
                   PERFORM O-START
                   MOVE "rt_open(&rt_f[" TO W-LIT
                   PERFORM O-W
                   MOVE W-FK TO W-NUM
                   PERFORM O-N
                   MOVE "],~""" TO W-LIT
                   PERFORM O-W
                   MOVE W-MODE TO W-LIT
                   PERFORM O-W
                   MOVE """);" TO W-LIT
                   PERFORM O-W
                   PERFORM O-NL
                   PERFORM GEN-FSTAT
                   PERFORM ADVANCE
                   PERFORM FIND-FILE-Q
               END-PERFORM
           END-PERFORM
           IF CT-TXT = "I-O"
               MOVE "OPEN I-O is not supported" TO ER-MSG
               PERFORM FATAL
           END-IF.
      *
       ST-CLOSE.
           PERFORM ADVANCE
           PERFORM FIND-FILE
           PERFORM UNTIL W-FOUND = 0
               MOVE W-FOUND TO W-FK
               PERFORM O-START
               MOVE "rt_close(&rt_f[" TO W-LIT
               PERFORM O-W
               MOVE W-FK TO W-NUM
               PERFORM O-N
               MOVE "]);" TO W-LIT
               PERFORM O-W
               PERFORM O-NL
               PERFORM GEN-FSTAT
               PERFORM ADVANCE
               PERFORM FIND-FILE-Q
           END-PERFORM.
      * copy the status of the last operation on file W-FK
       GEN-FSTAT.
           IF F-STI(W-FK) > 0
               MOVE F-STI(W-FK) TO W-DI
               PERFORM O-START
               MOVE "rt_setst(ws~+~" TO W-LIT
               PERFORM O-W
               MOVE D-OFF(W-DI) TO W-NUM
               PERFORM O-N
               MOVE ");" TO W-LIT
               PERFORM O-W
               PERFORM O-NL
           END-IF.
      * R-GRP := the record area of file W-FK, W-NUM long
       REC-OPND.
           MOVE SPACES TO R-GRP
           MOVE "D" TO R-KND
           MOVE "G" TO R-CLS
           MOVE "G" TO R-PCL
           MOVE "N" TO R-RM
           MOVE "0" TO R-SGN
           MOVE "D" TO R-USE
           MOVE 0 TO R-ITM
           MOVE 0 TO R-LTL
           MOVE 0 TO R-VL
           MOVE "N" TO R-DIV
           MOVE 0 TO R-SCL
           PERFORM NUM-TO-TXT
           MOVE N-TXT TO R-LNX
           MOVE N-L TO R-NL
           MOVE F-REC(W-FK) TO W-DR
           MOVE D-OFF(W-DR) TO W-NUM
           MOVE 1 TO B-IX
           PERFORM B-CLR
           MOVE "(ws~+~" TO W-LIT
           PERFORM B-W
           PERFORM B-N
           MOVE ")" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           MOVE X-TXT TO R-ADR
           MOVE X-LEN TO R-AL.
      *
      *----------------------------------------------------------------
      * STRING, UNSTRING, INSPECT. Their sending items come before the
      * receiving item, so the C jumps ahead to set the receiving item
      * up and back again:
      *   goto SI_n; SB_n: ; <sending items> goto SE_n;
      *   SI_n: <set up the receiving item>; goto SB_n; SE_n: ;
      * Each statement opens an S scope: an ON OVERFLOW block when it
      * has one, else nothing, so END-STRING always has its scope.
      *----------------------------------------------------------------
      * address and length of the operand in R, as C arguments, into
      * the current builder
       B-OBYTES.
           EVALUATE TRUE
               WHEN R-KND = "F" AND R-FIG NOT = "ALL"
                   MOVE "rt_fb(" TO W-LIT
                   PERFORM B-W
                   MOVE R-FIG TO W-LIT
                   PERFORM B-W
                   MOVE "),~1" TO W-LIT
                   PERFORM B-W
               WHEN R-CLS = "C"
                   MOVE "a condition name in a string statement"
                       TO ER-MSG
                   PERFORM FATAL
               WHEN R-KND = "D" AND R-CLS = "N" AND R-USE NOT = "D"
                   MOVE "packed or binary item in a string statement"
                       TO ER-MSG
                   PERFORM FATAL
               WHEN R-AL > 0 AND R-NL > 0
                   MOVE R-ADR TO X-TXT
                   MOVE R-AL TO X-LEN
                   PERFORM B-X
                   MOVE ",~" TO W-LIT
                   PERFORM B-W
                   MOVE R-LNX TO X-TXT
                   MOVE R-NL TO X-LEN
                   PERFORM B-X
               WHEN OTHER
                   MOVE "expected an alphanumeric operand" TO ER-MSG
                   PERFORM FATAL
           END-EVALUATE.
      * a line of C: W-LIT, then the operand in R, then ");"
       O-OBYTES-CALL.
           MOVE 6 TO B-IX
           PERFORM B-CLR
           PERFORM B-W
           PERFORM B-OBYTES
           MOVE ");" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           PERFORM O-START
           PERFORM O-X
           PERFORM O-NL.
      * goto SI_n; SB_n: ;  (W-LIT holds S or U)
       STR-JUMP-AHEAD.
           ADD 1 TO W-SN
           MOVE W-SN TO W-SNK
           MOVE W-LIT TO W-MODE
           PERFORM O-START
           MOVE "goto~" TO W-LIT
           PERFORM O-W
           MOVE W-MODE TO W-LIT
           PERFORM O-W
           MOVE "I_" TO W-LIT
           PERFORM O-W
           MOVE W-SNK TO W-NUM
           PERFORM O-N
           MOVE ";~" TO W-LIT
           PERFORM O-W
           MOVE W-MODE TO W-LIT
           PERFORM O-W
           MOVE "B_" TO W-LIT
           PERFORM O-W
           PERFORM O-N
           MOVE ":~;" TO W-LIT
           PERFORM O-W
           PERFORM O-NL.
      * goto SE_n; SI_n: <set-up call> goto SB_n; SE_n: ;
      * (W-MODE holds S or U, UP-TXT the set-up call)
       STR-JUMP-BACK.
           PERFORM O-START
           MOVE "goto~" TO W-LIT
           PERFORM O-W
           MOVE W-MODE TO W-LIT
           PERFORM O-W
           MOVE "E_" TO W-LIT
           PERFORM O-W
           MOVE W-SNK TO W-NUM
           PERFORM O-N
           MOVE ";~" TO W-LIT
           PERFORM O-W
           MOVE W-MODE TO W-LIT
           PERFORM O-W
           MOVE "I_" TO W-LIT
           PERFORM O-W
           PERFORM O-N
           MOVE ":~" TO W-LIT
           PERFORM O-W
           MOVE UP-TXT TO X-TXT
           MOVE UP-L TO X-LEN
           PERFORM O-X
           MOVE "~goto~" TO W-LIT
           PERFORM O-W
           MOVE W-MODE TO W-LIT
           PERFORM O-W
           MOVE "B_" TO W-LIT
           PERFORM O-W
           MOVE W-SNK TO W-NUM
           PERFORM O-N
           MOVE ";~" TO W-LIT
           PERFORM O-W
           MOVE W-MODE TO W-LIT
           PERFORM O-W
           MOVE "E_" TO W-LIT
           PERFORM O-W
           PERFORM O-N
           MOVE ":~;" TO W-LIT
           PERFORM O-W
           PERFORM O-NL.
      * R must be a numeric data item with no decimal places
       NEED-INT-ITEM.
           IF R-KND NOT = "D" OR R-CLS NOT = "N" OR R-RM = "Y"
               MOVE "expected a numeric data item" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF R-SCL NOT = 0
               MOVE "a pointer or count with decimal places"
                   TO ER-MSG
               PERFORM FATAL
           END-IF.
      * R must be a data item that holds characters
       NEED-CHAR-ITEM.
           IF R-KND NOT = "D" OR R-CLS = "C"
               MOVE "expected a data item" TO ER-MSG
               PERFORM FATAL
           END-IF
           IF R-CLS = "N" AND R-USE NOT = "D" AND R-RM = "N"
               MOVE "packed or binary item in a string statement"
                   TO ER-MSG
               PERFORM FATAL
           END-IF.
      * [WITH] POINTER p: UP-TXT := its value, or 1; W-HASP := Y/N;
      * TM-GRP := p
       STR-POINTER.
           MOVE "N" TO W-HASP
           MOVE "1LL" TO UP-TXT
           MOVE 3 TO UP-L
           IF CT-TXT = "WITH" AND CT-TYP = "W"
               PERFORM ADVANCE
               IF CT-TXT NOT = "POINTER"
                   MOVE "expected POINTER" TO ER-MSG
                   PERFORM FATAL
               END-IF
           END-IF
           IF CT-TXT = "POINTER" AND CT-TYP = "W"
               PERFORM ADVANCE
               PERFORM PARSE-OPND
               PERFORM NEED-INT-ITEM
               MOVE R-VAL TO UP-TXT
               MOVE R-VL TO UP-L
               MOVE R-GRP TO TM-GRP
               MOVE "Y" TO W-HASP
           END-IF.
      * store rt_ssp or rt_usp (in W-LIT) back into the pointer
       STR-POINTER-BACK.
           IF W-HASP = "Y"
               MOVE W-LIT TO W-NAME
               MOVE TM-GRP TO R-GRP
               PERFORM O-START
               MOVE "rt_sz(" TO W-LIT
               PERFORM O-W
               PERFORM O-RALS
               MOVE ",~" TO W-LIT
               PERFORM O-W
               MOVE W-NAME TO W-LIT
               PERFORM O-W
               MOVE ");" TO W-LIT
               PERFORM O-W
               PERFORM O-NL
           END-IF.
      * [ON] OVERFLOW ... / NOT [ON] OVERFLOW ...: opens the S scope
       STR-OVERFLOW.
           IF CT-TXT = "ON" AND CT-TYP = "W" AND NT-TXT = "OVERFLOW"
               PERFORM ADVANCE
           END-IF
           EVALUATE TRUE
               WHEN CT-TXT = "OVERFLOW" AND CT-TYP = "W"
                   PERFORM ADVANCE
                   MOVE "if~(rt_ovf)~{" TO W-LIT
                   PERFORM O-LINE
                   MOVE 1 TO W-ST
               WHEN CT-TXT = "NOT" AND CT-TYP = "W"
                    AND (NT-TXT = "ON" OR NT-TXT = "OVERFLOW")
                   PERFORM ADVANCE
                   IF CT-TXT = "ON"
                       PERFORM ADVANCE
                   END-IF
                   PERFORM ADVANCE
                   MOVE "if~(!rt_ovf)~{" TO W-LIT
                   PERFORM O-LINE
                   MOVE 2 TO W-ST
               WHEN OTHER
                   MOVE 0 TO W-ST
           END-EVALUATE
           MOVE "S" TO W-TT
           PERFORM PUSH-SCOPE.
      * NOT ON OVERFLOW after the ON OVERFLOW statements
       ST-NOT-OVERFLOW.
           MOVE "N" TO W-STOP
           PERFORM UNTIL W-STOP = "Y"
               IF SC-N = 0
                   MOVE "NOT ON OVERFLOW without its statement"
                       TO ER-MSG
                   PERFORM FATAL
               END-IF
               EVALUATE SC-TYP(SC-N)
                   WHEN "S"
                       MOVE "Y" TO W-STOP
                   WHEN "I"
                   WHEN "E"
                   WHEN "R"
                       PERFORM CLOSE-TOP
                   WHEN OTHER
                       MOVE "NOT ON OVERFLOW inside an open statement"
                           TO ER-MSG
                       PERFORM FATAL
               END-EVALUATE
           END-PERFORM
           IF SC-ST(SC-N) NOT = 1
               MOVE "NOT ON OVERFLOW without ON OVERFLOW" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE 2 TO SC-ST(SC-N)
           SUBTRACT 1 FROM SC-N
           MOVE "}~else~{" TO W-LIT
           PERFORM O-LINE
           ADD 1 TO SC-N
           PERFORM ADVANCE
           IF CT-TXT = "ON"
               PERFORM ADVANCE
           END-IF
           PERFORM ADVANCE.
      *
       ST-STRING.
           PERFORM ADVANCE
           MOVE "S" TO W-LIT
           PERFORM STR-JUMP-AHEAD
           MOVE 0 TO W-SQN
           PERFORM UNTIL CT-TXT = "INTO" AND CT-TYP = "W"
               IF CT-TYP = "." OR CT-TYP = "E"
                   MOVE "STRING needs INTO" TO ER-MSG
                   PERFORM FATAL
               END-IF
               IF CT-TXT = "DELIMITED" AND CT-TYP = "W"
                   IF W-SQN = 0
                       MOVE "DELIMITED with no sending item"
                           TO ER-MSG
                       PERFORM FATAL
                   END-IF
                   PERFORM ADVANCE
                   IF CT-TXT = "BY" AND CT-TYP = "W"
                       PERFORM ADVANCE
                   END-IF
                   IF CT-TXT = "SIZE" AND CT-TYP = "W"
                       PERFORM ADVANCE
                       MOVE "rt_ssd(0,~-1);" TO W-LIT
                       PERFORM O-LINE
                   ELSE
                       PERFORM PARSE-OPND
                       MOVE "rt_ssd(" TO W-LIT
                       PERFORM O-OBYTES-CALL
                   END-IF
                   MOVE 0 TO W-SQN
               ELSE
                   PERFORM PARSE-OPND
                   MOVE "rt_ssq(" TO W-LIT
                   PERFORM O-OBYTES-CALL
                   ADD 1 TO W-SQN
               END-IF
           END-PERFORM
           IF W-SQN > 0
               MOVE "sending items with no DELIMITED" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM ADVANCE
           PERFORM PARSE-OPND
           PERFORM NEED-CHAR-ITEM
           IF R-CLS = "N" AND R-RM = "N"
               MOVE "STRING into a numeric item" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE R-GRP TO SV-GRP
           PERFORM STR-POINTER
           MOVE "rt_ssp" TO W-LIT
           PERFORM STR-POINTER-BACK
           MOVE SV-GRP TO R-GRP
           MOVE 6 TO B-IX
           PERFORM B-CLR
           MOVE "rt_ssb(" TO W-LIT
           PERFORM B-W
           PERFORM B-OBYTES
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE UP-TXT TO X-TXT
           MOVE UP-L TO X-LEN
           PERFORM B-X
           MOVE ");" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           MOVE X-TXT TO UP-TXT
           MOVE X-LEN TO UP-L
           MOVE "S" TO W-MODE
           PERFORM STR-JUMP-BACK
           PERFORM STR-OVERFLOW.
      * S1 := an alphanumeric operand at rt_usf or rt_usdp (W-LIT)
       S1-RUNTIME-TEXT.
           MOVE SPACES TO S1-GRP
           MOVE "D" TO S1-KND
           MOVE "A" TO S1-CLS
           MOVE "A" TO S1-PCL
           MOVE 0 TO S1-ITM
           MOVE "0" TO S1-SGN
           MOVE "N" TO S1-RM
           MOVE "N" TO S1-DIV
           MOVE 0 TO S1-LTL
           MOVE 0 TO S1-VL
           MOVE 0 TO S1-SCL
           MOVE "D" TO S1-USE
           IF W-LIT = "rt_usf"
               MOVE "rt_usf" TO S1-ADR
               MOVE 6 TO S1-AL
               MOVE "rt_usfl" TO S1-LNX
               MOVE 7 TO S1-NL
           ELSE
               MOVE "rt_usdp" TO S1-ADR
               MOVE 7 TO S1-AL
               MOVE "rt_usdl" TO S1-LNX
               MOVE 7 TO S1-NL
           END-IF.
      *
       ST-UNSTRING.
           PERFORM ADVANCE
           PERFORM PARSE-OPND
           PERFORM NEED-CHAR-ITEM
           MOVE R-GRP TO SV-GRP
           MOVE "rt_usclr();" TO W-LIT
           PERFORM O-LINE
           IF CT-TXT = "DELIMITED" AND CT-TYP = "W"
               PERFORM ADVANCE
               IF CT-TXT = "BY" AND CT-TYP = "W"
                   PERFORM ADVANCE
               END-IF
               MOVE "N" TO W-STOP
               PERFORM UNTIL W-STOP = "Y"
                   MOVE "0" TO W-IKND
                   IF CT-TXT = "ALL" AND CT-TYP = "W"
                       MOVE "1" TO W-IKND
                       PERFORM ADVANCE
                   END-IF
                   PERFORM PARSE-OPND
                   MOVE 6 TO B-IX
                   PERFORM B-CLR
                   MOVE "rt_usd(" TO W-LIT
                   PERFORM B-W
                   PERFORM B-OBYTES
                   MOVE ",~" TO W-LIT
                   PERFORM B-W
                   MOVE W-IKND TO W-LIT
                   PERFORM B-W
                   MOVE ");" TO W-LIT
                   PERFORM B-W
                   PERFORM B-TOX
                   PERFORM O-START
                   PERFORM O-X
                   PERFORM O-NL
                   IF CT-TXT = "OR" AND CT-TYP = "W"
                       PERFORM ADVANCE
                   ELSE
                       MOVE "Y" TO W-STOP
                   END-IF
               END-PERFORM
           END-IF
           MOVE "INTO" TO W-NAME
           PERFORM EXPECT-WORD
           MOVE "U" TO W-LIT
           PERFORM STR-JUMP-AHEAD
           MOVE 0 TO W-IRCV
           PERFORM IS-DATA-WORD
           PERFORM UNTIL W-YES = "N"
               PERFORM PARSE-OPND
               PERFORM NEED-CHAR-ITEM
               ADD 1 TO W-IRCV
               MOVE "if~(rt_usn())~{" TO W-LIT
               PERFORM O-LINE
               ADD 1 TO SC-N
               MOVE "rt_usf" TO W-LIT
               PERFORM S1-RUNTIME-TEXT
               PERFORM GEN-MOVE
               IF CT-TXT = "DELIMITER" AND CT-TYP = "W"
                   PERFORM ADVANCE
                   IF CT-TXT = "IN" AND CT-TYP = "W"
                       PERFORM ADVANCE
                   END-IF
                   PERFORM PARSE-OPND
                   PERFORM NEED-CHAR-ITEM
                   MOVE "rt_usdp" TO W-LIT
                   PERFORM S1-RUNTIME-TEXT
                   PERFORM GEN-MOVE
               END-IF
               IF CT-TXT = "COUNT" AND CT-TYP = "W"
                   PERFORM ADVANCE
                   IF CT-TXT = "IN" AND CT-TYP = "W"
                       PERFORM ADVANCE
                   END-IF
                   PERFORM PARSE-OPND
                   PERFORM NEED-INT-ITEM
                   PERFORM O-START
                   MOVE "rt_sz(" TO W-LIT
                   PERFORM O-W
                   PERFORM O-RALS
                   MOVE ",~rt_usfl);" TO W-LIT
                   PERFORM O-W
                   PERFORM O-NL
               END-IF
               SUBTRACT 1 FROM SC-N
               MOVE "}" TO W-LIT
               PERFORM O-LINE
               PERFORM IS-DATA-WORD
           END-PERFORM
           IF W-IRCV = 0
               MOVE "UNSTRING needs a receiving item" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE "rt_use();" TO W-LIT
           PERFORM O-LINE
           PERFORM STR-POINTER
           MOVE "rt_usp" TO W-LIT
           PERFORM STR-POINTER-BACK
           IF CT-TXT = "TALLYING" AND CT-TYP = "W"
               PERFORM ADVANCE
               IF CT-TXT = "IN" AND CT-TYP = "W"
                   PERFORM ADVANCE
               END-IF
               PERFORM PARSE-OPND
               PERFORM NEED-INT-ITEM
               PERFORM O-START
               MOVE "rt_sz(" TO W-LIT
               PERFORM O-W
               PERFORM O-RALS
               MOVE ",~rt_add(" TO W-LIT
               PERFORM O-W
               MOVE R-VAL TO X-TXT
               MOVE R-VL TO X-LEN
               PERFORM O-X
               MOVE ",~rt_ust));" TO W-LIT
               PERFORM O-W
               PERFORM O-NL
           END-IF
           MOVE SV-GRP TO R-GRP
           MOVE 6 TO B-IX
           PERFORM B-CLR
           MOVE "rt_usb(" TO W-LIT
           PERFORM B-W
           PERFORM B-OBYTES
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE UP-TXT TO X-TXT
           MOVE UP-L TO X-LEN
           PERFORM B-X
           MOVE ");" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           MOVE X-TXT TO UP-TXT
           MOVE X-LEN TO UP-L
           MOVE "U" TO W-MODE
           PERFORM STR-JUMP-BACK
           PERFORM STR-OVERFLOW.
      *
       ST-INSPECT.
           PERFORM ADVANCE
           PERFORM PARSE-OPND
           PERFORM NEED-CHAR-ITEM
           MOVE "rt_ib(" TO W-LIT
           PERFORM O-OBYTES-CALL
           EVALUATE TRUE
               WHEN CT-TXT = "TALLYING" AND CT-TYP = "W"
                   PERFORM ADVANCE
                   PERFORM INS-TALLY
                   IF CT-TXT = "REPLACING" AND CT-TYP = "W"
                       PERFORM ADVANCE
                       PERFORM INS-REPLACE
                   END-IF
                   MOVE "rt_irun();" TO W-LIT
                   PERFORM O-LINE
               WHEN CT-TXT = "REPLACING" AND CT-TYP = "W"
                   PERFORM ADVANCE
                   PERFORM INS-REPLACE
                   MOVE "rt_irun();" TO W-LIT
                   PERFORM O-LINE
               WHEN CT-TXT = "CONVERTING" AND CT-TYP = "W"
                   PERFORM ADVANCE
                   PERFORM INS-CONVERT
               WHEN OTHER
                   MOVE "expected TALLYING, REPLACING or CONVERTING"
                       TO ER-MSG
                   PERFORM FATAL
           END-EVALUATE.
      * X-TXT := "adr,~len" of the operand in R
       INS-OPND-TEXT.
           MOVE 6 TO B-IX
           PERFORM B-CLR
           PERFORM B-OBYTES
           PERFORM B-TOX.
      * BEFORE/AFTER [INITIAL] x, each at most once: IB and IA
       INS-BA.
           MOVE "0,~0" TO IB-TXT
           MOVE 4 TO IB-L
           MOVE "0,~0" TO IA-TXT
           MOVE 4 TO IA-L
           PERFORM UNTIL CT-TYP NOT = "W"
                   OR (CT-TXT NOT = "BEFORE" AND CT-TXT NOT = "AFTER")
               MOVE CT-TXT TO W-NAME
               PERFORM ADVANCE
               IF CT-TXT = "INITIAL" AND CT-TYP = "W"
                   PERFORM ADVANCE
               END-IF
               PERFORM PARSE-OPND
               PERFORM INS-OPND-TEXT
               IF W-NAME = "BEFORE"
                   MOVE X-TXT TO IB-TXT
                   MOVE X-LEN TO IB-L
               ELSE
                   MOVE X-TXT TO IA-TXT
                   MOVE X-LEN TO IA-L
               END-IF
           END-PERFORM.
      * one line: W-LIT, then the texts in IC (tallying only), W-IKND,
      * IP, IR (replacing only), IB, IA, then ");"
       INS-EMIT.
           MOVE 6 TO B-IX
           PERFORM B-CLR
           PERFORM B-W
           IF W-LIT = "rt_it("
               MOVE IC-TXT TO X-TXT
               MOVE IC-L TO X-LEN
               PERFORM B-X
               MOVE ",~" TO W-LIT
               PERFORM B-W
           END-IF
           MOVE W-IKND TO W-LIT
           PERFORM B-W
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE IP-TXT TO X-TXT
           MOVE IP-L TO X-LEN
           PERFORM B-X
           MOVE ",~" TO W-LIT
           PERFORM B-W
           IF W-IRCV = 1
               MOVE IR-TXT TO X-TXT
               MOVE IR-L TO X-LEN
               PERFORM B-X
               MOVE ",~" TO W-LIT
               PERFORM B-W
           END-IF
           MOVE IB-TXT TO X-TXT
           MOVE IB-L TO X-LEN
           PERFORM B-X
           MOVE ",~" TO W-LIT
           PERFORM B-W
           MOVE IA-TXT TO X-TXT
           MOVE IA-L TO X-LEN
           PERFORM B-X
           MOVE ");" TO W-LIT
           PERFORM B-W
           PERFORM B-TOX
           PERFORM O-START
           PERFORM O-X
           PERFORM O-NL.
      * W-YES := Y when CT starts another pattern: an operand that is
      * not ALL, and not a counter followed by FOR
       INS-MORE.
           PERFORM IS-OPND-START
           IF CT-TXT = "ALL" AND CT-TYP = "W"
               MOVE "N" TO W-YES
           END-IF
           IF W-YES = "Y" AND NT-TXT = "FOR"
               MOVE "N" TO W-YES
           END-IF.
      * TALLYING {counter FOR {CHARACTERS | {ALL | LEADING} x...}...}...
      * W-IKND: 0 CHARACTERS, 1 ALL, 2 LEADING
       INS-TALLY.
           MOVE 0 TO W-IRCV
           PERFORM IS-DATA-WORD
           IF W-YES = "N" OR NT-TXT NOT = "FOR"
               MOVE "TALLYING needs a counter and FOR" TO ER-MSG
               PERFORM FATAL
           END-IF
           PERFORM UNTIL W-YES = "N" OR NT-TXT NOT = "FOR"
               PERFORM PARSE-OPND
               IF R-KND NOT = "D" OR R-CLS NOT = "N" OR R-RM = "Y"
                   MOVE "TALLYING needs a numeric data item" TO ER-MSG
                   PERFORM FATAL
               END-IF
               MOVE 6 TO B-IX
               PERFORM B-CLR
               PERFORM B-RALS
               MOVE ",~" TO W-LIT
               PERFORM B-W
               MOVE R-SCL TO W-NUM
               PERFORM B-N
               PERFORM B-TOX
               MOVE X-TXT TO IC-TXT
               MOVE X-LEN TO IC-L
               PERFORM ADVANCE
               MOVE "N" TO W-STOP
               PERFORM UNTIL W-STOP = "Y"
                   EVALUATE TRUE
                       WHEN CT-TXT = "CHARACTERS" AND CT-TYP = "W"
                           PERFORM ADVANCE
                           MOVE "0" TO W-IKND
                           MOVE "0,~0" TO IP-TXT
                           MOVE 4 TO IP-L
                           PERFORM INS-BA
                           MOVE "rt_it(" TO W-LIT
                           PERFORM INS-EMIT
                       WHEN (CT-TXT = "ALL" OR CT-TXT = "LEADING")
                            AND CT-TYP = "W"
                           IF CT-TXT = "ALL"
                               MOVE "1" TO W-IKND
                           ELSE
                               MOVE "2" TO W-IKND
                           END-IF
                           PERFORM ADVANCE
                           MOVE "Y" TO W-YES
                           PERFORM UNTIL W-YES = "N"
                               PERFORM PARSE-OPND
                               PERFORM INS-OPND-TEXT
                               MOVE X-TXT TO IP-TXT
                               MOVE X-LEN TO IP-L
                               PERFORM INS-BA
                               MOVE "rt_it(" TO W-LIT
                               PERFORM INS-EMIT
                               PERFORM INS-MORE
                           END-PERFORM
                       WHEN OTHER
                           MOVE "Y" TO W-STOP
                   END-EVALUATE
               END-PERFORM
               PERFORM IS-DATA-WORD
           END-PERFORM.
      * REPLACING {CHARACTERS BY y | {ALL|LEADING|FIRST} {x BY y}...}
      * W-IKND: 0 CHARACTERS, 1 ALL, 2 LEADING, 3 FIRST
       INS-REPLACE.
           MOVE 1 TO W-IRCV
           MOVE "N" TO W-STOP
           PERFORM UNTIL W-STOP = "Y"
               EVALUATE TRUE
                   WHEN CT-TXT = "CHARACTERS" AND CT-TYP = "W"
                       PERFORM ADVANCE
                       MOVE "0" TO W-IKND
                       MOVE "0,~0" TO IP-TXT
                       MOVE 4 TO IP-L
                       MOVE "BY" TO W-NAME
                       PERFORM EXPECT-WORD
                       PERFORM PARSE-OPND
                       PERFORM INS-OPND-TEXT
                       MOVE X-TXT TO IR-TXT
                       MOVE X-LEN TO IR-L
                       PERFORM INS-BA
                       MOVE "rt_ir(" TO W-LIT
                       PERFORM INS-EMIT
                   WHEN (CT-TXT = "ALL" OR CT-TXT = "LEADING"
                         OR CT-TXT = "FIRST") AND CT-TYP = "W"
                       EVALUATE CT-TXT
                           WHEN "ALL"
                               MOVE "1" TO W-IKND
                           WHEN "LEADING"
                               MOVE "2" TO W-IKND
                           WHEN OTHER
                               MOVE "3" TO W-IKND
                       END-EVALUATE
                       PERFORM ADVANCE
                       MOVE "Y" TO W-YES
                       PERFORM UNTIL W-YES = "N"
                           PERFORM PARSE-OPND
                           PERFORM INS-OPND-TEXT
                           MOVE X-TXT TO IP-TXT
                           MOVE X-LEN TO IP-L
                           MOVE "BY" TO W-NAME
                           PERFORM EXPECT-WORD
                           PERFORM PARSE-OPND
                           PERFORM INS-OPND-TEXT
                           MOVE X-TXT TO IR-TXT
                           MOVE X-LEN TO IR-L
                           PERFORM INS-BA
                           MOVE "rt_ir(" TO W-LIT
                           PERFORM INS-EMIT
                           PERFORM INS-MORE
                       END-PERFORM
                   WHEN OTHER
                       MOVE "Y" TO W-STOP
               END-EVALUATE
           END-PERFORM.
      * CONVERTING x TO y [BEFORE/AFTER ...]
       INS-CONVERT.
           PERFORM PARSE-OPND
           PERFORM INS-OPND-TEXT
           MOVE X-TXT TO IP-TXT
           MOVE X-LEN TO IP-L
           MOVE "TO" TO W-NAME
           PERFORM EXPECT-WORD
           PERFORM PARSE-OPND
           PERFORM INS-OPND-TEXT
           MOVE X-TXT TO IR-TXT
           MOVE X-LEN TO IR-L
           PERFORM INS-BA
           MOVE 1 TO W-IRCV
           MOVE "0" TO W-IKND
           MOVE "rt_icv(" TO W-LIT
           PERFORM INS-EMIT.
      *
       ST-READ.
           PERFORM ADVANCE
           PERFORM FIND-FILE
           MOVE W-FOUND TO W-FK
           PERFORM ADVANCE
           IF CT-TXT = "NEXT"
               PERFORM ADVANCE
           END-IF
           IF CT-TXT = "RECORD"
               PERFORM ADVANCE
           END-IF
           MOVE F-RL(W-FK) TO W-NUM
           PERFORM REC-OPND
           PERFORM O-START
           MOVE "rt_read(&rt_f[" TO W-LIT
           PERFORM O-W
           MOVE W-FK TO W-NUM
           PERFORM O-N
           MOVE "],~" TO W-LIT
           PERFORM O-W
           PERFORM O-RADR
           MOVE ",~" TO W-LIT
           PERFORM O-W
           PERFORM O-RLEN
           MOVE ");" TO W-LIT
           PERFORM O-W
           PERFORM O-NL
           PERFORM GEN-FSTAT
           IF CT-TXT = "INTO"
               MOVE R-GRP TO S1-GRP
               PERFORM ADVANCE
               PERFORM PARSE-OPND
               MOVE "if~(rt_st~==~0)" TO W-LIT
               PERFORM O-LINE
               ADD 1 TO SC-N
               PERFORM GEN-MOVE
               SUBTRACT 1 FROM SC-N
           END-IF
           EVALUATE TRUE
               WHEN CT-TXT = "AT" AND NT-TXT = "END"
                   PERFORM ADVANCE
                   PERFORM ADVANCE
                   MOVE "if~(rt_st~==~10)~{" TO W-LIT
                   PERFORM O-LINE
                   MOVE "R" TO W-TT
                   MOVE 1 TO W-ST
                   PERFORM PUSH-SCOPE
               WHEN CT-TXT = "END"
                   PERFORM ADVANCE
                   MOVE "if~(rt_st~==~10)~{" TO W-LIT
                   PERFORM O-LINE
                   MOVE "R" TO W-TT
                   MOVE 1 TO W-ST
                   PERFORM PUSH-SCOPE
               WHEN CT-TXT = "NOT" AND (NT-TXT = "AT"
                                         OR NT-TXT = "END")
                   PERFORM ADVANCE
                   IF CT-TXT = "AT"
                       PERFORM ADVANCE
                   END-IF
                   PERFORM ADVANCE
                   MOVE "if~(rt_st~!=~10)~{" TO W-LIT
                   PERFORM O-LINE
                   MOVE "R" TO W-TT
                   MOVE 2 TO W-ST
                   PERFORM PUSH-SCOPE
               WHEN CT-TXT = "INVALID"
                   MOVE "INVALID KEY is not supported" TO ER-MSG
                   PERFORM FATAL
               WHEN OTHER
                   CONTINUE
           END-EVALUATE.
      * NOT AT END after the AT END statements of a READ
       ST-NOT-AT-END.
           IF NT-TXT NOT = "AT" AND NT-TXT NOT = "END"
               MOVE "unexpected NOT" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE "N" TO W-STOP
           PERFORM UNTIL W-STOP = "Y"
               IF SC-N = 0
                   MOVE "NOT AT END without READ" TO ER-MSG
                   PERFORM FATAL
               END-IF
               EVALUATE SC-TYP(SC-N)
                   WHEN "R"
                       MOVE "Y" TO W-STOP
                   WHEN "I"
                   WHEN "E"
                   WHEN "S"
                       PERFORM CLOSE-TOP
                   WHEN OTHER
                       MOVE "NOT AT END inside an open statement"
                           TO ER-MSG
                       PERFORM FATAL
               END-EVALUATE
           END-PERFORM
           IF SC-ST(SC-N) NOT = 1
               MOVE "NOT AT END twice" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE 2 TO SC-ST(SC-N)
           SUBTRACT 1 FROM SC-N
           MOVE "}~else~{" TO W-LIT
           PERFORM O-LINE
           ADD 1 TO SC-N
           PERFORM ADVANCE
           IF CT-TXT = "AT"
               PERFORM ADVANCE
           END-IF
           PERFORM ADVANCE.
      *
       ST-WRITE.
           PERFORM ADVANCE
           PERFORM FIND-DATA
           MOVE W-FOUND TO W-DI
           IF D-LVL(W-DI) NOT = 1 OR D-FIL(W-DI) = 0
               MOVE "WRITE needs a record of a file" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE D-FIL(W-DI) TO W-FK
           PERFORM PARSE-OPND
           MOVE R-GRP TO SV-GRP
           IF CT-TXT = "FROM"
               PERFORM ADVANCE
               PERFORM PARSE-OPND
               MOVE R-GRP TO S1-GRP
               MOVE SV-GRP TO R-GRP
               MOVE "G" TO R-CLS
               PERFORM GEN-MOVE
           END-IF
           IF CT-TXT = "AFTER" OR CT-TXT = "BEFORE"
               MOVE "WRITE ADVANCING is not supported" TO ER-MSG
               PERFORM FATAL
           END-IF
           MOVE SV-GRP TO R-GRP
           PERFORM O-START
           MOVE "rt_write(&rt_f[" TO W-LIT
           PERFORM O-W
           MOVE W-FK TO W-NUM
           PERFORM O-N
           MOVE "],~" TO W-LIT
           PERFORM O-W
           PERFORM O-RADR
           MOVE ",~" TO W-LIT
           PERFORM O-W
           PERFORM O-RLEN
           MOVE ");" TO W-LIT
           PERFORM O-W
           PERFORM O-NL
           PERFORM GEN-FSTAT.
