       IDENTIFICATION DIVISION.
       PROGRAM-ID. STRPK.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 P                        PIC S9(5) COMP-3 VALUE 12.
       01 X                        PIC X(10).
       PROCEDURE DIVISION.
           STRING P DELIMITED BY SIZE INTO X
           STOP RUN.
