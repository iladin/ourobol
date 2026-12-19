       IDENTIFICATION DIVISION.
       PROGRAM-ID. UNSNUM.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 R4                       PIC 9(4).
       01 X                        PIC X(18) VALUE "GAMMA  DELTA".
       01 Y                        PIC X(6) VALUE "12".
       01 Z                        PIC X(6) VALUE "AB".
       01 S                        PIC X(20) VALUE "GAMMA  DELTA,12,AB".
       PROCEDURE DIVISION.
           MOVE X TO R4 DISPLAY "[" R4 "]"
           MOVE Y TO R4 DISPLAY "[" R4 "]"
           MOVE Z TO R4 DISPLAY "[" R4 "]"
           UNSTRING S DELIMITED BY "," INTO R4 DISPLAY "[" R4 "]"
           MOVE "AB,12" TO S
           UNSTRING S DELIMITED BY "," INTO R4 DISPLAY "[" R4 "]"
           MOVE "12AB,12" TO S
           UNSTRING S DELIMITED BY "," INTO R4 DISPLAY "[" R4 "]"
           MOVE "-12,12" TO S
           UNSTRING S DELIMITED BY "," INTO R4 DISPLAY "[" R4 "]"
           MOVE "1 2,12" TO S
           UNSTRING S DELIMITED BY "," INTO R4 DISPLAY "[" R4 "]"
           STOP RUN.
