       IDENTIFICATION DIVISION.
       PROGRAM-ID. STORES.
      * DIVIDE ... REMAINDER when GIVING overwrites an operand, and
      * unsigned COMP-5: ADD and SUBTRACT wrap around below zero,
      * every other store takes the absolute value
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 Q                        PIC 9(3) VALUE 211.
       01 R                        PIC S9(4)V999.
       01 D                        PIC 99 VALUE 7.
       01 C6 PIC 9(3) COMP-5 VALUE 3.
       01 C7 PIC 9(2) COMP-5 VALUE 3.
       01 BU BINARY-CHAR UNSIGNED VALUE 3.
       01 V  PIC 9 VALUE 4.
       01 SV PIC S9 VALUE -4.
       PROCEDURE DIVISION.
           DIVIDE Q BY 3734 GIVING Q REMAINDER R
           DISPLAY Q " " R
           MOVE 50 TO Q
           DIVIDE D INTO Q GIVING D REMAINDER R
           DISPLAY D " " R
           SUBTRACT 4 FROM C6
           DISPLAY C6
           MOVE 3 TO C6
           SUBTRACT V FROM C6
           DISPLAY C6
           MOVE 3 TO C6
           COMPUTE C6 = C6 - 4
           DISPLAY C6
           MOVE 3 TO C6
           ADD -4 TO C6
           DISPLAY C6
           MOVE 3 TO C6
           ADD SV TO C6
           DISPLAY C6
           MOVE 3 TO C6
           SUBTRACT 4 FROM C6 GIVING C6
           DISPLAY C6
           SUBTRACT 4 FROM C7
           DISPLAY C7
           MOVE 3 TO C7
           COMPUTE C7 = 0 - 739
           DISPLAY C7
           SUBTRACT 4 FROM BU
           DISPLAY BU
           MOVE 3 TO BU
           COMPUTE BU = BU - 4
           DISPLAY BU
           MOVE 3 TO BU
           SUBTRACT V FROM BU
           DISPLAY BU
           MOVE 3 TO C6
           MULTIPLY -2 BY C6
           DISPLAY C6
           STOP RUN.
