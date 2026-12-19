       IDENTIFICATION DIVISION.
       PROGRAM-ID. STRINGS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 A                        PIC X(10) VALUE "HELLO".
       01 B                        PIC X(8) VALUE "WORLD  X".
       01 D                        PIC X(20) VALUE ALL "*".
       01 E                        PIC X(6) VALUE ALL "-".
       01 P                        PIC 99 VALUE 3.
       01 N                        PIC 9(3) VALUE 42.
       01 S                        PIC X(30)
           VALUE "ALPHA,BETA,,GAMMA  DELTA".
       01 R1                       PIC X(6).
       01 R2                       PIC X(6).
       01 R3                       PIC X(6).
       01 R4                       PIC 9(4).
       01 DL1                      PIC X(2).
       01 DL2                      PIC X(2).
       01 C1                       PIC 99.
       01 C2                       PIC 99.
       01 T                        PIC 99 VALUE 0.
       01 Q                        PIC 99 VALUE 1.
       01 CNT                      PIC 9(4) VALUE 0.
       01 CNT2                     PIC 9(4) VALUE 0.
       01 W                        PIC X(20)
           VALUE "AABAACADAA**BB  XY".
       PROCEDURE DIVISION.
           STRING A DELIMITED BY SPACE "-" DELIMITED BY SIZE
                  B DELIMITED BY "X" INTO D
           END-STRING
           DISPLAY "[" D "]"
           STRING A DELIMITED BY SIZE INTO E
               ON OVERFLOW DISPLAY "OVF1"
               NOT ON OVERFLOW DISPLAY "NOOVF1"
           END-STRING
           DISPLAY "[" E "]"
           MOVE ALL "." TO D
           STRING "AB" N "CD" DELIMITED BY SIZE INTO D
               WITH POINTER P
               ON OVERFLOW DISPLAY "OVF2"
           END-STRING
           DISPLAY "[" D "] " P
           MOVE 0 TO P
           STRING "X" DELIMITED BY SIZE INTO D WITH POINTER P
               ON OVERFLOW DISPLAY "OVF3"
               NOT ON OVERFLOW DISPLAY "NOOVF3"
           END-STRING
           MOVE 19 TO P
           STRING "XYZ" DELIMITED BY SIZE INTO D POINTER P
               NOT ON OVERFLOW DISPLAY "NOOVF4"
           END-STRING
           DISPLAY "[" D "] " P
           UNSTRING S DELIMITED BY "," OR ALL SPACE
               INTO R1 DELIMITER IN DL1 COUNT IN C1
                    R2 DELIMITER DL2 COUNT C2
                    R3
               WITH POINTER Q TALLYING IN T
               ON OVERFLOW DISPLAY "UOVF"
           END-UNSTRING
           DISPLAY "[" R1 "][" DL1 "]" C1 "[" R2 "][" DL2 "]" C2
               "[" R3 "] " Q " " T
           UNSTRING S DELIMITED BY "," INTO R1 R2 R3 R4
               NOT ON OVERFLOW DISPLAY "UNOVF"
           END-UNSTRING
           DISPLAY "[" R1 "][" R2 "][" R3 "]" R4
           MOVE "12,345,X" TO S
           UNSTRING S DELIMITED BY "," INTO R4 R1
           DISPLAY R4 "[" R1 "]"
           UNSTRING S DELIMITED BY ALL "Q" INTO R1
           DISPLAY "[" R1 "]"
           INSPECT W TALLYING CNT FOR ALL "AA"
           DISPLAY CNT
           MOVE 0 TO CNT
           INSPECT W TALLYING CNT FOR LEADING "A" CNT2 FOR CHARACTERS
           DISPLAY CNT " " CNT2
           MOVE 0 TO CNT MOVE 0 TO CNT2
           INSPECT W TALLYING CNT FOR ALL "A" BEFORE INITIAL "*"
                              CNT2 FOR ALL "B" AFTER INITIAL "*"
           DISPLAY CNT " " CNT2
           INSPECT W REPLACING ALL "A" BY "x" BEFORE INITIAL "C"
           DISPLAY "[" W "]"
           INSPECT W REPLACING FIRST "A" BY "1"
                               LEADING "x" BY "2"
           DISPLAY "[" W "]"
           INSPECT W REPLACING CHARACTERS BY "#" AFTER INITIAL "*"
           DISPLAY "[" W "]"
           MOVE "HELLO WORLD" TO W
           INSPECT W CONVERTING "LO" TO "01"
           DISPLAY "[" W "]"
           INSPECT W REPLACING ALL SPACE BY ZERO
           DISPLAY "[" W "]"
           MOVE 0 TO CNT
           INSPECT W TALLYING CNT FOR ALL ZERO CHARACTERS
           DISPLAY CNT
           MOVE "AXBXC" TO W
           MOVE 0 TO CNT
           INSPECT W TALLYING CNT FOR ALL "X" REPLACING ALL "X" BY "Y"
           DISPLAY CNT "[" W "]"
           INSPECT W CONVERTING "ABC" TO "abc" AFTER "Y" BEFORE "C"
           DISPLAY "[" W "]"
           STOP RUN.
