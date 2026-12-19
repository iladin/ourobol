       IDENTIFICATION DIVISION.
       PROGRAM-ID. QDIGITS.
      * Two quotients line up digit for digit, as GnuCOBOL's do.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 X        PIC 9(7)      VALUE 2847816.
       01 Y        PIC S9(7)     VALUE 0.
       01 Z        PIC S9(3)V9(6) VALUE 0.
       01 W        PIC S9(9)V99  VALUE 0.
       PROCEDURE DIVISION.
           COMPUTE X = 944 / 7 - X / 7.
           DISPLAY X.
           COMPUTE Y = 1 / 3 + 2 / 3 - 1.
           DISPLAY Y.
           COMPUTE Y = 100000 / 3 * 3.
           DISPLAY Y.
           COMPUTE Z = 22 / 7 - 1 / 7000.
           DISPLAY Z.
           COMPUTE W = 123456789 / 9 + 1 / 9.
           DISPLAY W.
           COMPUTE Y = -5000000 / 7 + 4 / 7.
           DISPLAY Y.
           GOBACK.
