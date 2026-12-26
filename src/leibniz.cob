      * GnuCOBOL. Leibniz series in fixed-point binary arithmetic.
      * Every term is ONE / D truncated to a multiple of 1E-18, the
      * way a COBOL shop would keep money: exact integers, no floats.
      * Terms k = 0 .. ROUNDS (ROUNDS + 1 terms), as in Rust and C.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. LEIBNIZ.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ROUNDS-FILE ASSIGN TO "rounds.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS ROUNDS-STATUS.
       DATA DIVISION.
       FILE SECTION.
       FD  ROUNDS-FILE.
       01  ROUNDS-LINE             PIC X(40).
       WORKING-STORAGE SECTION.
       01  ROUNDS-STATUS           PIC XX.
       01  ROUNDS                  PIC 9(18) COMP-5.
       01  PAIRS                   PIC 9(18) COMP-5.
       01  TAIL                    PIC 9 COMP-5.
       01  D                       PIC 9(18) COMP-5 VALUE 1.
       01  Q                       PIC 9(18) COMP-5.
      * 1 - S is the series: each term 1/D, scaled by ONE and truncated,
      * is added or subtracted in turn. S stays below 0.22 * ONE, so it
      * fits in 18 digits.
       01  S                       PIC 9(18) COMP-5 VALUE 0.
       01  ONE                     PIC 9(18) COMP-5
                                   VALUE 100000000000000000.
       01  PI                      PIC 9V9(17).
       01  PI-OUT                  PIC 9.9(16).
       PROCEDURE DIVISION.
           OPEN INPUT ROUNDS-FILE
           IF ROUNDS-STATUS NOT = "00"
               DISPLAY "open file: rounds.txt" UPON SYSERR
               STOP RUN RETURNING 1
           END-IF
           READ ROUNDS-FILE
               AT END
                   DISPLAY "read file: rounds.txt" UPON SYSERR
                   STOP RUN RETURNING 1
           END-READ
           CLOSE ROUNDS-FILE
           IF FUNCTION TEST-NUMVAL(ROUNDS-LINE) NOT = 0
               DISPLAY "read file: rounds.txt" UPON SYSERR
               STOP RUN RETURNING 1
           END-IF
           COMPUTE ROUNDS = FUNCTION NUMVAL(ROUNDS-LINE)
           DIVIDE ROUNDS BY 2 GIVING PAIRS REMAINDER TAIL

           PERFORM PAIRS TIMES
               ADD 2 TO D
               DIVIDE ONE BY D GIVING Q
               ADD Q TO S
               ADD 2 TO D
               DIVIDE ONE BY D GIVING Q
               SUBTRACT Q FROM S
           END-PERFORM
           IF TAIL = 1
               ADD 2 TO D
               DIVIDE ONE BY D GIVING Q
               ADD Q TO S
           END-IF

           COMPUTE PI = 4 * (ONE - S) / ONE
           MOVE PI TO PI-OUT
           DISPLAY PI-OUT
           STOP RUN.
