      * GnuCOBOL. Leibniz series in fixed-point binary arithmetic.
      * Every term is 1 / D cut off after 17 decimals, the way a COBOL
      * shop would keep money: exact scaled integers, no floats.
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
       01  TERM                    PIC V9(17) COMP-5.
      * The running sum starts at the first term and never exceeds it,
      * so one digit before the decimal point is enough.
       01  TOTAL                   PIC 9V9(17) COMP-5 VALUE 1.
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
               COMPUTE TERM = 1 / D
               SUBTRACT TERM FROM TOTAL
               ADD 2 TO D
               COMPUTE TERM = 1 / D
               ADD TERM TO TOTAL
           END-PERFORM
           IF TAIL = 1
               ADD 2 TO D
               COMPUTE TERM = 1 / D
               SUBTRACT TERM FROM TOTAL
           END-IF

           COMPUTE PI = 4 * TOTAL
           MOVE PI TO PI-OUT
           DISPLAY PI-OUT
           STOP RUN.
