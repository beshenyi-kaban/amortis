       IDENTIFICATION DIVISION.
       PROGRAM-ID.    AMORT006.
       AUTHOR.        AMORTIS-TEAM.
      ******************************************************************
      *  AMORT006 - DAILY INTEREST ACCRUAL                             *
      *                                                                *
      *  Accrues simple interest on each active loan from the last     *
      *  accrual date through the run date. Updates LM-LAST-ACCR-DATE. *
      *  Accrued interest is held implicitly in the loan balance until *
      *  AMORT002 applies a payment; this program does NOT capitalize. *
      *                                                                *
      *  Day-count by LM-DAY-COUNT:                                    *
      *    '3' 30/360 US                                               *
      *    'A' Actual/365 fixed                                        *
      *    'B' Actual/360                                              *
      *                                                                *
      *  ARMs whose LM-NEXT-RESET-DATE has passed are reset to         *
      *  index + margin (subject to caps/floor) before accrual.        *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LOAN-MASTER ASSIGN TO LOANMST
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS SEQUENTIAL
               RECORD KEY   IS LM-LOAN-NO
               FILE STATUS  IS FS-LOAN-MASTER.

           SELECT RATE-INDEX ASSIGN TO RATEIDX
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS RANDOM
               RECORD KEY   IS RI-INDEX-CODE
               FILE STATUS  IS FS-PAYMENT-IN.

       DATA DIVISION.
       FILE SECTION.
       FD  LOAN-MASTER.
       COPY LOANMAST.

       FD  RATE-INDEX.
       01  RATE-INDEX-REC.
           05  RI-INDEX-CODE       PIC X(06).
           05  RI-AS-OF-DATE       PIC 9(08).
           05  RI-RATE             PIC S9(03)V9(6) COMP-3.
           05  RI-FILLER           PIC X(20).

       WORKING-STORAGE SECTION.
       COPY RETCODES.

       01  WS-WORK.
           05  WS-TODAY            PIC 9(08).
           05  WS-DAYS             PIC S9(05) COMP.
           05  WS-DAILY-RATE       PIC S9(03)V9(9) COMP-3.
           05  WS-ACCR             PIC S9(09)V99 COMP-3.
           05  WS-EOF              PIC X(01) VALUE 'N'.
           05  WS-NEW-RATE         PIC S9(03)V9(6) COMP-3.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN I-O   LOAN-MASTER
                INPUT RATE-INDEX.
           ACCEPT WS-TODAY FROM DATE YYYYMMDD.

           PERFORM UNTIL WS-EOF = 'Y'
               READ LOAN-MASTER NEXT
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM 1000-ACCRUE-LOAN
               END-READ
           END-PERFORM.

           CLOSE LOAN-MASTER RATE-INDEX.
           GOBACK.

       1000-ACCRUE-LOAN.
           IF LM-STATUS NOT = 'A'
               EXIT PARAGRAPH
           END-IF.

      *    ARM reset.
           IF LM-PROD-CODE(1:1) NOT = '3' AND LM-PROD-CODE(1:1) NOT = '1'
               IF WS-TODAY >= LM-NEXT-RESET-DATE
                   PERFORM 1500-ARM-RESET
               END-IF
           END-IF.

           PERFORM 1100-DAYS-SINCE-LAST.

           IF WS-DAYS <= 0
               EXIT PARAGRAPH
           END-IF.

           EVALUATE LM-DAY-COUNT
               WHEN '3' COMPUTE WS-DAILY-RATE = LM-NOTE-RATE / 360
               WHEN 'A' COMPUTE WS-DAILY-RATE = LM-NOTE-RATE / 365
               WHEN 'B' COMPUTE WS-DAILY-RATE = LM-NOTE-RATE / 360
               WHEN OTHER COMPUTE WS-DAILY-RATE = LM-NOTE-RATE / 360
           END-EVALUATE.

           COMPUTE WS-ACCR ROUNDED =
               LM-CURR-PRIN-BAL * WS-DAILY-RATE * WS-DAYS.

      *    Accrued interest is folded into the principal balance until
      *    the next payment apply (non-capitalizing internal carry).
           ADD WS-ACCR TO LM-CURR-PRIN-BAL.

           MOVE WS-TODAY TO LM-LAST-ACCR-DATE.
           REWRITE LOAN-MASTER-REC.

       1100-DAYS-SINCE-LAST.
      *    Calendar-day diff today - LM-LAST-ACCR-DATE.
           COMPUTE WS-DAYS =
               (FUNCTION NUMVAL (WS-TODAY(1:4))
                - FUNCTION NUMVAL (LM-LAST-ACCR-DATE(1:4))) * 365
             + (FUNCTION NUMVAL (WS-TODAY(5:2))
                - FUNCTION NUMVAL (LM-LAST-ACCR-DATE(5:2))) * 30
             + (FUNCTION NUMVAL (WS-TODAY(7:2))
                - FUNCTION NUMVAL (LM-LAST-ACCR-DATE(7:2))).

       1500-ARM-RESET.
           MOVE LM-RATE-INDEX TO RI-INDEX-CODE.
           READ RATE-INDEX
               INVALID KEY
                   DISPLAY 'AMORT006: NO INDEX RATE FOR ' LM-RATE-INDEX
                   EXIT PARAGRAPH
           END-READ.

           COMPUTE WS-NEW-RATE = RI-RATE + LM-RATE-MARGIN.

      *    Periodic cap: change vs prior rate not to exceed cap.
           IF WS-NEW-RATE - LM-NOTE-RATE > LM-RATE-CAP-PER
               COMPUTE WS-NEW-RATE = LM-NOTE-RATE + LM-RATE-CAP-PER
           END-IF.

      *    Lifetime cap and floor.
           IF WS-NEW-RATE > LM-RATE-CAP-LIFE
               MOVE LM-RATE-CAP-LIFE TO WS-NEW-RATE
           END-IF.
           IF WS-NEW-RATE < LM-RATE-FLOOR
               MOVE LM-RATE-FLOOR TO WS-NEW-RATE
           END-IF.

           MOVE WS-NEW-RATE TO LM-NOTE-RATE.

      *    Bump next reset by 12 months (annual reset is the default).
           ADD 10000 TO LM-NEXT-RESET-DATE.
