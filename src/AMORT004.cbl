       IDENTIFICATION DIVISION.
       PROGRAM-ID.    AMORT004.
       AUTHOR.        AMORTIS-TEAM.
      ******************************************************************
      *  AMORT004 - PAYOFF QUOTE                                       *
      *                                                                *
      *  Computes a good-through-date payoff figure for a loan.        *
      *                                                                *
      *      payoff = current principal balance                        *
      *             + accrued interest from last-paid date through     *
      *               good-through date (inclusive)                    *
      *             + outstanding late charges and fees                *
      *             - escrow balance (refunded to borrower at payoff)  *
      *                                                                *
      *  Per RESPA 1024.36 the quote must be furnished within 7        *
      *  business days. Quote prints to SYSOUT.                        *
      *                                                                *
      *  PARM:  loan-no(12) | good-through(8 CCYYMMDD)                 *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LOAN-MASTER ASSIGN TO LOANMST
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS RANDOM
               RECORD KEY   IS LM-LOAN-NO
               FILE STATUS  IS FS-LOAN-MASTER.

       DATA DIVISION.
       FILE SECTION.
       FD  LOAN-MASTER.
       COPY LOANMAST.

       WORKING-STORAGE SECTION.
       COPY RETCODES.

       LINKAGE SECTION.
       01  LK-PARM.
           05  LK-LEN              PIC S9(04) COMP.
           05  LK-DATA.
               10  LK-LOAN         PIC X(12).
               10  FILLER          PIC X(01).
               10  LK-GOODTHRU     PIC 9(08).

       WORKING-STORAGE SECTION.
       01  WS-CALC.
           05  WS-DAYS             PIC S9(05) COMP.
           05  WS-DAILY-RATE       PIC S9(03)V9(9) COMP-3.
           05  WS-INT-ACCR         PIC S9(09)V99 COMP-3.
           05  WS-PAYOFF           PIC S9(11)V99 COMP-3.
           05  WS-EDIT             PIC ZZZ,ZZZ,ZZ9.99-.

       PROCEDURE DIVISION USING LK-PARM.
       0000-MAIN.
           OPEN INPUT LOAN-MASTER.
           MOVE LK-LOAN TO LM-LOAN-NO.
           READ LOAN-MASTER
               INVALID KEY
                   DISPLAY 'AMORT004: LOAN NOT FOUND'
                   GO TO 9000-EXIT
           END-READ.

      *    Daily rate per the loan's day-count basis.
           EVALUATE LM-DAY-COUNT
               WHEN '3' COMPUTE WS-DAILY-RATE = LM-NOTE-RATE / 360
               WHEN 'A' COMPUTE WS-DAILY-RATE = LM-NOTE-RATE / 365
               WHEN 'B' COMPUTE WS-DAILY-RATE = LM-NOTE-RATE / 360
           END-EVALUATE.

           PERFORM 1000-DAYS-BETWEEN.

           COMPUTE WS-INT-ACCR ROUNDED =
               LM-CURR-PRIN-BAL * WS-DAILY-RATE * WS-DAYS.

           COMPUTE WS-PAYOFF =
               LM-CURR-PRIN-BAL
             + WS-INT-ACCR
             + LM-LATE-CHG-DUE
             - LM-ESCROW-BAL.

           MOVE WS-PAYOFF TO WS-EDIT.
           DISPLAY 'PAYOFF QUOTE LOAN ' LK-LOAN
                   ' GOOD THROUGH ' LK-GOODTHRU
                   ' AMOUNT $' WS-EDIT.

       9000-EXIT.
           CLOSE LOAN-MASTER.
           GOBACK.

      ******************************************************************
      *  Days from LM-LAST-PAID-DATE through LK-GOODTHRU (inclusive).  *
      *  Uses 30/360 day arithmetic.                                   *
      ******************************************************************
       1000-DAYS-BETWEEN.
           COMPUTE WS-DAYS =
               (FUNCTION NUMVAL (LK-GOODTHRU(1:4))
                - FUNCTION NUMVAL (LM-LAST-PAID-DATE(1:4))) * 360
             + (FUNCTION NUMVAL (LK-GOODTHRU(5:2))
                - FUNCTION NUMVAL (LM-LAST-PAID-DATE(5:2))) * 30
             + (FUNCTION NUMVAL (LK-GOODTHRU(7:2))
                - FUNCTION NUMVAL (LM-LAST-PAID-DATE(7:2))).
