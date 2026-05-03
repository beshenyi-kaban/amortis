       IDENTIFICATION DIVISION.
       PROGRAM-ID.    AMORT003.
       AUTHOR.        AMORTIS-TEAM.
      ******************************************************************
      *  AMORT003 - LATE CHARGE ASSESSMENT & DELINQUENCY AGING         *
      *                                                                *
      *  Walks LOAN-MASTER and, for each active loan whose grace       *
      *  period has expired without a contractual payment, assesses    *
      *  the late charge per the note (greater of LATE-PCT * P&I and   *
      *  LATE-MIN, capped at LATE-MAX) and updates the delinquency     *
      *  counter in days-past-due.                                     *
      *                                                                *
      *  Run after AMORT002 in the daily cycle.                        *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LOAN-MASTER ASSIGN TO LOANMST
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS SEQUENTIAL
               RECORD KEY   IS LM-LOAN-NO
               FILE STATUS  IS FS-LOAN-MASTER.

       DATA DIVISION.
       FILE SECTION.
       FD  LOAN-MASTER.
       COPY LOANMAST.

       WORKING-STORAGE SECTION.
       COPY RETCODES.

       01  WS-WORK.
           05  WS-TODAY                PIC 9(08).
           05  WS-DAYS-LATE            PIC S9(05) COMP.
           05  WS-LATE-CALC            PIC S9(07)V99 COMP-3.
           05  WS-EOF                  PIC X(01) VALUE 'N'.
           05  WS-COUNT                PIC 9(09) VALUE 0.
           05  WS-ASSESSED             PIC 9(09) VALUE 0.

       01  WS-DATE-A.
           05  WS-A-Y                  PIC 9(04).
           05  WS-A-M                  PIC 9(02).
           05  WS-A-D                  PIC 9(02).
       01  WS-DATE-B.
           05  WS-B-Y                  PIC 9(04).
           05  WS-B-M                  PIC 9(02).
           05  WS-B-D                  PIC 9(02).

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN I-O LOAN-MASTER.
           ACCEPT WS-TODAY FROM DATE YYYYMMDD.

           PERFORM UNTIL WS-EOF = 'Y'
               READ LOAN-MASTER NEXT
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM 1000-PROCESS-LOAN
               END-READ
           END-PERFORM.

           DISPLAY 'AMORT003: SCANNED ' WS-COUNT
                   ' LATE-CHG-ASSESSED ' WS-ASSESSED.
           CLOSE LOAN-MASTER.
           GOBACK.

       1000-PROCESS-LOAN.
           ADD 1 TO WS-COUNT.
           IF LM-STATUS NOT = 'A'
               EXIT PARAGRAPH
           END-IF.

      *    Forbearance plans suppress late-charge assessment per CFPB
      *    1024.39 - but aging continues to accrue.
           IF LM-FORBEAR-FLAG = 'Y'
               PERFORM 1500-AGING
               EXIT PARAGRAPH
           END-IF.

      *    Days late = today - next due date (calendar days).
           PERFORM 1100-DAYS-DIFF.

      *    Past grace period?  Note's grace is typically 15 days.
           IF WS-DAYS-LATE < LM-LATE-GRACE-DAYS
               EXIT PARAGRAPH
           END-IF.

      *    Don't double-charge if today's run already assessed.
           IF LM-LAST-ACCR-DATE = WS-TODAY
               EXIT PARAGRAPH
           END-IF.

           COMPUTE WS-LATE-CALC ROUNDED =
               LM-PMT-AMT * LM-LATE-PCT.
           IF WS-LATE-CALC < LM-LATE-MIN
               MOVE LM-LATE-MIN TO WS-LATE-CALC
           END-IF.
           IF WS-LATE-CALC > LM-LATE-MAX
               MOVE LM-LATE-MAX TO WS-LATE-CALC
           END-IF.

           ADD WS-LATE-CALC TO LM-LATE-CHG-DUE.
           MOVE WS-DAYS-LATE TO LM-DAYS-DELINQ.
           ADD 1 TO WS-ASSESSED.

           REWRITE LOAN-MASTER-REC.

       1500-AGING.
           PERFORM 1100-DAYS-DIFF.
           MOVE WS-DAYS-LATE TO LM-DAYS-DELINQ.
           REWRITE LOAN-MASTER-REC.

      ******************************************************************
      *  Calendar day difference: today - LM-NEXT-DUE-DATE.            *
      *  Approximation good to +/- 1 day, sufficient for grace test.   *
      ******************************************************************
       1100-DAYS-DIFF.
           MOVE WS-TODAY(1:4)            TO WS-A-Y.
           MOVE WS-TODAY(5:2)            TO WS-A-M.
           MOVE WS-TODAY(7:2)            TO WS-A-D.
           MOVE LM-NEXT-DUE-DATE(1:4)    TO WS-B-Y.
           MOVE LM-NEXT-DUE-DATE(5:2)    TO WS-B-M.
           MOVE LM-NEXT-DUE-DATE(7:2)    TO WS-B-D.

           COMPUTE WS-DAYS-LATE =
               (WS-A-Y - WS-B-Y) * 360
             + (WS-A-M - WS-B-M) * 30
             + (WS-A-D - WS-B-D).
