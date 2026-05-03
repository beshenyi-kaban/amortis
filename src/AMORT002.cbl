       IDENTIFICATION DIVISION.
       PROGRAM-ID.    AMORT002.
       AUTHOR.        AMORTIS-TEAM.
      ******************************************************************
      *  AMORT002 - DAILY PAYMENT POSTING                              *
      *                                                                *
      *  Reads PAYMENT-IN sequential file (sorted by loan no) and      *
      *  applies each transaction to LOAN-MASTER following the         *
      *  contractual waterfall:                                        *
      *                                                                *
      *      1) Outstanding fees                                       *
      *      2) Late charges                                           *
      *      3) Accrued interest                                       *
      *      4) Scheduled principal                                    *
      *      5) Escrow                                                 *
      *      6) Curtailment (extra principal)                          *
      *                                                                *
      *  Reversal (RV) and NSF (NS) transactions back out a previously *
      *  posted payment by TXN-ID.                                     *
      *                                                                *
      *  Output: AUDIT-OUT (one row per applied bucket) for AMORT007.  *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LOAN-MASTER ASSIGN TO LOANMST
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS LM-LOAN-NO
               FILE STATUS  IS FS-LOAN-MASTER.

           SELECT PAYMENT-IN ASSIGN TO PAYIN
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS  IS FS-PAYMENT-IN.

           SELECT AUDIT-OUT ASSIGN TO AUDITOUT
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS  IS FS-AUDIT.

       DATA DIVISION.
       FILE SECTION.
       FD  LOAN-MASTER.
       COPY LOANMAST.

       FD  PAYMENT-IN
           RECORDING MODE IS F.
       COPY PAYTXN.

       FD  AUDIT-OUT
           RECORDING MODE IS F.
       01  AUDIT-REC.
           05  AU-TXN-ID               PIC X(16).
           05  AU-LOAN-NO              PIC X(12).
           05  AU-POST-DATE            PIC 9(08).
           05  AU-BUCKET               PIC X(04).
           05  AU-AMOUNT               PIC S9(11)V99 COMP-3.
           05  AU-NEW-BAL              PIC S9(11)V99 COMP-3.
           05  AU-FILLER               PIC X(40).

       WORKING-STORAGE SECTION.
       COPY RETCODES.

       01  WS-WORK.
           05  WS-AVAIL                PIC S9(09)V99 COMP-3.
           05  WS-APPLY                PIC S9(09)V99 COMP-3.
           05  WS-INT-DUE              PIC S9(09)V99 COMP-3.
           05  WS-PRIN-DUE             PIC S9(09)V99 COMP-3.
           05  WS-ESC-DUE              PIC S9(09)V99 COMP-3.
           05  WS-FEE-DUE              PIC S9(07)V99 COMP-3.
           05  WS-EOF                  PIC X(01) VALUE 'N'.
           05  WS-COUNT                PIC 9(09) VALUE 0.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN I-O   LOAN-MASTER
                INPUT PAYMENT-IN
                OUTPUT AUDIT-OUT.

           PERFORM UNTIL WS-EOF = 'Y'
               READ PAYMENT-IN
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM 1000-PROCESS-TXN
               END-READ
           END-PERFORM.

           DISPLAY 'AMORT002: PROCESSED ' WS-COUNT ' TXNS'.
           CLOSE LOAN-MASTER PAYMENT-IN AUDIT-OUT.
           GOBACK.

       1000-PROCESS-TXN.
           ADD 1 TO WS-COUNT.
           MOVE PT-LOAN-NO TO LM-LOAN-NO.
           READ LOAN-MASTER
               INVALID KEY
                   DISPLAY 'AMORT002: LOAN NOT FOUND ' PT-LOAN-NO
                   GO TO 1000-EXIT
           END-READ.

           EVALUATE PT-TXN-TYPE
               WHEN 'RP'  PERFORM 2000-APPLY-REGULAR
               WHEN 'CP'  PERFORM 2100-APPLY-CURTAIL
               WHEN 'ES'  PERFORM 2200-APPLY-ESCROW
               WHEN 'FE'  PERFORM 2300-APPLY-FEE
               WHEN 'PO'  PERFORM 2400-APPLY-PAYOFF
               WHEN 'RV'  PERFORM 2500-REVERSE
               WHEN 'NS'  PERFORM 2500-REVERSE
           END-EVALUATE.

           REWRITE LOAN-MASTER-REC.
       1000-EXIT.
           EXIT.

      ******************************************************************
      *  REGULAR PAYMENT - WATERFALL                                   *
      ******************************************************************
       2000-APPLY-REGULAR.
           MOVE PT-AMOUNT       TO WS-AVAIL.

      *    Determine outstanding buckets.
           MOVE LM-LATE-CHG-DUE TO WS-FEE-DUE.
           MOVE LM-PMT-AMT      TO WS-PRIN-DUE.
           COMPUTE WS-INT-DUE   = LM-CURR-PRIN-BAL * (LM-NOTE-RATE / 12).
           MOVE LM-ESCROW-PMT   TO WS-ESC-DUE.

      *    1) Fees first.
           IF WS-AVAIL > 0 AND WS-FEE-DUE > 0
               IF WS-AVAIL >= WS-FEE-DUE
                   MOVE WS-FEE-DUE TO WS-APPLY
               ELSE
                   MOVE WS-AVAIL TO WS-APPLY
               END-IF
               SUBTRACT WS-APPLY FROM WS-AVAIL
               SUBTRACT WS-APPLY FROM LM-LATE-CHG-DUE
               PERFORM 9100-AUDIT-FEE
           END-IF.

      *    2) Interest.
           IF WS-AVAIL > 0
               IF WS-AVAIL >= WS-INT-DUE
                   MOVE WS-INT-DUE TO WS-APPLY
               ELSE
                   MOVE WS-AVAIL TO WS-APPLY
               END-IF
               SUBTRACT WS-APPLY FROM WS-AVAIL
               ADD WS-APPLY TO LM-YTD-INT-PAID
               ADD WS-APPLY TO LM-LIFETIME-INT
               PERFORM 9100-AUDIT-INT
           END-IF.

      *    3) Scheduled principal.
           IF WS-AVAIL > 0
               COMPUTE WS-PRIN-DUE = LM-PMT-AMT - WS-INT-DUE
               IF WS-AVAIL >= WS-PRIN-DUE
                   MOVE WS-PRIN-DUE TO WS-APPLY
               ELSE
                   MOVE WS-AVAIL TO WS-APPLY
               END-IF
               SUBTRACT WS-APPLY FROM WS-AVAIL
               SUBTRACT WS-APPLY FROM LM-CURR-PRIN-BAL
               ADD WS-APPLY TO LM-YTD-PRIN-PAID
               PERFORM 9100-AUDIT-PRIN
           END-IF.

      *    4) Escrow.
           IF WS-AVAIL > 0 AND LM-ESCROW-WAIVED NOT = 'Y'
               IF WS-AVAIL >= WS-ESC-DUE
                   MOVE WS-ESC-DUE TO WS-APPLY
               ELSE
                   MOVE WS-AVAIL TO WS-APPLY
               END-IF
               SUBTRACT WS-APPLY FROM WS-AVAIL
               ADD WS-APPLY TO LM-ESCROW-BAL
               PERFORM 9100-AUDIT-ESC
           END-IF.

      *    5) Anything left -> curtailment (additional principal).
           IF WS-AVAIL > 0
               SUBTRACT WS-AVAIL FROM LM-CURR-PRIN-BAL
               MOVE WS-AVAIL TO WS-APPLY
               PERFORM 9100-AUDIT-CURT
               MOVE 0 TO WS-AVAIL
           END-IF.

      *    Advance next due date if a full payment landed.
           IF PT-AMOUNT >= LM-PMT-AMT
               PERFORM 3000-ADVANCE-DUE-DATE
           END-IF.

           MOVE PT-EFFECTIVE-DATE TO LM-LAST-PAID-DATE.

       2100-APPLY-CURTAIL.
           SUBTRACT PT-AMOUNT FROM LM-CURR-PRIN-BAL.
           MOVE PT-AMOUNT TO WS-APPLY.
           PERFORM 9100-AUDIT-CURT.

       2200-APPLY-ESCROW.
           ADD PT-AMOUNT TO LM-ESCROW-BAL.
           MOVE PT-AMOUNT TO WS-APPLY.
           PERFORM 9100-AUDIT-ESC.

       2300-APPLY-FEE.
           SUBTRACT PT-AMOUNT FROM LM-LATE-CHG-DUE.
           MOVE PT-AMOUNT TO WS-APPLY.
           PERFORM 9100-AUDIT-FEE.

       2400-APPLY-PAYOFF.
      *    Caller must have run AMORT004 to obtain quote; we trust the
      *    incoming amount and zero the balance.
           MOVE 0 TO LM-CURR-PRIN-BAL.
           MOVE 0 TO LM-LATE-CHG-DUE.
           MOVE 'P' TO LM-STATUS.
           MOVE PT-AMOUNT TO WS-APPLY.
           PERFORM 9100-AUDIT-PRIN.

       2500-REVERSE.
      *    Reversal/NSF: undo a prior posting. The reversing record's
      *    PT-AMOUNT is the original posted amount; we add it back to
      *    principal and zero out related buckets.
           ADD PT-AMOUNT TO LM-CURR-PRIN-BAL.
           SUBTRACT PT-AMOUNT FROM LM-YTD-PRIN-PAID.
           MOVE PT-AMOUNT TO WS-APPLY.
           PERFORM 9100-AUDIT-PRIN.

       3000-ADVANCE-DUE-DATE.
      *    Roll LM-NEXT-DUE-DATE forward by one month (calendar month).
           MOVE LM-NEXT-DUE-DATE(1:4) TO LM-NEXT-DUE-DATE(1:4)
           IF LM-NEXT-DUE-DATE(5:2) = '12'
               COMPUTE LM-NEXT-DUE-DATE(1:4) =
                   FUNCTION NUMVAL (LM-NEXT-DUE-DATE(1:4)) + 1
               MOVE '01' TO LM-NEXT-DUE-DATE(5:2)
           ELSE
               COMPUTE LM-NEXT-DUE-DATE(5:2) =
                   FUNCTION NUMVAL (LM-NEXT-DUE-DATE(5:2)) + 1
           END-IF.

       9100-AUDIT-FEE.
           MOVE 'FEE ' TO AU-BUCKET.  PERFORM 9900-AUDIT-WRITE.
       9100-AUDIT-INT.
           MOVE 'INT ' TO AU-BUCKET.  PERFORM 9900-AUDIT-WRITE.
       9100-AUDIT-PRIN.
           MOVE 'PRIN' TO AU-BUCKET.  PERFORM 9900-AUDIT-WRITE.
       9100-AUDIT-ESC.
           MOVE 'ESC ' TO AU-BUCKET.  PERFORM 9900-AUDIT-WRITE.
       9100-AUDIT-CURT.
           MOVE 'CURT' TO AU-BUCKET.  PERFORM 9900-AUDIT-WRITE.

       9900-AUDIT-WRITE.
           MOVE PT-TXN-ID         TO AU-TXN-ID.
           MOVE PT-LOAN-NO        TO AU-LOAN-NO.
           MOVE PT-EFFECTIVE-DATE TO AU-POST-DATE.
           MOVE WS-APPLY          TO AU-AMOUNT.
           MOVE LM-CURR-PRIN-BAL  TO AU-NEW-BAL.
           WRITE AUDIT-REC.
