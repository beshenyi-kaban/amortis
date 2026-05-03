       IDENTIFICATION DIVISION.
       PROGRAM-ID.    AMORT005.
       AUTHOR.        AMORTIS-TEAM.
      ******************************************************************
      *  AMORT005 - ANNUAL ESCROW ANALYSIS                             *
      *                                                                *
      *  Implements RESPA aggregate-accounting escrow analysis (12     *
      *  CFR 1024.17). For each loan with active escrow, walks the     *
      *  ESCROW-DTL disbursement schedule for the next 12 months,      *
      *  computes the trial balance, and:                              *
      *                                                                *
      *    - If lowest projected balance > cushion -> SURPLUS          *
      *      (refund if > $50, else credit to next year)               *
      *    - If lowest projected balance < 0       -> SHORTAGE         *
      *      (spread over 12 months)                                   *
      *    - Recompute new escrow payment (annual disb / 12 + 1/12     *
      *      shortage spread + cushion adjustment)                     *
      *                                                                *
      *  Outputs analysis statement to ANALYSIS-OUT.                   *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LOAN-MASTER ASSIGN TO LOANMST
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS SEQUENTIAL
               RECORD KEY   IS LM-LOAN-NO
               FILE STATUS  IS FS-LOAN-MASTER.

           SELECT ESCROW-DTL ASSIGN TO ESCDTL
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS ED-KEY
               FILE STATUS  IS FS-ESCROW.

           SELECT ANALYSIS-OUT ASSIGN TO ANALOUT
               ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  LOAN-MASTER.
       COPY LOANMAST.

       FD  ESCROW-DTL.
       01  ESCROW-DTL-FD.
           05  ED-KEY.
               10  ED-LOAN-NO          PIC X(12).
               10  ED-DISB-SEQ         PIC 9(04).
           05  ED-PAYEE-CODE           PIC X(08).
           05  ED-DISB-TYPE            PIC X(02).
           05  ED-ANNUAL-AMT           PIC S9(09)V99 COMP-3.
           05  ED-NEXT-DISB-DATE       PIC 9(08).
           05  ED-FREQ                 PIC X(01).
           05  ED-LAST-DISB-DATE       PIC 9(08).
           05  ED-LAST-DISB-AMT        PIC S9(09)V99 COMP-3.
           05  ED-ACTIVE-FLAG          PIC X(01).
           05  ED-FILLER               PIC X(40).

       FD  ANALYSIS-OUT.
       01  AN-REC                      PIC X(133).

       WORKING-STORAGE SECTION.
       COPY RETCODES.

       01  WS-WORK.
           05  WS-EOF                  PIC X(01) VALUE 'N'.
           05  WS-MONTH-IDX            PIC S9(02) COMP.
           05  WS-PROJ-BAL             PIC S9(09)V99 COMP-3.
           05  WS-LOWEST               PIC S9(09)V99 COMP-3.
           05  WS-MONTHLY-DEPOSIT      PIC S9(07)V99 COMP-3.
           05  WS-ANNUAL-DISB-TOTAL    PIC S9(09)V99 COMP-3.
           05  WS-CUSHION              PIC S9(07)V99 COMP-3.
           05  WS-SHORTAGE             PIC S9(07)V99 COMP-3.
           05  WS-SURPLUS              PIC S9(07)V99 COMP-3.
           05  WS-NEW-ESCROW-PMT       PIC S9(07)V99 COMP-3.
           05  WS-MONTHLY-DISB         OCCURS 12 TIMES
                                       PIC S9(07)V99 COMP-3.

       01  WS-DATE.
           05  WS-START-MM             PIC 9(02).
           05  WS-START-YYYY           PIC 9(04).

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  LOAN-MASTER ESCROW-DTL
                OUTPUT ANALYSIS-OUT.

           PERFORM UNTIL WS-EOF = 'Y'
               READ LOAN-MASTER NEXT
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM 1000-ANALYZE
               END-READ
           END-PERFORM.

           CLOSE LOAN-MASTER ESCROW-DTL ANALYSIS-OUT.
           GOBACK.

       1000-ANALYZE.
           IF LM-STATUS NOT = 'A' OR LM-ESCROW-WAIVED = 'Y'
               EXIT PARAGRAPH
           END-IF.

           MOVE 0 TO WS-ANNUAL-DISB-TOTAL.
           PERFORM VARYING WS-MONTH-IDX FROM 1 BY 1
                   UNTIL WS-MONTH-IDX > 12
               MOVE 0 TO WS-MONTHLY-DISB(WS-MONTH-IDX)
           END-PERFORM.

           PERFORM 2000-LOAD-DISB-SCHEDULE.

      *    Cushion = up to 2 months of disbursements (RESPA max).
           COMPUTE WS-CUSHION =
               WS-ANNUAL-DISB-TOTAL / 12 * LM-ESCROW-CUSHION-MO.

      *    Trial running balance with current monthly deposit.
           COMPUTE WS-MONTHLY-DEPOSIT = WS-ANNUAL-DISB-TOTAL / 12.
           MOVE LM-ESCROW-BAL TO WS-PROJ-BAL.
           MOVE LM-ESCROW-BAL TO WS-LOWEST.

           PERFORM VARYING WS-MONTH-IDX FROM 1 BY 1
                   UNTIL WS-MONTH-IDX > 12
               ADD WS-MONTHLY-DEPOSIT TO WS-PROJ-BAL
               SUBTRACT WS-MONTHLY-DISB(WS-MONTH-IDX)
                   FROM WS-PROJ-BAL
               IF WS-PROJ-BAL < WS-LOWEST
                   MOVE WS-PROJ-BAL TO WS-LOWEST
               END-IF
           END-PERFORM.

           IF WS-LOWEST > WS-CUSHION
               COMPUTE WS-SURPLUS = WS-LOWEST - WS-CUSHION
               MOVE 0 TO WS-SHORTAGE
           ELSE
               COMPUTE WS-SHORTAGE = WS-CUSHION - WS-LOWEST
               MOVE 0 TO WS-SURPLUS
           END-IF.

      *    New monthly escrow payment.
      *    Spread shortage across remaining 11 months of the year per
      *    RESPA; surplus > $50 is refunded separately.
           COMPUTE WS-NEW-ESCROW-PMT =
               WS-MONTHLY-DEPOSIT + (WS-SHORTAGE / 11).

           MOVE WS-NEW-ESCROW-PMT TO LM-ESCROW-PMT.
           REWRITE LOAN-MASTER-REC.

           PERFORM 3000-WRITE-STATEMENT.

      ******************************************************************
      *  Walk ESCROW-DTL records for the loan and bucket the next      *
      *  twelve months of disbursements.                               *
      ******************************************************************
       2000-LOAD-DISB-SCHEDULE.
           MOVE LM-LOAN-NO TO ED-LOAN-NO.
           MOVE 0          TO ED-DISB-SEQ.
           START ESCROW-DTL KEY IS NOT LESS THAN ED-KEY
               INVALID KEY EXIT PARAGRAPH
           END-START.

           PERFORM UNTIL FS-ESCROW NOT = '00'
               READ ESCROW-DTL NEXT
               IF ED-LOAN-NO NOT = LM-LOAN-NO
                   EXIT PERFORM
               END-IF
               IF ED-ACTIVE-FLAG = 'Y'
                   PERFORM 2100-BUCKETIZE
                   ADD ED-ANNUAL-AMT TO WS-ANNUAL-DISB-TOTAL
               END-IF
           END-PERFORM.

       2100-BUCKETIZE.
      *    Place the disbursement in the month bucket of the next
      *    occurrence relative to the analysis start month.
           COMPUTE WS-MONTH-IDX =
               FUNCTION NUMVAL (ED-NEXT-DISB-DATE(5:2))
             - FUNCTION NUMVAL (LM-NEXT-DUE-DATE(5:2))
             + 1.
           IF WS-MONTH-IDX < 1
               ADD 12 TO WS-MONTH-IDX
           END-IF.
           ADD ED-ANNUAL-AMT TO WS-MONTHLY-DISB(WS-MONTH-IDX).

       3000-WRITE-STATEMENT.
           STRING 'LOAN ' LM-LOAN-NO
                  ' NEW-ESC-PMT ' WS-NEW-ESCROW-PMT
                  ' SHORTAGE '    WS-SHORTAGE
                  ' SURPLUS '     WS-SURPLUS
                  DELIMITED BY SIZE INTO AN-REC.
           WRITE AN-REC.
