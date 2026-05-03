       IDENTIFICATION DIVISION.
       PROGRAM-ID.    AMORT001.
       AUTHOR.        AMORTIS-TEAM.
      ******************************************************************
      *  AMORT001 - AMORTIZATION SCHEDULE GENERATOR                    *
      *                                                                *
      *  Builds a level-payment amortization schedule for a fixed-rate *
      *  mortgage and writes one row per scheduled payment to the      *
      *  SCHEDULE-OUT sequential file (LRECL=120). Final payment is    *
      *  adjusted (plug) so the ending balance lands at zero.          *
      *                                                                *
      *  Day count: 30/360 US (Fannie Mae A2-1-02). For ARM loans      *
      *  this program produces the schedule under the *current* rate;  *
      *  reset processing is the responsibility of AMORT006.           *
      *                                                                *
      *  PARM:  loan-no(12) | regen-flag(1)  e.g. '000000123456 Y'     *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LOAN-MASTER ASSIGN TO LOANMST
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS LM-LOAN-NO
               FILE STATUS  IS FS-LOAN-MASTER.

           SELECT SCHED-OUT ASSIGN TO SCHEDOUT
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS  IS FS-SCHED-OUT.

       DATA DIVISION.
       FILE SECTION.
       FD  LOAN-MASTER.
       COPY LOANMAST.

       FD  SCHED-OUT
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS.
       01  SCHED-REC.
           05  SR-LOAN-NO              PIC X(12).
           05  SR-SEQ                  PIC 9(04).
           05  SR-DUE-DATE             PIC 9(08).
           05  SR-BEG-BAL              PIC S9(11)V99 COMP-3.
           05  SR-PMT                  PIC S9(09)V99 COMP-3.
           05  SR-INT                  PIC S9(09)V99 COMP-3.
           05  SR-PRIN                 PIC S9(09)V99 COMP-3.
           05  SR-END-BAL              PIC S9(11)V99 COMP-3.
           05  SR-FILLER               PIC X(60).

       WORKING-STORAGE SECTION.
       COPY RETCODES.

       01  WS-PARM.
           05  WS-PARM-LEN             PIC S9(04) COMP.
           05  WS-PARM-DATA.
               10  WS-PARM-LOAN        PIC X(12).
               10  FILLER              PIC X(01).
               10  WS-PARM-REGEN       PIC X(01).

       01  WS-WORK.
           05  WS-MRATE                PIC S9(03)V9(9) COMP-3.
           05  WS-FACTOR               PIC S9(03)V9(9) COMP-3.
           05  WS-ONE-PLUS-R           PIC S9(03)V9(9) COMP-3.
           05  WS-POW                  PIC S9(09)V9(9) COMP-3.
           05  WS-PMT-CALC             PIC S9(09)V99 COMP-3.
           05  WS-BAL                  PIC S9(11)V99 COMP-3.
           05  WS-INT                  PIC S9(09)V99 COMP-3.
           05  WS-PRIN                 PIC S9(09)V99 COMP-3.
           05  WS-PMT                  PIC S9(09)V99 COMP-3.
           05  WS-I                    PIC S9(04) COMP.
           05  WS-DUE-DATE             PIC 9(08).
           05  WS-DUE-Y                PIC 9(04).
           05  WS-DUE-M                PIC 9(02).
           05  WS-DUE-D                PIC 9(02).
           05  WS-EOF                  PIC X(01) VALUE 'N'.

       PROCEDURE DIVISION.
       0000-MAIN.
           ACCEPT WS-PARM FROM SYSIPT.
           OPEN INPUT  LOAN-MASTER
                OUTPUT SCHED-OUT.

           MOVE WS-PARM-LOAN TO LM-LOAN-NO.
           READ LOAN-MASTER KEY IS LM-LOAN-NO
               INVALID KEY
                   DISPLAY 'AMORT001: LOAN NOT FOUND ' WS-PARM-LOAN
                   MOVE 8 TO RETURN-CODE
                   GO TO 9000-EXIT
           END-READ.

           IF LM-STATUS NOT = 'A'
               DISPLAY 'AMORT001: LOAN NOT ACTIVE - STATUS=' LM-STATUS
               MOVE 4 TO RETURN-CODE
           END-IF.

      *    Monthly periodic rate. NOTE-RATE is annual decimal.
           COMPUTE WS-MRATE = LM-NOTE-RATE / 12.

      *    Compute level monthly payment using standard annuity formula:
      *        M = P * r * (1+r)^n / ((1+r)^n - 1)
      *    For zero-rate loans we degenerate to P / n.
           IF WS-MRATE = 0
               COMPUTE WS-PMT-CALC ROUNDED =
                   LM-CURR-PRIN-BAL / LM-REMAIN-TERM
           ELSE
               COMPUTE WS-ONE-PLUS-R = 1 + WS-MRATE
               COMPUTE WS-POW = WS-ONE-PLUS-R ** LM-REMAIN-TERM
               COMPUTE WS-PMT-CALC ROUNDED =
                   LM-CURR-PRIN-BAL * WS-MRATE * WS-POW
                   / (WS-POW - 1)
           END-IF.

      *    If the loan record carries a stored payment, prefer it; the
      *    computed value is used only on regen requests.
           IF WS-PARM-REGEN = 'Y'
               MOVE WS-PMT-CALC TO WS-PMT
           ELSE
               MOVE LM-PMT-AMT TO WS-PMT
           END-IF.

           MOVE LM-CURR-PRIN-BAL TO WS-BAL.
           MOVE LM-NEXT-DUE-DATE TO WS-DUE-DATE.
           MOVE WS-PARM-LOAN     TO SR-LOAN-NO.

           PERFORM 1000-WRITE-ROW
               VARYING WS-I FROM 1 BY 1
               UNTIL WS-I > LM-REMAIN-TERM.

       9000-EXIT.
           CLOSE LOAN-MASTER SCHED-OUT.
           GOBACK.

       1000-WRITE-ROW.
           MOVE WS-I        TO SR-SEQ.
           MOVE WS-DUE-DATE TO SR-DUE-DATE.
           MOVE WS-BAL      TO SR-BEG-BAL.

      *    Interest = beginning balance * monthly rate (30/360).
           COMPUTE WS-INT ROUNDED = WS-BAL * WS-MRATE.
           COMPUTE WS-PRIN        = WS-PMT - WS-INT.

      *    Final payment plug - clear residual balance to zero.
           IF WS-I = LM-REMAIN-TERM
               MOVE WS-BAL TO WS-PRIN
           END-IF.

           COMPUTE WS-BAL = WS-BAL - WS-PRIN.

           MOVE WS-PMT  TO SR-PMT.
           MOVE WS-INT  TO SR-INT.
           MOVE WS-PRIN TO SR-PRIN.
           MOVE WS-BAL  TO SR-END-BAL.
           WRITE SCHED-REC.

           PERFORM 1100-NEXT-DUE-DATE.

       1100-NEXT-DUE-DATE.
      *    Advance one month. 30/360 schedule -> calendar month bump.
           MOVE WS-DUE-DATE(1:4) TO WS-DUE-Y.
           MOVE WS-DUE-DATE(5:2) TO WS-DUE-M.
           MOVE WS-DUE-DATE(7:2) TO WS-DUE-D.
           ADD 1 TO WS-DUE-M.
           IF WS-DUE-M > 12
               MOVE 1 TO WS-DUE-M
               ADD 1 TO WS-DUE-Y
           END-IF.
      *    Clamp day-of-month to 30 to keep 30/360 alignment.
           IF WS-DUE-D > 30
               MOVE 30 TO WS-DUE-D
           END-IF.
           STRING WS-DUE-Y WS-DUE-M WS-DUE-D
               DELIMITED BY SIZE INTO WS-DUE-DATE.
