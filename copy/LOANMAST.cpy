      ******************************************************************
      *  LOAN MASTER RECORD - VSAM KSDS  (KEY = LM-LOAN-NO)             *
      *  RECFM=FB LRECL=400                                             *
      *  Maintained by AMORT002, AMORT003, AMORT005, AMORT006.          *
      ******************************************************************
       01  LOAN-MASTER-REC.
           05  LM-LOAN-NO              PIC X(12).
           05  LM-CUST-NO              PIC X(10).
           05  LM-PROD-CODE            PIC X(04).
      *      30A = 30YR FIXED, 15A = 15YR FIXED, 5A1 = 5/1 ARM, ...
           05  LM-ORIG-AMT             PIC S9(11)V99 COMP-3.
           05  LM-CURR-PRIN-BAL        PIC S9(11)V99 COMP-3.
           05  LM-NOTE-RATE            PIC S9(03)V9(6) COMP-3.
      *      Annual rate, e.g. 0.062500 = 6.25%
           05  LM-ESCROW-BAL           PIC S9(09)V99 COMP-3.
           05  LM-TERM-MONTHS          PIC S9(04) COMP.
           05  LM-REMAIN-TERM          PIC S9(04) COMP.
           05  LM-PMT-AMT              PIC S9(09)V99 COMP-3.
      *      Total scheduled monthly P&I (excludes escrow).
           05  LM-ESCROW-PMT           PIC S9(09)V99 COMP-3.
           05  LM-NEXT-DUE-DATE        PIC 9(08).
      *      CCYYMMDD - next contractual due date.
           05  LM-LAST-PAID-DATE       PIC 9(08).
           05  LM-LAST-ACCR-DATE       PIC 9(08).
           05  LM-DAYS-DELINQ          PIC S9(04) COMP.
           05  LM-DAY-COUNT            PIC X(01).
      *      '3' = 30/360, 'A' = ACT/365, 'B' = ACT/360
           05  LM-PMT-FREQ             PIC X(01).
      *      'M' MONTHLY, 'B' BIWEEKLY, 'S' SEMI
           05  LM-LATE-GRACE-DAYS      PIC S9(03) COMP.
           05  LM-LATE-PCT             PIC S9(01)V9(4) COMP-3.
           05  LM-LATE-MIN             PIC S9(05)V99 COMP-3.
           05  LM-LATE-MAX             PIC S9(05)V99 COMP-3.
           05  LM-ESCROW-CUSHION-MO    PIC S9(02) COMP.
      *      Months of cushion (RESPA max = 2).
           05  LM-INV-CODE             PIC X(04).
      *      Investor/owner code (FNMA, FHLMC, GNMA, PORT...)
           05  LM-STATUS               PIC X(01).
      *      'A' active, 'P' paid-off, 'F' foreclosure, 'C' charge-off
           05  LM-FIRST-PMT-DATE       PIC 9(08).
           05  LM-MATURITY-DATE        PIC 9(08).
           05  LM-RATE-INDEX           PIC X(06).
           05  LM-RATE-MARGIN          PIC S9(03)V9(6) COMP-3.
           05  LM-RATE-CAP-LIFE        PIC S9(03)V9(6) COMP-3.
           05  LM-RATE-CAP-PER         PIC S9(03)V9(6) COMP-3.
           05  LM-RATE-FLOOR           PIC S9(03)V9(6) COMP-3.
           05  LM-NEXT-RESET-DATE      PIC 9(08).
           05  LM-YTD-INT-PAID         PIC S9(09)V99 COMP-3.
           05  LM-YTD-PRIN-PAID        PIC S9(11)V99 COMP-3.
           05  LM-LIFETIME-INT         PIC S9(11)V99 COMP-3.
           05  LM-UNAPPL-FUNDS         PIC S9(09)V99 COMP-3.
           05  LM-LATE-CHG-DUE         PIC S9(07)V99 COMP-3.
           05  LM-FORBEAR-FLAG         PIC X(01).
           05  LM-BANKRUPTCY-FLAG      PIC X(01).
           05  LM-ESCROW-WAIVED        PIC X(01).
           05  LM-FILLER               PIC X(58).
