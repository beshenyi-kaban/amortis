      ******************************************************************
      *  PAYMENT TRANSACTION RECORD - DAILY INPUT FILE                  *
      *  RECFM=FB LRECL=200                                             *
      *  Source: lockbox, ACH, wire, teller, web                        *
      ******************************************************************
       01  PAYMENT-TXN-REC.
           05  PT-TXN-ID               PIC X(16).
           05  PT-LOAN-NO              PIC X(12).
           05  PT-RECV-DATE            PIC 9(08).
      *      Date funds received by servicer (CCYYMMDD).
           05  PT-EFFECTIVE-DATE       PIC 9(08).
      *      Posting effective date - usually = recv date but may be
      *      backdated for ACH per Reg E.
           05  PT-AMOUNT               PIC S9(09)V99 COMP-3.
           05  PT-SOURCE               PIC X(02).
      *      LB lockbox, AC ach, WI wire, TL teller, WB web, IV investor
           05  PT-CHANNEL-REF          PIC X(20).
           05  PT-TXN-TYPE             PIC X(02).
      *      RP regular pmt, CP curtailment, PO payoff, FE fee only,
      *      ES escrow only, RV reversal, NS NSF return
           05  PT-ALLOC-OVERRIDE       PIC X(01).
      *      'Y' = honor PT-ALLOC-* breakdown below; 'N' = waterfall
           05  PT-ALLOC-PRIN           PIC S9(09)V99 COMP-3.
           05  PT-ALLOC-INT            PIC S9(09)V99 COMP-3.
           05  PT-ALLOC-ESCROW         PIC S9(09)V99 COMP-3.
           05  PT-ALLOC-LATE           PIC S9(07)V99 COMP-3.
           05  PT-ALLOC-FEE            PIC S9(07)V99 COMP-3.
           05  PT-REVERSAL-OF          PIC X(16).
           05  PT-NSF-CODE             PIC X(03).
           05  PT-USER-ID              PIC X(08).
           05  PT-FILLER               PIC X(70).
