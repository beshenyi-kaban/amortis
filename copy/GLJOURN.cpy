      ******************************************************************
      *  GL JOURNAL EXTRACT RECORD - SEQUENTIAL OUTPUT                  *
      *  Consumed by corporate GL via AMORT007.                         *
      ******************************************************************
       01  GL-JOURNAL-REC.
           05  GJ-BATCH-ID             PIC X(10).
           05  GJ-SEQ-NO               PIC 9(09).
           05  GJ-POST-DATE            PIC 9(08).
           05  GJ-VALUE-DATE           PIC 9(08).
           05  GJ-COMPANY              PIC X(04).
           05  GJ-COST-CENTER          PIC X(06).
           05  GJ-ACCOUNT              PIC X(10).
           05  GJ-DR-CR                PIC X(01).
      *      'D' debit, 'C' credit
           05  GJ-AMOUNT               PIC S9(13)V99 COMP-3.
      *      Always positive; sign carried by GJ-DR-CR.
           05  GJ-CCY                  PIC X(03).
           05  GJ-LOAN-NO              PIC X(12).
           05  GJ-TXN-ID               PIC X(16).
           05  GJ-DESC                 PIC X(40).
           05  GJ-FILLER               PIC X(20).
