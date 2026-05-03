      ******************************************************************
      *  ESCROW DETAIL - DISBURSEMENT SCHEDULE (VSAM KSDS)              *
      *  KEY = ED-LOAN-NO + ED-DISB-SEQ                                 *
      ******************************************************************
       01  ESCROW-DTL-REC.
           05  ED-LOAN-NO              PIC X(12).
           05  ED-DISB-SEQ             PIC 9(04).
           05  ED-PAYEE-CODE           PIC X(08).
           05  ED-DISB-TYPE            PIC X(02).
      *      HZ hazard, FL flood, PM PMI, TX tax, EQ earthquake
           05  ED-ANNUAL-AMT           PIC S9(09)V99 COMP-3.
           05  ED-NEXT-DISB-DATE       PIC 9(08).
           05  ED-FREQ                 PIC X(01).
      *      A annual, S semi, Q quarterly, M monthly
           05  ED-LAST-DISB-DATE       PIC 9(08).
           05  ED-LAST-DISB-AMT        PIC S9(09)V99 COMP-3.
           05  ED-ACTIVE-FLAG          PIC X(01).
           05  ED-FILLER               PIC X(40).
