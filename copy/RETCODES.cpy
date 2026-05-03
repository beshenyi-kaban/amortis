      ******************************************************************
      *  STANDARD RETURN CODES                                          *
      ******************************************************************
       01  WS-RETURN-CODES.
           05  RC-OK                   PIC S9(04) COMP VALUE 0.
           05  RC-WARN                 PIC S9(04) COMP VALUE 4.
           05  RC-DATA-ERR             PIC S9(04) COMP VALUE 8.
           05  RC-ABEND                PIC S9(04) COMP VALUE 12.

       01  WS-FILE-STATUS.
           05  FS-LOAN-MASTER          PIC X(02).
           05  FS-PAYMENT-IN           PIC X(02).
           05  FS-ESCROW               PIC X(02).
           05  FS-GL-OUT               PIC X(02).
           05  FS-SCHED-OUT            PIC X(02).
           05  FS-AUDIT                PIC X(02).
