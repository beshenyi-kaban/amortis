       IDENTIFICATION DIVISION.
       PROGRAM-ID.    AMORT007.
       AUTHOR.        AMORTIS-TEAM.
      ******************************************************************
      *  AMORT007 - GL POSTING EXTRACT                                 *
      *                                                                *
      *  Reads AUDIT-IN (output of AMORT002) and projects each posted  *
      *  bucket into one or two balanced journal lines for the         *
      *  corporate GL. Account map is loaded from DB2 table            *
      *  GL_ACCOUNT_MAP keyed by (BUCKET, INVESTOR-CODE).              *
      *                                                                *
      *  Output: GL-OUT sequential file in standard journal format.    *
      *                                                                *
      *  Convention:                                                   *
      *    - Customer payment of interest:                             *
      *         DR Cash-in-clearing   CR Interest income               *
      *    - Customer payment of principal:                            *
      *         DR Cash               CR Loans receivable              *
      *    - Escrow deposit:                                           *
      *         DR Cash               CR Escrow liability              *
      *    - Late charge collected:                                    *
      *         DR Cash               CR Late fee income               *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT AUDIT-IN ASSIGN TO AUDITIN
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS  IS FS-AUDIT.

           SELECT GL-OUT ASSIGN TO GLOUT
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS  IS FS-GL-OUT.

       DATA DIVISION.
       FILE SECTION.
       FD  AUDIT-IN.
       01  AUDIT-IN-REC.
           05  AI-TXN-ID           PIC X(16).
           05  AI-LOAN-NO          PIC X(12).
           05  AI-POST-DATE        PIC 9(08).
           05  AI-BUCKET           PIC X(04).
           05  AI-AMOUNT           PIC S9(11)V99 COMP-3.
           05  AI-NEW-BAL          PIC S9(11)V99 COMP-3.
           05  AI-FILLER           PIC X(40).

       FD  GL-OUT.
       COPY GLJOURN.

       WORKING-STORAGE SECTION.
       COPY RETCODES.

           EXEC SQL INCLUDE SQLCA END-EXEC.

       01  HV.
           05  HV-BUCKET           PIC X(04).
           05  HV-INV-CODE         PIC X(04).
           05  HV-DR-ACCT          PIC X(10).
           05  HV-CR-ACCT          PIC X(10).
           05  HV-COMPANY          PIC X(04).

       01  WS-WORK.
           05  WS-EOF              PIC X(01) VALUE 'N'.
           05  WS-SEQ              PIC 9(09) VALUE 0.
           05  WS-BATCH-ID         PIC X(10).
           05  WS-INV-CODE         PIC X(04) VALUE 'PORT'.
           05  WS-LOOKUP-SQL       PIC X(400).

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  AUDIT-IN
                OUTPUT GL-OUT.

           ACCEPT WS-BATCH-ID FROM DATE YYYYMMDD.

           PERFORM UNTIL WS-EOF = 'Y'
               READ AUDIT-IN
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM 1000-EMIT-JOURNAL
               END-READ
           END-PERFORM.

           CLOSE AUDIT-IN GL-OUT.
           GOBACK.

       1000-EMIT-JOURNAL.
           MOVE AI-BUCKET   TO HV-BUCKET.
           MOVE WS-INV-CODE TO HV-INV-CODE.

      *    Lookup DR/CR account from GL_ACCOUNT_MAP.
           STRING
             "SELECT DR_ACCT, CR_ACCT, COMPANY FROM GL_ACCOUNT_MAP "
             "WHERE BUCKET = '" HV-BUCKET
             "' AND INVESTOR = '" HV-INV-CODE "'"
             DELIMITED BY SIZE INTO WS-LOOKUP-SQL.

           EXEC SQL
               PREPARE STMT FROM :WS-LOOKUP-SQL
           END-EXEC.
           EXEC SQL
               EXECUTE STMT INTO :HV-DR-ACCT, :HV-CR-ACCT, :HV-COMPANY
           END-EXEC.

           IF SQLCODE NOT = 0
               DISPLAY 'AMORT007: GL MAP MISS ' HV-BUCKET ' ' HV-INV-CODE
               EXIT PARAGRAPH
           END-IF.

      *    Debit leg.
           ADD 1 TO WS-SEQ.
           MOVE WS-BATCH-ID  TO GJ-BATCH-ID.
           MOVE WS-SEQ       TO GJ-SEQ-NO.
           MOVE AI-POST-DATE TO GJ-POST-DATE.
           MOVE AI-POST-DATE TO GJ-VALUE-DATE.
           MOVE HV-COMPANY   TO GJ-COMPANY.
           MOVE HV-DR-ACCT   TO GJ-ACCOUNT.
           MOVE 'D'          TO GJ-DR-CR.
           MOVE AI-AMOUNT    TO GJ-AMOUNT.
           MOVE 'USD'        TO GJ-CCY.
           MOVE AI-LOAN-NO   TO GJ-LOAN-NO.
           MOVE AI-TXN-ID    TO GJ-TXN-ID.
           MOVE AI-BUCKET    TO GJ-DESC.
           WRITE GL-JOURNAL-REC.

      *    Credit leg.
           ADD 1 TO WS-SEQ.
           MOVE WS-SEQ      TO GJ-SEQ-NO.
           MOVE HV-CR-ACCT  TO GJ-ACCOUNT.
           MOVE 'C'         TO GJ-DR-CR.
           WRITE GL-JOURNAL-REC.
