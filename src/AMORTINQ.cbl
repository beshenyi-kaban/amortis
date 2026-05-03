       IDENTIFICATION DIVISION.
       PROGRAM-ID.    AMORTINQ.
       AUTHOR.        AMORTIS-TEAM.
      ******************************************************************
      *  AMORTINQ - CICS LOAN INQUIRY                                  *
      *                                                                *
      *  Pseudo-conversational. BMS map LOANMAP / mapset LOANMSET.     *
      *  Operator keys a 12-digit loan number; we display balances,    *
      *  next due date, and the last five payment audit lines.         *
      ******************************************************************
       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY LOANMAST.
       COPY RETCODES.

       01  MAP-IO.
           05  LOANNOI         PIC X(12).
           05  LOANNOL         PIC S9(4) COMP.
           05  BALOUT          PIC X(15).
           05  NEXTDUEO        PIC X(10).
           05  STATUSO         PIC X(01).
           05  MSGOUT          PIC X(40).

       01  WS-COMM-AREA.
           05  WS-LAST-LOAN    PIC X(12).
           05  WS-USERID       PIC X(08).

       01  WS-RESP             PIC S9(8) COMP.
       01  WS-ABCODE           PIC X(4).

       LINKAGE SECTION.
       01  DFHCOMMAREA         PIC X(20).

       PROCEDURE DIVISION.
       0000-MAIN.
           IF EIBCALEN = 0
               PERFORM 1000-FIRST-TIME
           ELSE
               MOVE DFHCOMMAREA TO WS-COMM-AREA
               PERFORM 2000-PROCESS-INPUT
           END-IF.

           EXEC CICS RETURN
               TRANSID('LINQ')
               COMMAREA(WS-COMM-AREA)
               LENGTH(20)
           END-EXEC.

       1000-FIRST-TIME.
           EXEC CICS SEND MAP('LOANMAP') MAPSET('LOANMSET')
                ERASE END-EXEC.

       2000-PROCESS-INPUT.
           EXEC CICS RECEIVE MAP('LOANMAP') MAPSET('LOANMSET')
                RESP(WS-RESP) END-EXEC.

           IF LOANNOL = 0
               MOVE 'ENTER A LOAN NUMBER' TO MSGOUT
               EXEC CICS SEND MAP('LOANMAP') MAPSET('LOANMSET')
                    DATAONLY END-EXEC
               EXIT PARAGRAPH
           END-IF.

           EXEC CICS READ FILE('LOANMST')
                INTO(LOAN-MASTER-REC)
                RIDFLD(LOANNOI)
                RESP(WS-RESP)
           END-EXEC.

           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'LOAN NOT FOUND' TO MSGOUT
           ELSE
               MOVE LM-CURR-PRIN-BAL  TO BALOUT
               MOVE LM-NEXT-DUE-DATE  TO NEXTDUEO
               MOVE LM-STATUS         TO STATUSO
               MOVE LOANNOI           TO WS-LAST-LOAN
               MOVE SPACES            TO MSGOUT
           END-IF.

           EXEC CICS SEND MAP('LOANMAP') MAPSET('LOANMSET')
                DATAONLY END-EXEC.
