//AMORTM01 JOB (ACCT01),'MONTHLY-ESCROW',CLASS=A,MSGCLASS=X,
//             REGION=0M,NOTIFY=&SYSUID
//*****************************************************************
//* AMORTM01 - MONTHLY ESCROW ANALYSIS                            *
//*****************************************************************
//STEP010  EXEC PGM=AMORT005
//STEPLIB  DD DSN=AMORTIS.LOAD,DISP=SHR
//LOANMST  DD DSN=AMORTIS.PROD.LOANMAST,DISP=SHR
//ESCDTL   DD DSN=AMORTIS.PROD.ESCROWDT,DISP=SHR
//ANALOUT  DD DSN=AMORTIS.MONTHLY.ESCANAL(+1),
//            DISP=(NEW,CATLG,DELETE),
//            DCB=(RECFM=FB,LRECL=133,BLKSIZE=0),
//            SPACE=(CYL,(10,5),RLSE)
//SYSOUT   DD SYSOUT=*
