//GENDATA  JOB (ACCT001),'GENERATION DONNEES TEST',
//         CLASS=A,MSGCLASS=X,MSGLEVEL=(1,1),
//         NOTIFY=&SYSUID,REGION=0M
//*================================================================*
//* JCL pour générer les données de test (12 000 enregistrements)  *
//*================================================================*
//STEP010  EXEC IGYWCL,
//         PARM.COBOL='APOST,RENT'
//COBOL.SYSLIB  DD DSN=SYS.PAIE.COPYLIB,DISP=SHR
//COBOL.SYSIN   DD DSN=SYS.PAIE.SRC(GENDATAP),DISP=SHR
//LKED.SYSLMOD  DD DSN=SYS.PAIE.LOADLIB(GENDATAP),DISP=SHR

//STEP020  EXEC PGM=GENDATAP,
//         COND=(8,LT,STEP010)
//STEPLIB  DD DSN=SYS.PAIE.LOADLIB,DISP=SHR
//EMPOUTPT DD DSN=SYS.PAIE.EMPINPUT(202604),
//            DISP=(NEW,CATLG,DELETE),
//            UNIT=SYSDA,SPACE=(CYL,(30,10),RLSE),
//            DCB=(RECFM=FB,LRECL=250,BLKSIZE=27500)
//SYSOUT   DD SYSOUT=*
