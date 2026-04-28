//PAIEJOB  JOB (ACCT001),'TRAITEMENT PAIE',
//         CLASS=A,MSGCLASS=X,MSGLEVEL=(1,1),
//         NOTIFY=&SYSUID,REGION=0M,
//         TIME=1440
//*================================================================*
//* JOB : PAIEJOB - Traitement mensuel de la paie                  *
//* Description : Compile, link et exécute le batch de paie        *
//*               Gère +10 000 enregistrements employés            *
//* Soumission  : 1 fois par mois (fin de mois)                    *
//*================================================================*

//*================================================================*
//* ÉTAPE 1 : COMPILATION DU PROGRAMME PRINCIPAL PAIEPROC          *
//*================================================================*
//STEP010  EXEC IGYWCL,
//         PARM.COBOL='APOST,RENT,RMODE(ANY),LIST,MAP,XREF',
//         REGION.COBOL=0M
//COBOL.SYSLIB  DD DSN=SYS.PAIE.COPYLIB,DISP=SHR
//              DD DSN=SYS.COBLIB,DISP=SHR
//COBOL.SYSIN   DD DSN=SYS.PAIE.SRC(PAIEPROC),DISP=SHR
//LKED.SYSLMOD  DD DSN=SYS.PAIE.LOADLIB(PAIEPROC),
//              DISP=SHR

//*================================================================*
//* ÉTAPE 2 : COMPILATION DU SOUS-PROGRAMME CALCSALR               *
//*================================================================*
//STEP020  EXEC IGYWCL,
//         PARM.COBOL='APOST,RENT,RMODE(ANY)',
//         REGION.COBOL=0M,
//         COND=(8,LT,STEP010)
//COBOL.SYSLIB  DD DSN=SYS.PAIE.COPYLIB,DISP=SHR
//COBOL.SYSIN   DD DSN=SYS.PAIE.SRC(CALCSALR),DISP=SHR
//LKED.SYSLMOD  DD DSN=SYS.PAIE.LOADLIB(CALCSALR),
//              DISP=SHR

//*================================================================*
//* ÉTAPE 3 : COMPILATION DU SOUS-PROGRAMME RAPPORT                *
//*================================================================*
//STEP030  EXEC IGYWCL,
//         PARM.COBOL='APOST,RENT,RMODE(ANY)',
//         REGION.COBOL=0M,
//         COND=(8,LT,STEP010)
//COBOL.SYSLIB  DD DSN=SYS.PAIE.COPYLIB,DISP=SHR
//COBOL.SYSIN   DD DSN=SYS.PAIE.SRC(PAIERAPT),DISP=SHR
//LKED.SYSLMOD  DD DSN=SYS.PAIE.LOADLIB(PAIERAPT),
//              DISP=SHR

//*================================================================*
//* ÉTAPE 4 : SORT/TRI du fichier d'entrée par EMP-ID               *
//*================================================================*
//STEP040  EXEC PGM=SORT,
//         PARM='CORE=MAX',
//         COND=(8,LT,STEP010)
//SORTIN   DD DSN=SYS.PAIE.EMPINPUT(&PERIODE),
//            DISP=SHR
//SORTOUT  DD DSN=&&EMPSORTE,
//            DISP=(NEW,PASS,DELETE),
//            UNIT=SYSDA,SPACE=(CYL,(50,10),RLSE),
//            DCB=(RECFM=FB,LRECL=250,BLKSIZE=27500)
//SYSIN    DD *
  SORT FIELDS=(1,8,CH,A)
  OPTION EQUALS
/*
//SYSOUT   DD SYSOUT=*
//SYSPRINT DD SYSOUT=*

//*================================================================*
//* ÉTAPE 5 : VÉRIFICATION DOUBLONS (IDCAMS REPRO vers VSAM vide)  *
//*================================================================*
//STEP050  EXEC PGM=IDCAMS,
//         COND=(8,LT,STEP040)
//SYSPRINT DD SYSOUT=*
//SYSIN    DD *
  DELETE SYS.PAIE.VSAM.PAIE -
         CLUSTER PURGE
  SET MAXCC = 0

  DEFINE CLUSTER                              -
    (NAME(SYS.PAIE.VSAM.PAIE)                -
     INDEXED                                  -
     KEYS(14 0)                               -
     RECORDSIZE(200 200)                      -
     SHAREOPTIONS(2 3)                        -
     VOLUMES(PAIEVL)                          -
     CYLINDERS(100 20))                       -
  DATA                                        -
    (NAME(SYS.PAIE.VSAM.PAIE.DATA)           -
     CONTROLINTERVALSIZE(4096))               -
  INDEX                                       -
    (NAME(SYS.PAIE.VSAM.PAIE.INDEX))
/*

//*================================================================*
//* ÉTAPE 6 : EXÉCUTION DU TRAITEMENT PRINCIPAL                    *
//*================================================================*
//STEP060  EXEC PGM=PAIEPROC,
//         REGION=0M,
//         COND=(8,LT,STEP050)
//STEPLIB  DD DSN=SYS.PAIE.LOADLIB,DISP=SHR
//EMPINPUT DD DSN=&&EMPSORTE,DISP=(OLD,DELETE,DELETE)
//PAIEVSAM DD DSN=SYS.PAIE.VSAM.PAIE,DISP=SHR
//PAIERAPT DD DSN=SYS.PAIE.RAPPORT(&PERIODE),
//            DISP=(NEW,CATLG,DELETE),
//            UNIT=SYSDA,SPACE=(CYL,(5,2),RLSE),
//            DCB=(RECFM=VB,LRECL=137,BLKSIZE=13700)
//PAIELOG  DD DSN=SYS.PAIE.LOG(&PERIODE),
//            DISP=(NEW,CATLG,DELETE),
//            UNIT=SYSDA,SPACE=(CYL,(2,1),RLSE),
//            DCB=(RECFM=VB,LRECL=154,BLKSIZE=15400)
//PAIEREJ  DD DSN=SYS.PAIE.REJETS(&PERIODE),
//            DISP=(NEW,CATLG,DELETE),
//            UNIT=SYSDA,SPACE=(TRK,(10,5),RLSE),
//            DCB=(RECFM=FB,LRECL=250,BLKSIZE=27500)
//SYSOUT   DD SYSOUT=*
//SYSPRINT DD SYSOUT=*

//*================================================================*
//* ÉTAPE 7 : IMPRESSION DU RAPPORT VIA SPOOL                      *
//*================================================================*
//STEP070  EXEC PGM=IEBGENER,
//         COND=(8,LT,STEP060)
//SYSPRINT DD SYSOUT=*
//SYSIN    DD DUMMY
//SYSUT1   DD DSN=SYS.PAIE.RAPPORT(&PERIODE),DISP=SHR
//SYSUT2   DD SYSOUT=(A,INTRDR),
//            DCB=(RECFM=VB,LRECL=137)

//*================================================================*
//* ÉTAPE 8 : ARCHIVAGE DES RÉSULTATS VSAM (EXPORT SÉQUENTIEL)     *
//*================================================================*
//STEP080  EXEC PGM=IDCAMS,
//         COND=(8,LT,STEP060)
//SYSPRINT DD SYSOUT=*
//ARCHIVE  DD DSN=SYS.PAIE.ARCH.VSAM(&PERIODE),
//            DISP=(NEW,CATLG,DELETE),
//            UNIT=TAPE,
//            DCB=(RECFM=VB,LRECL=204,BLKSIZE=32760)
//SYSIN    DD *
  REPRO INDATASET(SYS.PAIE.VSAM.PAIE)    -
        OUTFILE(ARCHIVE)
/*

//*================================================================*
//* FIN DU JOB                                                      *
//*================================================================*
