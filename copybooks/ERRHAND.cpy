      *================================================================*
      * ERRHAND.CPY - Gestion des erreurs et codes retour              *
      *================================================================*

      *----------------------------------------------------------------*
      * Codes d'erreur métier                                          *
      *----------------------------------------------------------------*
       01  WS-CODES-ERREUR.
           05  ERR-OK                  PIC X(10) VALUE 'OK        '.
           05  ERR-EMP-INACTIF         PIC X(10) VALUE 'EMP-INACT '.
           05  ERR-SALAIRE-NEG         PIC X(10) VALUE 'SAL-NEG   '.
           05  ERR-SALAIRE-ZERO        PIC X(10) VALUE 'SAL-ZERO  '.
           05  ERR-HEURES-INV          PIC X(10) VALUE 'HRS-INV   '.
           05  ERR-PERIODE-INV         PIC X(10) VALUE 'PER-INV   '.
           05  ERR-TAUX-HORAIRE        PIC X(10) VALUE 'TAUX-INV  '.
           05  ERR-CATEGORIE-FISC      PIC X(10) VALUE 'CATFISC-KO'.
           05  ERR-IBAN-INV            PIC X(10) VALUE 'IBAN-INV  '.
           05  ERR-DOUBLON             PIC X(10) VALUE 'DOUBLON   '.
           05  ERR-VSAM-READ           PIC X(10) VALUE 'VSAM-READ '.
           05  ERR-VSAM-WRITE          PIC X(10) VALUE 'VSAM-WRIT '.
           05  ERR-VSAM-KEY            PIC X(10) VALUE 'VSAM-KEY  '.
           05  ERR-FICHIER-ENTREE      PIC X(10) VALUE 'FIC-ENTREE'.
           05  ERR-FICHIER_SORTIE      PIC X(10) VALUE 'FIC-SORTIE'.
           05  ERR-DEBORDEMENT         PIC X(10) VALUE 'OVERFLOW  '.
           05  ERR-HEURES-SUP-MAX      PIC X(10) VALUE 'HRS-SUP-MX'.

      *----------------------------------------------------------------*
      * Compteurs de traitement                                        *
      *----------------------------------------------------------------*
       01  WS-COMPTEURS.
           05  CNT-LUS                 PIC 9(7) VALUE ZEROS.
           05  CNT-TRAITES             PIC 9(7) VALUE ZEROS.
           05  CNT-ERREURS             PIC 9(7) VALUE ZEROS.
           05  CNT-REJETES             PIC 9(7) VALUE ZEROS.
           05  CNT-INACTIFS            PIC 9(7) VALUE ZEROS.
           05  CNT-VSAM-ECRITS         PIC 9(7) VALUE ZEROS.
           05  CNT-VSAM-MAJ            PIC 9(7) VALUE ZEROS.

      *----------------------------------------------------------------*
      * File d'attente des erreurs (tampon 100 lignes)                 *
      *----------------------------------------------------------------*
       01  WS-LOG-ERREURS.
           05  LOG-NB-ENTREES          PIC 9(3) VALUE ZEROS.
           05  LOG-ENTREE OCCURS 100 TIMES.
               10  LOG-EMP-ID          PIC 9(8).
               10  LOG-CODE-ERR        PIC X(10).
               10  LOG-MESSAGE         PIC X(50).
               10  LOG-PERIODE         PIC X(6).

      *----------------------------------------------------------------*
      * Statuts de fichier COBOL standard                              *
      *----------------------------------------------------------------*
       01  WS-FILE-STATUS.
           05  FS-ENTREE               PIC X(2) VALUE SPACES.
           05  FS-VSAM                 PIC X(2) VALUE SPACES.
           05  FS-RAPPORT              PIC X(2) VALUE SPACES.
           05  FS-LOG                  PIC X(2) VALUE SPACES.
           05  FS-REJET                PIC X(2) VALUE SPACES.

      *----------------------------------------------------------------*
      * Limites métier (paramétrable)                                  *
      *----------------------------------------------------------------*
       01  WS-LIMITES-METIER.
           05  LIM-HEURES-NORM-MAX     PIC 9(3)V99 VALUE 173.33.
           05  LIM-HEURES-SUP-MAX      PIC 9(3)V99 VALUE 220.00.
           05  LIM-SALAIRE-MIN         PIC 9(8)V99 VALUE 00001766.92.
           05  LIM-SALAIRE-MAX         PIC 9(8)V99 VALUE 99999999.99.
           05  LIM-PLAFOND-SS          PIC 9(8)V99 VALUE 00003666.00.
           05  LIM-TAUX-SUP-MAJORATION PIC 9(3)V99 VALUE 025.00.
           05  LIM-MAX-PARTS-FISC      PIC 9(2)V5  VALUE 05.0.
