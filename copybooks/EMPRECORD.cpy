      *================================================================*
      * EMPRECORD.CPY - Employee Record Copybook                       *
      * Enregistrement employé pour fichier séquentiel d'entrée        *
      * Longueur fixe : 250 octets                                     *
      *================================================================*
       01  WS-EMPLOYEE-RECORD.
           05  EMP-ID                  PIC 9(8).
           05  EMP-NOM                 PIC X(30).
           05  EMP-PRENOM              PIC X(25).
           05  EMP-MATRICULE           PIC X(12).
           05  EMP-DEPARTEMENT         PIC X(10).
           05  EMP-POSTE               PIC X(20).
           05  EMP-DATE-EMBAUCHE.
               10  EMP-EMBAUCHE-AAAA   PIC 9(4).
               10  EMP-EMBAUCHE-MM     PIC 9(2).
               10  EMP-EMBAUCHE-JJ     PIC 9(2).
           05  EMP-SALAIRE-BASE        PIC 9(8)V99.
           05  EMP-TAUX-HORAIRE        PIC 9(5)V99.
           05  EMP-HEURES-NORMALES     PIC 9(3)V99.
           05  EMP-HEURES-SUP          PIC 9(3)V99.
           05  EMP-STATUT              PIC X(1).
               88  EMP-ACTIF           VALUE 'A'.
               88  EMP-INACTIF         VALUE 'I'.
               88  EMP-SUSPENDU        VALUE 'S'.
           05  EMP-TYPE-CONTRAT        PIC X(3).
               88  EMP-CDI             VALUE 'CDI'.
               88  EMP-CDD             VALUE 'CDD'.
               88  EMP-STG             VALUE 'STG'.
           05  EMP-CATEGORIE-FISCALE   PIC 9(2).
           05  EMP-NB-PARTS-FISCALES   PIC 9(2)V5.
           05  EMP-MUTUELLE-CODE       PIC X(5).
           05  EMP-MUTUELLE-TAUX       PIC 9(2)V99.
           05  EMP-RETRAITE-COMPL      PIC 9(2)V99.
           05  EMP-ANCIENNETE-ANS      PIC 9(3).
           05  EMP-PRIME-ANCIENNETE    PIC 9(6)V99.
           05  EMP-ZONE-GEO            PIC X(3).
           05  EMP-IBAN                PIC X(34).
           05  EMP-PERIODE-PAIE.
               10  EMP-PAIE-AAAA       PIC 9(4).
               10  EMP-PAIE-MM         PIC 9(2).
           05  FILLER                  PIC X(5).
