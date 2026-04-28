      *================================================================*
      * VSAMREC.CPY - VSAM KSDS Record Copybook                       *
      * Enregistrement indexé résultat de paie (clé = EMP-ID + PERIODE)*
      *================================================================*
       01  WS-VSAM-PAIE-RECORD.
           05  VSAM-CLE-PRIMAIRE.
               10  VSAM-EMP-ID         PIC 9(8).
               10  VSAM-PERIODE.
                   15  VSAM-AAAA       PIC 9(4).
                   15  VSAM-MM         PIC 9(2).
           05  VSAM-EMP-NOM            PIC X(30).
           05  VSAM-EMP-PRENOM         PIC X(25).
           05  VSAM-DEPARTEMENT        PIC X(10).
           05  VSAM-SALAIRE-BASE       PIC 9(8)V99   COMP-3.
           05  VSAM-HEURES-NORMALES    PIC 9(3)V99   COMP-3.
           05  VSAM-HEURES-SUP         PIC 9(3)V99   COMP-3.
           05  VSAM-PRIME-ANCIENNETE   PIC 9(6)V99   COMP-3.
           05  VSAM-PRIME-PERFORMANCE  PIC 9(6)V99   COMP-3.
           05  VSAM-INDEMNITES-DIVERS  PIC 9(6)V99   COMP-3.
           05  VSAM-SALAIRE-BRUT       PIC 9(9)V99   COMP-3.
           05  VSAM-COTIS-SS           PIC 9(7)V99   COMP-3.
           05  VSAM-COTIS-RETRAITE     PIC 9(7)V99   COMP-3.
           05  VSAM-COTIS-CHOMAGE      PIC 9(7)V99   COMP-3.
           05  VSAM-COTIS-MUTUELLE     PIC 9(7)V99   COMP-3.
           05  VSAM-TOTAL-COTISATIONS  PIC 9(8)V99   COMP-3.
           05  VSAM-BASE-IMPOSABLE     PIC 9(9)V99   COMP-3.
           05  VSAM-IMPOT-REVENU       PIC 9(8)V99   COMP-3.
           05  VSAM-SALAIRE-NET        PIC 9(9)V99   COMP-3.
           05  VSAM-NET-A-PAYER        PIC 9(9)V99   COMP-3.
           05  VSAM-STATUT-TRAITEMENT  PIC X(2).
               88  VSAM-TRAITE         VALUE 'OK'.
               88  VSAM-ERREUR         VALUE 'ER'.
               88  VSAM-REJETE         VALUE 'RJ'.
           05  VSAM-CODE-ERREUR        PIC X(10).
           05  VSAM-DATE-TRAITEMENT.
               10  VSAM-TR-AAAA        PIC 9(4).
               10  VSAM-TR-MM          PIC 9(2).
               10  VSAM-TR-JJ          PIC 9(2).
           05  VSAM-TRANCHE-IMPOT      PIC 9(2).
           05  VSAM-TAUX-EFFECTIF      PIC 9(3)V99   COMP-3.
           05  FILLER                  PIC X(20).
