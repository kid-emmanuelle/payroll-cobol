      *================================================================*
      * PAIEPROC.CBL - Programme Principal de Traitement de Paie      *
      * Auteur      : Système Paie COBOL v2.0                         *
      * Date        : 2026-04-28                                       *
      * Description : Traitement batch de paie pour +10 000 employés  *
      *               Lecture séquentielle -> calcul -> écriture VSAM  *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAIEPROC.
       AUTHOR. SYSTEME-PAIE.
       DATE-WRITTEN. 2026-04-28.
       DATE-COMPILED.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-ZOS.
       OBJECT-COMPUTER. IBM-ZOS.
           SPECIAL-NAMES.
               DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
      *----------------------------------------------------------------*
      * Fichier séquentiel d'entrée des employés                       *
      *----------------------------------------------------------------*
           SELECT FICHIER-ENTREE
               ASSIGN TO EMPINPUT
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS FS-ENTREE.

      *----------------------------------------------------------------*
      * Fichier VSAM KSDS résultats de paie                            *
      *----------------------------------------------------------------*
           SELECT FICHIER-VSAM-PAIE
               ASSIGN TO PAIEVSAM
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS VSAM-CLE-PRIMAIRE
               ALTERNATE RECORD KEY IS VSAM-DEPARTEMENT
                   WITH DUPLICATES
               FILE STATUS IS FS-VSAM.

      *----------------------------------------------------------------*
      * Fichier de rapport texte mensuel                               *
      *----------------------------------------------------------------*
           SELECT FICHIER-RAPPORT
               ASSIGN TO PAIERAPT
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS FS-RAPPORT.

      *----------------------------------------------------------------*
      * Fichier log des erreurs                                        *
      *----------------------------------------------------------------*
           SELECT FICHIER-LOG
               ASSIGN TO PAIELOG
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS FS-LOG.

      *----------------------------------------------------------------*
      * Fichier des enregistrements rejetés                            *
      *----------------------------------------------------------------*
           SELECT FICHIER-REJETS
               ASSIGN TO PAIEREJ
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS FS-REJET.

       DATA DIVISION.
       FILE SECTION.

       FD  FICHIER-ENTREE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 250 CHARACTERS
           LABEL RECORDS ARE STANDARD.
       01  FD-ENTREE-RECORD            PIC X(250).

       FD  FICHIER-VSAM-PAIE
           LABEL RECORDS ARE STANDARD.
       01  FD-VSAM-RECORD.
           COPY VSAMREC.

       FD  FICHIER-RAPPORT
           RECORDING MODE IS V
           LABEL RECORDS ARE STANDARD.
       01  FD-RAPPORT-LIGNE            PIC X(133).

       FD  FICHIER-LOG
           RECORDING MODE IS V
           LABEL RECORDS ARE STANDARD.
       01  FD-LOG-LIGNE                PIC X(150).

       FD  FICHIER-REJETS
           RECORDING MODE IS F
           RECORD CONTAINS 250 CHARACTERS
           LABEL RECORDS ARE STANDARD.
       01  FD-REJET-RECORD             PIC X(250).

       WORKING-STORAGE SECTION.
      *----------------------------------------------------------------*
      * Inclusion des copybooks                                        *
      *----------------------------------------------------------------*
           COPY EMPRECORD.
           COPY ERRHAND.
           COPY TAXTABLE.

      *----------------------------------------------------------------*
      * Variables de contrôle de traitement                            *
      *----------------------------------------------------------------*
       01  WS-FLAGS.
           05  WF-FIN-FICHIER          PIC X(1) VALUE 'N'.
               88  FIN-FICHIER         VALUE 'O'.
               88  PAS-FIN-FICHIER     VALUE 'N'.
           05  WF-PREMIER-ENREG        PIC X(1) VALUE 'O'.
               88  PREMIER-ENREG       VALUE 'O'.
           05  WF-ERREUR-FATALE        PIC X(1) VALUE 'N'.
               88  ERREUR-FATALE       VALUE 'O'.
           05  WF-VALIDATION-OK        PIC X(1) VALUE 'O'.
               88  VALIDATION-OK       VALUE 'O'.
               88  VALIDATION-KO       VALUE 'N'.

      *----------------------------------------------------------------*
      * Variables de calcul intermédiaires                             *
      *----------------------------------------------------------------*
       01  WS-CALCULS.
           05  CALC-SALAIRE-BRUT       PIC 9(9)V99   COMP-3.
           05  CALC-HEURES-TOTAL       PIC 9(4)V99   COMP-3.
           05  CALC-MONTANT-HEURES-N   PIC 9(9)V99   COMP-3.
           05  CALC-MONTANT-HEURES-S   PIC 9(9)V99   COMP-3.
           05  CALC-COTIS-SS           PIC 9(8)V99   COMP-3.
           05  CALC-COTIS-RETRAITE     PIC 9(8)V99   COMP-3.
           05  CALC-COTIS-CHOMAGE      PIC 9(8)V99   COMP-3.
           05  CALC-COTIS-CSG          PIC 9(8)V99   COMP-3.
           05  CALC-COTIS-CRDS         PIC 9(8)V99   COMP-3.
           05  CALC-COTIS-MUTUELLE     PIC 9(8)V99   COMP-3.
           05  CALC-COTIS-PREVOYANCE   PIC 9(8)V99   COMP-3.
           05  CALC-TOTAL-COTISATIONS  PIC 9(9)V99   COMP-3.
           05  CALC-BASE-IMPOSABLE     PIC 9(9)V99   COMP-3.
           05  CALC-IMPOT              PIC 9(8)V99   COMP-3.
           05  CALC-SALAIRE-NET        PIC 9(9)V99   COMP-3.
           05  CALC-TAUX-MAJORATION    PIC 9(3)V99   COMP-3.
           05  CALC-PRIME-PERF         PIC 9(7)V99   COMP-3.
           05  CALC-INDEMNITES         PIC 9(7)V99   COMP-3.
           05  CALC-TRANCHE-TROUVEE    PIC 9(2)      VALUE ZEROS.
           05  CALC-IMPOT-TRANCHE      PIC 9(8)V99   COMP-3.
           05  CALC-BASE-TRANCHE       PIC 9(9)V99   COMP-3.
           05  CALC-TAUX-EFFECTIF      PIC 9(3)V99   COMP-3.

      *----------------------------------------------------------------*
      * Totaux cumulés pour rapport de synthèse                        *
      *----------------------------------------------------------------*
       01  WS-TOTAUX-GLOBAUX.
           05  TOT-MASSE-BRUTE         PIC 9(13)V99  COMP-3 VALUE ZEROS.
           05  TOT-COTISATIONS         PIC 9(12)V99  COMP-3 VALUE ZEROS.
           05  TOT-IMPOTS              PIC 9(12)V99  COMP-3 VALUE ZEROS.
           05  TOT-MASSE-NETTE         PIC 9(13)V99  COMP-3 VALUE ZEROS.
           05  TOT-HEURES-NORM         PIC 9(10)V99  COMP-3 VALUE ZEROS.
           05  TOT-HEURES-SUP          PIC 9(8)V99   COMP-3 VALUE ZEROS.

      *----------------------------------------------------------------*
      * Période de paie en cours                                       *
      *----------------------------------------------------------------*
       01  WS-PERIODE-COURANTE.
           05  PER-AAAA                PIC 9(4).
           05  PER-MM                  PIC 9(2).
           05  PER-LIBELLE             PIC X(20).

      *----------------------------------------------------------------*
      * Variables de formatage et d'affichage                          *
      *----------------------------------------------------------------*
       01  WS-AFFICHAGE.
           05  AFF-MONTANT-ED          PIC ZZZ,ZZZ,ZZ9.99.
           05  AFF-NB-ED               PIC ZZZ,ZZ9.
           05  AFF-TAUX-ED             PIC ZZ9.99.
           05  AFF-DATE-ED             PIC X(10).

      *----------------------------------------------------------------*
      * Message courant de log                                         *
      *----------------------------------------------------------------*
       01  WS-MSG-LOG                  PIC X(150).

      *----------------------------------------------------------------*
      * Code retour programme                                          *
      *----------------------------------------------------------------*
       01  WS-RETURN-CODE              PIC 9(4) VALUE ZEROS.

      *----------------------------------------------------------------*
      * Variables pour CALL sous-programme calcul                      *
      *----------------------------------------------------------------*
       01  WS-CALL-PARAMS.
           05  CALL-EMP-ID             PIC 9(8).
           05  CALL-SALAIRE-BASE       PIC 9(8)V99   COMP-3.
           05  CALL-HEURES-NORM        PIC 9(3)V99   COMP-3.
           05  CALL-HEURES-SUP         PIC 9(3)V99   COMP-3.
           05  CALL-TAUX-HORAIRE       PIC 9(5)V99   COMP-3.
           05  CALL-PRIME-ANC          PIC 9(6)V99   COMP-3.
           05  CALL-TAUX-MUTUELLE      PIC 9(2)V99   COMP-3.
           05  CALL-NB-PARTS           PIC 9(2)V5    COMP-3.
           05  CALL-ZONE-GEO           PIC X(3).
           05  CALL-CAT-FISCALE        PIC 9(2).
           05  CALL-SALAIRE-BRUT       PIC 9(9)V99   COMP-3.
           05  CALL-NET-A-PAYER        PIC 9(9)V99   COMP-3.
           05  CALL-CODE-RETOUR        PIC X(10).

       PROCEDURE DIVISION.
      *================================================================*
      *  SECTION PRINCIPALE - INITIALISATION ET CONTRÔLE FLUX          *
      *================================================================*
       0000-DEBUT.
           PERFORM 1000-INITIALISER
           IF NOT ERREUR-FATALE
               PERFORM 2000-LIRE-TRAITER-EMPLOYES
                   UNTIL FIN-FICHIER
               PERFORM 3000-FINALISER
           END-IF
           MOVE WS-RETURN-CODE TO RETURN-CODE
           STOP RUN.

      *================================================================*
      *  1000 - INITIALISATION GÉNÉRALE                                *
      *================================================================*
       1000-INITIALISER.
           PERFORM 1100-OUVRIR-FICHIERS
           IF NOT ERREUR-FATALE
               PERFORM 1200-INIT-TABLES
               PERFORM 1300-LIRE-PREMIER-ENREG
               PERFORM 1400-ECRIRE-ENTETE-LOG
           END-IF.

       1100-OUVRIR-FICHIERS.
           OPEN INPUT  FICHIER-ENTREE
           IF FS-ENTREE NOT = '00'
               MOVE 'O' TO WF-ERREUR-FATALE
               MOVE 16  TO WS-RETURN-CODE
               STRING 'FATAL: Ouverture ENTREE echouee FS='
                   FS-ENTREE DELIMITED SIZE
                   INTO WS-MSG-LOG
               DISPLAY WS-MSG-LOG
               STOP RUN
           END-IF

           OPEN I-O FICHIER-VSAM-PAIE
           IF FS-VSAM = '35'
               OPEN OUTPUT FICHIER-VSAM-PAIE
               CLOSE FICHIER-VSAM-PAIE
               OPEN I-O FICHIER-VSAM-PAIE
           END-IF
           IF FS-VSAM NOT = '00'
               MOVE 'O' TO WF-ERREUR-FATALE
               MOVE 16  TO WS-RETURN-CODE
               STRING 'FATAL: Ouverture VSAM echouee FS='
                   FS-VSAM DELIMITED SIZE
                   INTO WS-MSG-LOG
               DISPLAY WS-MSG-LOG
               STOP RUN
           END-IF

           OPEN OUTPUT FICHIER-RAPPORT
               FICHIER-LOG
               FICHIER-REJETS
           IF FS-RAPPORT NOT = '00'
               MOVE 'O' TO WF-ERREUR-FATALE
               MOVE 12  TO WS-RETURN-CODE
               DISPLAY 'FATAL: Ouverture RAPPORT echouee'
               STOP RUN
           END-IF.

       1200-INIT-TABLES.
      *-- Initialisation table d'ancienneté
           MOVE  0 TO ANC-SEUIL-ANS(1)
           MOVE 0.00 TO ANC-TAUX-PRIME(1)
           MOVE 'Moins de 3 ans      ' TO ANC-LIBELLE(1)
           MOVE  3 TO ANC-SEUIL-ANS(2)
           MOVE 3.00 TO ANC-TAUX-PRIME(2)
           MOVE '3 a 5 ans           ' TO ANC-LIBELLE(2)
           MOVE  5 TO ANC-SEUIL-ANS(3)
           MOVE 5.00 TO ANC-TAUX-PRIME(3)
           MOVE '5 a 10 ans          ' TO ANC-LIBELLE(3)
           MOVE 10 TO ANC-SEUIL-ANS(4)
           MOVE 7.00 TO ANC-TAUX-PRIME(4)
           MOVE '10 a 15 ans         ' TO ANC-LIBELLE(4)
           MOVE 15 TO ANC-SEUIL-ANS(5)
           MOVE 9.00 TO ANC-TAUX-PRIME(5)
           MOVE '15 a 20 ans         ' TO ANC-LIBELLE(5)
           MOVE 20 TO ANC-SEUIL-ANS(6)
           MOVE 11.00 TO ANC-TAUX-PRIME(6)
           MOVE '20 a 25 ans         ' TO ANC-LIBELLE(6)
           MOVE 25 TO ANC-SEUIL-ANS(7)
           MOVE 13.00 TO ANC-TAUX-PRIME(7)
           MOVE '25 a 30 ans         ' TO ANC-LIBELLE(7)
           MOVE 30 TO ANC-SEUIL-ANS(8)
           MOVE 15.00 TO ANC-TAUX-PRIME(8)
           MOVE '30 ans et plus      ' TO ANC-LIBELLE(8)

      *-- Initialisation table zones géographiques
           MOVE 'MTR' TO ZONE-CODE(1)
           MOVE 0.00  TO ZONE-MAJORATION(1)
           MOVE 'Metropole           ' TO ZONE-LIBELLE(1)
           MOVE 'IDF' TO ZONE-CODE(2)
           MOVE 5.00  TO ZONE-MAJORATION(2)
           MOVE 'Ile-de-France       ' TO ZONE-LIBELLE(2)
           MOVE 'DOM' TO ZONE-CODE(3)
           MOVE 40.00 TO ZONE-MAJORATION(3)
           MOVE 'Departements Outremer' TO ZONE-LIBELLE(3)
           MOVE 'TOM' TO ZONE-CODE(4)
           MOVE 50.00 TO ZONE-MAJORATION(4)
           MOVE 'Territoires Outremer' TO ZONE-LIBELLE(4)
           MOVE 'INT' TO ZONE-CODE(5)
           MOVE 20.00 TO ZONE-MAJORATION(5)
           MOVE 'International       ' TO ZONE-LIBELLE(5)

      *-- Initialisation table fiscale (tranches barème)
           MOVE  1 TO TR-NUMERO(1)
           MOVE 0.00          TO TR-SEUIL-BAS(1)
           MOVE 9999.99       TO TR-SEUIL-HAUT(1)
           MOVE 0.00          TO TR-TAUX(1)
           MOVE 'Non imposable (0%)  ' TO TR-LIBELLE(1)

           MOVE  2 TO TR-NUMERO(2)
           MOVE 10000.00      TO TR-SEUIL-BAS(2)
           MOVE 27574.99      TO TR-SEUIL-HAUT(2)
           MOVE 11.00         TO TR-TAUX(2)
           MOVE 'Tranche 11%         ' TO TR-LIBELLE(2)

           MOVE  3 TO TR-NUMERO(3)
           MOVE 27575.00      TO TR-SEUIL-BAS(3)
           MOVE 79350.00      TO TR-SEUIL-HAUT(3)
           MOVE 30.00         TO TR-TAUX(3)
           MOVE 'Tranche 30%         ' TO TR-LIBELLE(3)

           MOVE  4 TO TR-NUMERO(4)
           MOVE 79350.01      TO TR-SEUIL-BAS(4)
           MOVE 168994.00     TO TR-SEUIL-HAUT(4)
           MOVE 41.00         TO TR-TAUX(4)
           MOVE 'Tranche 41%         ' TO TR-LIBELLE(4)

           MOVE  5 TO TR-NUMERO(5)
           MOVE 168994.01     TO TR-SEUIL-BAS(5)
           MOVE 999999999.99  TO TR-SEUIL-HAUT(5)
           MOVE 45.00         TO TR-TAUX(5)
           MOVE 'Tranche 45%         ' TO TR-LIBELLE(5).

       1300-LIRE-PREMIER-ENREG.
           READ FICHIER-ENTREE INTO WS-EMPLOYEE-RECORD
               AT END
                   MOVE 'O' TO WF-FIN-FICHIER
                   DISPLAY 'AVERTISSEMENT: Fichier entree vide'
               NOT AT END
                   ADD 1 TO CNT-LUS
           END-READ
           IF FS-ENTREE NOT = '00' AND FS-ENTREE NOT = '10'
               MOVE 'O' TO WF-ERREUR-FATALE
               MOVE 12  TO WS-RETURN-CODE
               STRING 'FATAL: Lecture initiale echouee FS='
                   FS-ENTREE DELIMITED SIZE INTO WS-MSG-LOG
               PERFORM 9900-ECRIRE-LOG
           END-IF.

       1400-ECRIRE-ENTETE-LOG.
           STRING '===== DEBUT TRAITEMENT PAIE PERIODE '
               EMP-PAIE-AAAA EMP-PAIE-MM
               ' =====' DELIMITED SIZE
               INTO WS-MSG-LOG
           PERFORM 9900-ECRIRE-LOG.

      *================================================================*
      *  2000 - BOUCLE PRINCIPALE LECTURE/TRAITEMENT                   *
      *================================================================*
       2000-LIRE-TRAITER-EMPLOYES.
           PERFORM 2100-VALIDER-ENREGISTREMENT
           IF VALIDATION-OK
               PERFORM 2200-CALCULER-PAIE
               PERFORM 2300-ECRIRE-VSAM
               PERFORM 2400-ACCUMULER-TOTAUX
           ELSE
               PERFORM 2500-GERER-REJET
           END-IF
           PERFORM 2600-LIRE-ENREG-SUIVANT.

       2100-VALIDER-ENREGISTREMENT.
           MOVE 'O' TO WF-VALIDATION-OK

      *-- Vérif statut employé
           IF NOT EMP-ACTIF
               MOVE 'N' TO WF-VALIDATION-OK
               ADD 1 TO CNT-INACTIFS
               MOVE ERR-EMP-INACTIF TO LOG-CODE-ERR(1)
               EXIT PARAGRAPH
           END-IF

      *-- Vérif salaire de base
           IF EMP-SALAIRE-BASE <= ZEROS
               MOVE 'N' TO WF-VALIDATION-OK
               MOVE ERR-SALAIRE-ZERO TO LOG-CODE-ERR(1)
               EXIT PARAGRAPH
           END-IF
           IF EMP-SALAIRE-BASE > LIM-SALAIRE-MAX
               MOVE 'N' TO WF-VALIDATION-OK
               MOVE ERR-DEBORDEMENT TO LOG-CODE-ERR(1)
               EXIT PARAGRAPH
           END-IF

      *-- Vérif taux horaire
           IF EMP-TAUX-HORAIRE <= ZEROS
               MOVE 'N' TO WF-VALIDATION-OK
               MOVE ERR-TAUX-HORAIRE TO LOG-CODE-ERR(1)
               EXIT PARAGRAPH
           END-IF

      *-- Vérif heures normales
           IF EMP-HEURES-NORMALES > LIM-HEURES-NORM-MAX
           OR EMP-HEURES-NORMALES < ZEROS
               MOVE 'N' TO WF-VALIDATION-OK
               MOVE ERR-HEURES-INV TO LOG-CODE-ERR(1)
               EXIT PARAGRAPH
           END-IF

      *-- Vérif heures supplémentaires
           IF EMP-HEURES-SUP > LIM-HEURES-SUP-MAX
               MOVE 'N' TO WF-VALIDATION-OK
               MOVE ERR-HEURES-SUP-MAX TO LOG-CODE-ERR(1)
               EXIT PARAGRAPH
           END-IF

      *-- Vérif catégorie fiscale
           IF EMP-CATEGORIE-FISCALE < 1
           OR EMP-CATEGORIE-FISCALE > 99
               MOVE 'N' TO WF-VALIDATION-OK
               MOVE ERR-CATEGORIE-FISC TO LOG-CODE-ERR(1)
               EXIT PARAGRAPH
           END-IF

      *-- Vérif parts fiscales
           IF EMP-NB-PARTS-FISCALES < 0.5
           OR EMP-NB-PARTS-FISCALES > LIM-MAX-PARTS-FISC
               MOVE 'N' TO WF-VALIDATION-OK
               MOVE ERR-CATEGORIE-FISC TO LOG-CODE-ERR(1)
               EXIT PARAGRAPH
           END-IF

      *-- Vérif période de paie
           IF EMP-PAIE-AAAA < 2000 OR EMP-PAIE-AAAA > 2099
           OR EMP-PAIE-MM   < 1   OR EMP-PAIE-MM   > 12
               MOVE 'N' TO WF-VALIDATION-OK
               MOVE ERR-PERIODE-INV TO LOG-CODE-ERR(1)
               EXIT PARAGRAPH
           END-IF.

       2200-CALCULER-PAIE.
      *-- Préparer paramètres CALL vers sous-programme CALCSALR
           MOVE EMP-ID               TO CALL-EMP-ID
           MOVE EMP-SALAIRE-BASE     TO CALL-SALAIRE-BASE
           MOVE EMP-HEURES-NORMALES  TO CALL-HEURES-NORM
           MOVE EMP-HEURES-SUP       TO CALL-HEURES-SUP
           MOVE EMP-TAUX-HORAIRE     TO CALL-TAUX-HORAIRE
           MOVE EMP-PRIME-ANCIENNETE TO CALL-PRIME-ANC
           MOVE EMP-MUTUELLE-TAUX    TO CALL-TAUX-MUTUELLE
           MOVE EMP-NB-PARTS-FISCALES TO CALL-NB-PARTS
           MOVE EMP-ZONE-GEO         TO CALL-ZONE-GEO
           MOVE EMP-CATEGORIE-FISCALE TO CALL-CAT-FISCALE

      *-- Appel sous-programme de calcul de salaire
           CALL 'CALCSALR' USING WS-CALL-PARAMS
                                 WS-TABLE-FISCALE
                                 WS-TABLE-COTISATIONS
                                 WS-TABLE-ZONES

           IF CALL-CODE-RETOUR NOT = ERR-OK
               MOVE 'N' TO WF-VALIDATION-OK
               STRING 'CALCUL ERREUR EMP='
                   EMP-ID ' CODE=' CALL-CODE-RETOUR
                   DELIMITED SIZE INTO WS-MSG-LOG
               PERFORM 9900-ECRIRE-LOG
               ADD 1 TO CNT-ERREURS
           END-IF.

       2300-ECRIRE-VSAM.
      *-- Alimenter l'enregistrement VSAM
           MOVE EMP-ID               TO VSAM-EMP-ID
           MOVE EMP-PAIE-AAAA        TO VSAM-AAAA
           MOVE EMP-PAIE-MM          TO VSAM-MM
           MOVE EMP-NOM              TO VSAM-EMP-NOM
           MOVE EMP-PRENOM           TO VSAM-EMP-PRENOM
           MOVE EMP-DEPARTEMENT      TO VSAM-DEPARTEMENT
           MOVE EMP-SALAIRE-BASE     TO VSAM-SALAIRE-BASE
           MOVE EMP-HEURES-NORMALES  TO VSAM-HEURES-NORMALES
           MOVE EMP-HEURES-SUP       TO VSAM-HEURES-SUP
           MOVE EMP-PRIME-ANCIENNETE TO VSAM-PRIME-ANCIENNETE
           MOVE CALL-SALAIRE-BRUT    TO VSAM-SALAIRE-BRUT
           MOVE CALL-NET-A-PAYER     TO VSAM-NET-A-PAYER
           MOVE ERR-OK               TO VSAM-STATUT-TRAITEMENT
           MOVE SPACES               TO VSAM-CODE-ERREUR

      *-- Tenter l'écriture (WRITE) ; si doublon, mettre à jour (REWRITE)
           WRITE FD-VSAM-RECORD
           EVALUATE FS-VSAM
               WHEN '00'
                   ADD 1 TO CNT-VSAM-ECRITS
               WHEN '22'
      *             Clé dupliquée : mettre à jour l'enregistrement
                   READ FICHIER-VSAM-PAIE
                       KEY IS VSAM-CLE-PRIMAIRE
                   END-READ
                   IF FS-VSAM = '00'
                       REWRITE FD-VSAM-RECORD
                       IF FS-VSAM = '00'
                           ADD 1 TO CNT-VSAM-MAJ
                       ELSE
                           PERFORM 9800-ERREUR-VSAM-WRITE
                       END-IF
                   ELSE
                       PERFORM 9800-ERREUR-VSAM-WRITE
                   END-IF
               WHEN OTHER
                   PERFORM 9800-ERREUR-VSAM-WRITE
           END-EVALUATE.

       2400-ACCUMULER-TOTAUX.
           ADD VSAM-SALAIRE-BRUT  TO TOT-MASSE-BRUTE
           ADD VSAM-NET-A-PAYER   TO TOT-MASSE-NETTE
           ADD EMP-HEURES-NORMALES TO TOT-HEURES-NORM
           ADD EMP-HEURES-SUP      TO TOT-HEURES-SUP
           ADD 1 TO CNT-TRAITES.

       2500-GERER-REJET.
           ADD 1 TO CNT-REJETES
      *-- Écrire enregistrement brut dans fichier rejets
           WRITE FD-REJET-RECORD FROM WS-EMPLOYEE-RECORD
           IF FS-REJET NOT = '00'
               STRING 'WARN: Ecriture rejet impossible EMP='
                   EMP-ID DELIMITED SIZE INTO WS-MSG-LOG
               PERFORM 9900-ECRIRE-LOG
           END-IF
      *-- Logger le motif de rejet
           STRING 'REJET EMP=' EMP-ID ' NOM=' EMP-NOM
               ' CODE=' LOG-CODE-ERR(1)
               DELIMITED SIZE INTO WS-MSG-LOG
           PERFORM 9900-ECRIRE-LOG.

       2600-LIRE-ENREG-SUIVANT.
           READ FICHIER-ENTREE INTO WS-EMPLOYEE-RECORD
               AT END
                   MOVE 'O' TO WF-FIN-FICHIER
               NOT AT END
                   ADD 1 TO CNT-LUS
           END-READ
           IF FS-ENTREE NOT = '00' AND FS-ENTREE NOT = '10'
               STRING 'WARN: Lecture echouee FS='
                   FS-ENTREE DELIMITED SIZE INTO WS-MSG-LOG
               PERFORM 9900-ECRIRE-LOG
               ADD 1 TO CNT-ERREURS
           END-IF.

      *================================================================*
      *  3000 - FINALISATION : RAPPORT ET FERMETURE                    *
      *================================================================*
       3000-FINALISER.
           PERFORM 3100-GENERER-RAPPORT-SYNTHESE
           PERFORM 3200-ECRIRE-PIED-LOG
           PERFORM 3300-FERMER-FICHIERS
           PERFORM 3400-DEFINIR-RETURN-CODE.

       3100-GENERER-RAPPORT-SYNTHESE.
      *-- Délégation au sous-programme rapport
           CALL 'PAIERAPT' USING TOT-MASSE-BRUTE
                                 TOT-MASSE-NETTE
                                 TOT-HEURES-NORM
                                 TOT-HEURES-SUP
                                 CNT-TRAITES
                                 CNT-REJETES
                                 CNT-ERREURS
                                 WS-PERIODE-COURANTE
                                 FICHIER-RAPPORT.

       3200-ECRIRE-PIED-LOG.
           STRING '===== FIN TRAITEMENT =====' DELIMITED SIZE
               INTO WS-MSG-LOG
           PERFORM 9900-ECRIRE-LOG
           STRING 'LUS='     CNT-LUS
               ' TRAITES=' CNT-TRAITES
               ' REJETS='  CNT-REJETES
               ' ERREURS=' CNT-ERREURS
               DELIMITED SIZE INTO WS-MSG-LOG
           PERFORM 9900-ECRIRE-LOG.

       3300-FERMER-FICHIERS.
           CLOSE FICHIER-ENTREE
                 FICHIER-VSAM-PAIE
                 FICHIER-RAPPORT
                 FICHIER-LOG
                 FICHIER-REJETS.

       3400-DEFINIR-RETURN-CODE.
           EVALUATE TRUE
               WHEN CNT-ERREURS > 1000
                   MOVE 8 TO WS-RETURN-CODE
               WHEN CNT-REJETES > 0
                   MOVE 4 TO WS-RETURN-CODE
               WHEN CNT-TRAITES = ZEROS
                   MOVE 4 TO WS-RETURN-CODE
               WHEN OTHER
                   MOVE 0 TO WS-RETURN-CODE
           END-EVALUATE.

      *================================================================*
      *  9800 - GESTION ERREUR VSAM                                    *
      *================================================================*
       9800-ERREUR-VSAM-WRITE.
           ADD 1 TO CNT-ERREURS
           MOVE VSAM-TRAITE TO VSAM-STATUT-TRAITEMENT
           MOVE 'ER' TO VSAM-STATUT-TRAITEMENT
           MOVE ERR-VSAM-WRITE TO VSAM-CODE-ERREUR
           STRING 'ERREUR VSAM WRITE EMP=' VSAM-EMP-ID
               ' FS=' FS-VSAM DELIMITED SIZE
               INTO WS-MSG-LOG
           PERFORM 9900-ECRIRE-LOG.

      *================================================================*
      *  9900 - ÉCRITURE DANS FICHIER LOG                              *
      *================================================================*
       9900-ECRIRE-LOG.
           WRITE FD-LOG-LIGNE FROM WS-MSG-LOG
           IF FS-LOG NOT = '00'
               DISPLAY 'ERREUR LOG: ' WS-MSG-LOG
           END-IF
           MOVE SPACES TO WS-MSG-LOG.
