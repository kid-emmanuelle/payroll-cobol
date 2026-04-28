      *================================================================*
      * PAIERAPT.CBL - Génération du rapport de synthèse mensuel      *
      * Appelé par PAIEPROC en fin de traitement                      *
      * Produit un rapport formaté 133 colonnes (imprimante standard) *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAIERAPT.
       AUTHOR. SYSTEME-PAIE.
       DATE-WRITTEN. 2026-04-28.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-ZOS.
       OBJECT-COMPUTER. IBM-ZOS.
           SPECIAL-NAMES.
               DECIMAL-POINT IS COMMA.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

      *----------------------------------------------------------------*
      * Lignes de rapport (133 colonnes)                               *
      *----------------------------------------------------------------*
       01  WS-LIGNE-VIDE               PIC X(133) VALUE SPACES.
       01  WS-LIGNE-SEP                PIC X(133)
           VALUE ALL '='.
       01  WS-LIGNE-TIRETS             PIC X(133)
           VALUE ALL '-'.

       01  WS-ENTETE-1.
           05  FILLER  PIC X(1)   VALUE ' '.
           05  FILLER  PIC X(40)
               VALUE '        SYSTEME DE TRAITEMENT DE PAIE   '.
           05  FILLER  PIC X(40)
               VALUE '                                        '.
           05  FILLER  PIC X(52)
               VALUE '                                                   '.

       01  WS-ENTETE-2.
           05  FILLER  PIC X(1)   VALUE ' '.
           05  FILLER  PIC X(30)
               VALUE '  RAPPORT DE SYNTHESE MENSUELLE '.
           05  ENT2-PERIODE            PIC X(20).
           05  FILLER  PIC X(82) VALUE SPACES.

       01  WS-ENTETE-3.
           05  FILLER  PIC X(1)  VALUE ' '.
           05  FILLER  PIC X(30)
               VALUE '  Date edition : '.
           05  ENT3-DATE               PIC X(10).
           05  FILLER  PIC X(92) VALUE SPACES.

       01  WS-LIG-TITRE-COMPTEURS.
           05  FILLER  PIC X(133)
           VALUE '  STATISTIQUES DE TRAITEMENT                              '.

       01  WS-LIG-CNT.
           05  FILLER      PIC X(4)  VALUE '    '.
           05  LIG-CNT-LBL PIC X(30).
           05  LIG-CNT-VAL PIC ZZZ,ZZ9.
           05  FILLER      PIC X(92) VALUE SPACES.

       01  WS-LIG-TITRE-MONTANTS.
           05  FILLER  PIC X(133)
           VALUE '  TOTAUX FINANCIERS                                       '.

       01  WS-LIG-MONTANT.
           05  FILLER          PIC X(4)  VALUE '    '.
           05  LIG-MNT-LIBELLE PIC X(35).
           05  LIG-MNT-VALEUR  PIC ZZZ,ZZZ,ZZZ,ZZ9.99.
           05  FILLER          PIC X(2)  VALUE ' E'.
           05  FILLER          PIC X(75) VALUE SPACES.

       01  WS-LIG-TITRE-DEPT.
           05  FILLER  PIC X(5)  VALUE '     '.
           05  FILLER  PIC X(15) VALUE 'DEPARTEMENT    '.
           05  FILLER  PIC X(12) VALUE 'NB EMPLOYES '.
           05  FILLER  PIC X(18) VALUE '  MASSE BRUTE (E)  '.
           05  FILLER  PIC X(18) VALUE '  MASSE NETTE (E)  '.
           05  FILLER  PIC X(15) VALUE ' TAUX MOY IR % '.
           05  FILLER  PIC X(50) VALUE SPACES.

       01  WS-LIG-DEPT.
           05  FILLER          PIC X(5)  VALUE '     '.
           05  LIG-DEPT-CODE   PIC X(15).
           05  LIG-DEPT-NB     PIC ZZZ,ZZ9.
           05  FILLER          PIC X(6)  VALUE SPACES.
           05  LIG-DEPT-BRUT   PIC ZZZ,ZZZ,ZZ9.99.
           05  FILLER          PIC X(4)  VALUE SPACES.
           05  LIG-DEPT-NET    PIC ZZZ,ZZZ,ZZ9.99.
           05  FILLER          PIC X(4)  VALUE SPACES.
           05  LIG-DEPT-TAUX   PIC ZZ9.99.
           05  FILLER          PIC X(52) VALUE SPACES.

      *----------------------------------------------------------------*
      * Table de statistiques par département (20 max)                 *
      *----------------------------------------------------------------*
       01  WS-TABLE-DEPTS.
           05  WS-NB-DEPTS             PIC 9(2) VALUE ZEROS.
           05  WS-DEPT-STAT OCCURS 20 TIMES
                            INDEXED BY IX-DEPT.
               10  STAT-DEPT-CODE      PIC X(10).
               10  STAT-DEPT-NB-EMP    PIC 9(6)    COMP-3.
               10  STAT-DEPT-BRUT      PIC 9(12)V99 COMP-3.
               10  STAT-DEPT-NET       PIC 9(12)V99 COMP-3.
               10  STAT-DEPT-IMPOTS    PIC 9(11)V99 COMP-3.

      *----------------------------------------------------------------*
      * Variables de travail                                           *
      *----------------------------------------------------------------*
       01  WS-RPT-WORK.
           05  RW-TAUX-MOYEN           PIC 9(3)V99   COMP-3.
           05  RW-RATIO-COTIS          PIC 9(3)V99   COMP-3.
           05  RW-RATIO-IR             PIC 9(3)V99   COMP-3.
           05  RW-SALAIRE-MOYEN        PIC 9(9)V99   COMP-3.
           05  RW-FS-VSAM              PIC X(2).
           05  RW-IDX                  PIC 9(2).
           05  RW-DEPT-TROUVE          PIC X(1).
           05  RW-100                  PIC 9(3)      VALUE 100.

       LINKAGE SECTION.
       01  LS-TOT-MASSE-BRUTE          PIC 9(13)V99   COMP-3.
       01  LS-TOT-MASSE-NETTE          PIC 9(13)V99   COMP-3.
       01  LS-TOT-HEURES-NORM          PIC 9(10)V99   COMP-3.
       01  LS-TOT-HEURES-SUP           PIC 9(8)V99    COMP-3.
       01  LS-CNT-TRAITES              PIC 9(7).
       01  LS-CNT-REJETES              PIC 9(7).
       01  LS-CNT-ERREURS              PIC 9(7).
       01  LS-PERIODE.
           05  LS-PER-AAAA             PIC 9(4).
           05  LS-PER-MM               PIC 9(2).
           05  LS-PER-LIBELLE          PIC X(20).
       01  LS-FICHIER-RAPPORT.

       PROCEDURE DIVISION USING LS-TOT-MASSE-BRUTE
                                LS-TOT-MASSE-NETTE
                                LS-TOT-HEURES-NORM
                                LS-TOT-HEURES-SUP
                                LS-CNT-TRAITES
                                LS-CNT-REJETES
                                LS-CNT-ERREURS
                                LS-PERIODE
                                LS-FICHIER-RAPPORT.

       0000-DEBUT.
           PERFORM 1000-ECRIRE-EN-TETE
           PERFORM 2000-ECRIRE-COMPTEURS
           PERFORM 3000-ECRIRE-TOTAUX-FINANCIERS
           PERFORM 4000-ECRIRE-ANALYSE-RATIOS
           PERFORM 5000-ECRIRE-PIED-PAGE
           GOBACK.

      *================================================================*
      *  1000 - EN-TÊTE DU RAPPORT                                     *
      *================================================================*
       1000-ECRIRE-EN-TETE.
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-SEP
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-VIDE
           MOVE LS-PER-LIBELLE TO ENT2-PERIODE
           WRITE LS-FICHIER-RAPPORT FROM WS-ENTETE-1
           WRITE LS-FICHIER-RAPPORT FROM WS-ENTETE-2
           WRITE LS-FICHIER-RAPPORT FROM WS-ENTETE-3
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-VIDE
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-SEP
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-VIDE.

      *================================================================*
      *  2000 - SECTION STATISTIQUES DE TRAITEMENT                     *
      *================================================================*
       2000-ECRIRE-COMPTEURS.
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-TITRE-COMPTEURS
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-TIRETS

           MOVE 'Employes traites avec succes  '
               TO LIG-CNT-LBL
           MOVE LS-CNT-TRAITES TO LIG-CNT-VAL
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-CNT

           MOVE 'Enregistrements rejetes       '
               TO LIG-CNT-LBL
           MOVE LS-CNT-REJETES TO LIG-CNT-VAL
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-CNT

           MOVE 'Erreurs techniques            '
               TO LIG-CNT-LBL
           MOVE LS-CNT-ERREURS TO LIG-CNT-VAL
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-CNT

           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-VIDE.

      *================================================================*
      *  3000 - SECTION TOTAUX FINANCIERS                              *
      *================================================================*
       3000-ECRIRE-TOTAUX-FINANCIERS.
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-TITRE-MONTANTS
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-TIRETS

           MOVE 'Masse salariale brute totale   '
               TO LIG-MNT-LIBELLE
           MOVE LS-TOT-MASSE-BRUTE TO LIG-MNT-VALEUR
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-MONTANT

           MOVE 'Masse salariale nette totale   '
               TO LIG-MNT-LIBELLE
           MOVE LS-TOT-MASSE-NETTE TO LIG-MNT-VALEUR
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-MONTANT

      *-- Calcul cotisations = brut - net
           COMPUTE RW-RATIO-COTIS ROUNDED =
               (LS-TOT-MASSE-BRUTE - LS-TOT-MASSE-NETTE)

           MOVE 'Total cotisations et IR        '
               TO LIG-MNT-LIBELLE
           MOVE RW-RATIO-COTIS TO LIG-MNT-VALEUR
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-MONTANT

      *-- Salaire moyen brut
           IF LS-CNT-TRAITES > ZEROS
               COMPUTE RW-SALAIRE-MOYEN ROUNDED =
                   LS-TOT-MASSE-BRUTE / LS-CNT-TRAITES
           ELSE
               MOVE ZEROS TO RW-SALAIRE-MOYEN
           END-IF
           MOVE 'Salaire brut moyen par employe '
               TO LIG-MNT-LIBELLE
           MOVE RW-SALAIRE-MOYEN TO LIG-MNT-VALEUR
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-MONTANT

           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-VIDE.

      *================================================================*
      *  4000 - ANALYSE DES RATIOS                                     *
      *================================================================*
       4000-ECRIRE-ANALYSE-RATIOS.
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-TIRETS

      *-- Ratio cotisations / brut
           IF LS-TOT-MASSE-BRUTE > ZEROS
               COMPUTE RW-RATIO-COTIS ROUNDED =
                   (LS-TOT-MASSE-BRUTE - LS-TOT-MASSE-NETTE) *
                   RW-100 / LS-TOT-MASSE-BRUTE
           ELSE
               MOVE ZEROS TO RW-RATIO-COTIS
           END-IF

           MOVE 'Taux global prel. obligatoires '
               TO LIG-MNT-LIBELLE
           MOVE RW-RATIO-COTIS TO LIG-MNT-VALEUR
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-MONTANT

      *-- Heures supplémentaires
           MOVE 'Total heures normales          '
               TO LIG-MNT-LIBELLE
           MOVE LS-TOT-HEURES-NORM TO LIG-MNT-VALEUR
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-MONTANT

           MOVE 'Total heures supplementaires   '
               TO LIG-MNT-LIBELLE
           MOVE LS-TOT-HEURES-SUP TO LIG-MNT-VALEUR
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-MONTANT

           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-VIDE.

      *================================================================*
      *  5000 - PIED DE PAGE                                           *
      *================================================================*
       5000-ECRIRE-PIED-PAGE.
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-SEP
           MOVE SPACES TO WS-LIG-CNT
           MOVE '  FIN DU RAPPORT - CONFIDENTIEL - USAGE INTERNE'
               TO WS-LIG-CNT
           WRITE LS-FICHIER-RAPPORT FROM WS-LIG-CNT
           WRITE LS-FICHIER-RAPPORT FROM WS-LIGNE-SEP.
