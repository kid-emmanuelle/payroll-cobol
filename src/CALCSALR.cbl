      *================================================================*
      * CALCSALR.CBL - Sous-programme de calcul de salaire            *
      * Appelé par PAIEPROC via CALL dynamique                        *
      * Paramètres : WS-CALL-PARAMS, tables fiscales et cotisations   *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CALCSALR.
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
      * Variables de calcul internes                                   *
      *----------------------------------------------------------------*
       01  WS-INTERN.
           05  INT-SALAIRE-BASE        PIC 9(8)V99   COMP-3.
           05  INT-SALAIRE-MENSUEL     PIC 9(9)V99   COMP-3.
           05  INT-MONTANT-HN          PIC 9(9)V99   COMP-3.
           05  INT-MONTANT-HS          PIC 9(9)V99   COMP-3.
           05  INT-MAJORATION-ZONE     PIC 9(3)V99   COMP-3.
           05  INT-MAJORATION-HS       PIC 9(3)V99   COMP-3.
           05  INT-PRIME-ANC-MONTANT   PIC 9(7)V99   COMP-3.
           05  INT-SALAIRE-BRUT        PIC 9(9)V99   COMP-3.
           05  INT-BASE-SS             PIC 9(9)V99   COMP-3.
           05  INT-COTIS-SS            PIC 9(8)V99   COMP-3.
           05  INT-COTIS-RETRAITE      PIC 9(8)V99   COMP-3.
           05  INT-COTIS-CHOMAGE       PIC 9(8)V99   COMP-3.
           05  INT-COTIS-CSG           PIC 9(8)V99   COMP-3.
           05  INT-COTIS-CRDS          PIC 9(8)V99   COMP-3.
           05  INT-COTIS-MUTUELLE      PIC 9(8)V99   COMP-3.
           05  INT-COTIS-PREVOYANCE    PIC 9(8)V99   COMP-3.
           05  INT-TOTAL-COTISATIONS   PIC 9(9)V99   COMP-3.
           05  INT-SALAIRE-NET-AVANT-IR PIC 9(9)V99  COMP-3.
           05  INT-BASE-IMPOSABLE      PIC 9(9)V99   COMP-3.
           05  INT-BASE-PAR-PART       PIC 9(9)V99   COMP-3.
           05  INT-IMPOT-PAR-PART      PIC 9(8)V99   COMP-3.
           05  INT-IMPOT-TOTAL         PIC 9(9)V99   COMP-3.
           05  INT-IMPOT-MENSUEL       PIC 9(8)V99   COMP-3.
           05  INT-NET-A-PAYER         PIC 9(9)V99   COMP-3.
           05  INT-TAUX-EFFECTIF       PIC 9(3)V99   COMP-3.
           05  INT-IDX-TRANCHE         PIC 9(2)      VALUE ZEROS.
           05  INT-IDX-ZONE            PIC 9(2)      VALUE ZEROS.
           05  INT-IDX-ANC             PIC 9(2)      VALUE ZEROS.
           05  INT-100                 PIC 9(3)V99   VALUE 100.00.
           05  INT-12                  PIC 9(2)      VALUE 12.
           05  INT-IMPOT-TRANCHE-CALC  PIC 9(9)V99   COMP-3.
           05  INT-BASE-TRANCHE        PIC 9(9)V99   COMP-3.
           05  INT-ZONE-TROUVEE        PIC X(1)      VALUE 'N'.
           05  INT-WORK-9              PIC 9(9)V99   COMP-3.

       LINKAGE SECTION.
      *----------------------------------------------------------------*
      * Section de liaison - paramètres reçus du programme appelant    *
      *----------------------------------------------------------------*
       01  LS-CALL-PARAMS.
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

       01  LS-TABLE-FISCALE.
           05  LS-NB-TRANCHES          PIC 9(2).
           05  LS-TRANCHE OCCURS 5 TIMES
                          ASCENDING KEY IS LS-TR-SEUIL-BAS
                          INDEXED BY IX-TRANCHE-LS.
               10  LS-TR-NUMERO        PIC 9(2).
               10  LS-TR-SEUIL-BAS     PIC 9(9)V99.
               10  LS-TR-SEUIL-HAUT    PIC 9(9)V99.
               10  LS-TR-TAUX          PIC 9(3)V99.
               10  LS-TR-LIBELLE       PIC X(30).

       01  LS-TABLE-COTISATIONS.
           05  LS-COTIS-SS-SALARIAL    PIC 9(3)V99.
           05  LS-COTIS-SS-PATRONAL    PIC 9(3)V99.
           05  LS-COTIS-RETRAITE-TAUX  PIC 9(3)V99.
           05  LS-COTIS-RETRAITE-COMPL PIC 9(3)V99.
           05  LS-COTIS-CHOMAGE-TAUX   PIC 9(3)V99.
           05  LS-COTIS-CSG-TAUX       PIC 9(3)V99.
           05  LS-COTIS-CRDS-TAUX      PIC 9(3)V99.
           05  LS-COTIS-PREVOYANCE     PIC 9(3)V99.

       01  LS-TABLE-ZONES.
           05  LS-ZONE OCCURS 5 TIMES
                       INDEXED BY IX-ZONE-LS.
               10  LS-ZONE-CODE        PIC X(3).
               10  LS-ZONE-MAJORATION  PIC 9(3)V99.
               10  LS-ZONE-LIBELLE     PIC X(20).

       PROCEDURE DIVISION USING LS-CALL-PARAMS
                                LS-TABLE-FISCALE
                                LS-TABLE-COTISATIONS
                                LS-TABLE-ZONES.

       0000-DEBUT.
           MOVE 'OK        ' TO CALL-CODE-RETOUR
           PERFORM 1000-CALCUL-SALAIRE-BRUT
           IF CALL-CODE-RETOUR = 'OK        '
               PERFORM 2000-CALCUL-COTISATIONS
               PERFORM 3000-CALCUL-IMPOT
               PERFORM 4000-CALCUL-NET
           END-IF
           GOBACK.

      *================================================================*
      *  1000 - CALCUL DU SALAIRE BRUT                                 *
      *================================================================*
       1000-CALCUL-SALAIRE-BRUT.
      *-- 1. Retrouver la majoration zone géographique
           MOVE 'N'  TO INT-ZONE-TROUVEE
           MOVE 0.00 TO INT-MAJORATION-ZONE
           PERFORM VARYING IX-ZONE-LS FROM 1 BY 1
               UNTIL IX-ZONE-LS > 5
               IF LS-ZONE-CODE(IX-ZONE-LS) = CALL-ZONE-GEO
                   MOVE LS-ZONE-MAJORATION(IX-ZONE-LS)
                       TO INT-MAJORATION-ZONE
                   MOVE 'O' TO INT-ZONE-TROUVEE
               END-IF
           END-PERFORM

      *-- 2. Salaire de base (mensuel contractuel avec ajustement zone)
           COMPUTE INT-SALAIRE-MENSUEL ROUNDED =
               CALL-SALAIRE-BASE *
               (INT-100 + INT-MAJORATION-ZONE) / INT-100

      *-- 3. Calcul montant heures normales (si rémunération horaire)
           IF CALL-HEURES-NORM > ZEROS AND CALL-TAUX-HORAIRE > ZEROS
               COMPUTE INT-MONTANT-HN ROUNDED =
                   CALL-HEURES-NORM * CALL-TAUX-HORAIRE
           ELSE
               MOVE INT-SALAIRE-MENSUEL TO INT-MONTANT-HN
           END-IF

      *-- 4. Calcul heures supplémentaires (majoration 25%)
           IF CALL-HEURES-SUP > ZEROS
               MOVE 25.00 TO INT-MAJORATION-HS
               COMPUTE INT-MONTANT-HS ROUNDED =
                   CALL-HEURES-SUP * CALL-TAUX-HORAIRE *
                   (INT-100 + INT-MAJORATION-HS) / INT-100
           ELSE
               MOVE 0.00 TO INT-MONTANT-HS
           END-IF

      *-- 5. Salaire brut = base + primes + heures sup
           COMPUTE INT-SALAIRE-BRUT ROUNDED =
               INT-MONTANT-HN +
               INT-MONTANT-HS +
               CALL-PRIME-ANC

      *-- Vérification anti-débordement
           IF INT-SALAIRE-BRUT <= ZEROS
               MOVE 'SAL-NEG   ' TO CALL-CODE-RETOUR
               EXIT PARAGRAPH
           END-IF

           MOVE INT-SALAIRE-BRUT TO CALL-SALAIRE-BRUT.

      *================================================================*
      *  2000 - CALCUL DES COTISATIONS SOCIALES                        *
      *================================================================*
       2000-CALCUL-COTISATIONS.
      *-- Base de calcul SS (plafonnée si > plafond mensuel SS)
           MOVE INT-SALAIRE-BRUT TO INT-BASE-SS
      *    Note : plafond SS = 3666 EUR/mois en 2026
           IF INT-BASE-SS > 3666.00
               MOVE 3666.00 TO INT-BASE-SS
           END-IF

      *-- Cotisation Sécurité Sociale (part salariale)
           COMPUTE INT-COTIS-SS ROUNDED =
               INT-BASE-SS * LS-COTIS-SS-SALARIAL / INT-100

      *-- Cotisation Retraite de base + complémentaire
           COMPUTE INT-COTIS-RETRAITE ROUNDED =
               INT-SALAIRE-BRUT *
               (LS-COTIS-RETRAITE-TAUX + LS-COTIS-RETRAITE-COMPL)
               / INT-100

      *-- Assurance chômage
           COMPUTE INT-COTIS-CHOMAGE ROUNDED =
               INT-SALAIRE-BRUT * LS-COTIS-CHOMAGE-TAUX / INT-100

      *-- CSG sur 98.25% du brut (assiette CSG)
           COMPUTE INT-WORK-9 ROUNDED =
               INT-SALAIRE-BRUT * 98.25 / INT-100
           COMPUTE INT-COTIS-CSG ROUNDED =
               INT-WORK-9 * LS-COTIS-CSG-TAUX / INT-100

      *-- CRDS
           COMPUTE INT-COTIS-CRDS ROUNDED =
               INT-WORK-9 * LS-COTIS-CRDS-TAUX / INT-100

      *-- Mutuelle (taux paramétré par employé)
           COMPUTE INT-COTIS-MUTUELLE ROUNDED =
               INT-SALAIRE-BRUT * CALL-TAUX-MUTUELLE / INT-100

      *-- Prévoyance
           COMPUTE INT-COTIS-PREVOYANCE ROUNDED =
               INT-SALAIRE-BRUT * LS-COTIS-PREVOYANCE / INT-100

      *-- Total cotisations salariales
           COMPUTE INT-TOTAL-COTISATIONS ROUNDED =
               INT-COTIS-SS      +
               INT-COTIS-RETRAITE +
               INT-COTIS-CHOMAGE  +
               INT-COTIS-CSG      +
               INT-COTIS-CRDS     +
               INT-COTIS-MUTUELLE +
               INT-COTIS-PREVOYANCE

      *-- Salaire net avant impôt sur le revenu
           COMPUTE INT-SALAIRE-NET-AVANT-IR ROUNDED =
               INT-SALAIRE-BRUT - INT-TOTAL-COTISATIONS.

      *================================================================*
      *  3000 - CALCUL DE L'IMPÔT SUR LE REVENU (barème progressif)   *
      *================================================================*
       3000-CALCUL-IMPOT.
      *-- Base imposable annualisée puis divisée par nb de parts
           COMPUTE INT-BASE-IMPOSABLE ROUNDED =
               INT-SALAIRE-NET-AVANT-IR * INT-12

      *-- Abattement forfaitaire 10% (frais professionnels)
           COMPUTE INT-BASE-IMPOSABLE ROUNDED =
               INT-BASE-IMPOSABLE * 90.00 / INT-100

      *-- Quotient familial : division par nombre de parts
           IF CALL-NB-PARTS > ZEROS
               COMPUTE INT-BASE-PAR-PART ROUNDED =
                   INT-BASE-IMPOSABLE / CALL-NB-PARTS
           ELSE
               MOVE INT-BASE-IMPOSABLE TO INT-BASE-PAR-PART
           END-IF

      *-- Calcul impôt progressif par tranche (méthode exacte)
           MOVE ZEROS TO INT-IMPOT-PAR-PART
           PERFORM VARYING INT-IDX-TRANCHE FROM 1 BY 1
               UNTIL INT-IDX-TRANCHE > LS-NB-TRANCHES
               IF INT-BASE-PAR-PART >
                       LS-TR-SEUIL-BAS(INT-IDX-TRANCHE)
                   EVALUATE TRUE
                       WHEN INT-BASE-PAR-PART <=
                           LS-TR-SEUIL-HAUT(INT-IDX-TRANCHE)
      *                     Dernière tranche applicable
                           COMPUTE INT-BASE-TRANCHE ROUNDED =
                               INT-BASE-PAR-PART -
                               LS-TR-SEUIL-BAS(INT-IDX-TRANCHE)
                       WHEN OTHER
      *                     Tranche complète
                           COMPUTE INT-BASE-TRANCHE ROUNDED =
                               LS-TR-SEUIL-HAUT(INT-IDX-TRANCHE) -
                               LS-TR-SEUIL-BAS(INT-IDX-TRANCHE)
                   END-EVALUATE
                   COMPUTE INT-IMPOT-TRANCHE-CALC ROUNDED =
                       INT-BASE-TRANCHE *
                       LS-TR-TAUX(INT-IDX-TRANCHE) / INT-100
                   ADD INT-IMPOT-TRANCHE-CALC TO INT-IMPOT-PAR-PART
               END-IF
           END-PERFORM

      *-- Multiplier par nombre de parts et ramener au mensuel
           COMPUTE INT-IMPOT-TOTAL ROUNDED =
               INT-IMPOT-PAR-PART * CALL-NB-PARTS
           COMPUTE INT-IMPOT-MENSUEL ROUNDED =
               INT-IMPOT-TOTAL / INT-12

      *-- Taux effectif (pour information)
           IF INT-BASE-IMPOSABLE > ZEROS
               COMPUTE INT-TAUX-EFFECTIF ROUNDED =
                   INT-IMPOT-TOTAL * INT-100 / INT-BASE-IMPOSABLE
           ELSE
               MOVE 0.00 TO INT-TAUX-EFFECTIF
           END-IF

      *-- Sécurité : impôt ne peut pas être négatif
           IF INT-IMPOT-MENSUEL < ZEROS
               MOVE ZEROS TO INT-IMPOT-MENSUEL
           END-IF.

      *================================================================*
      *  4000 - CALCUL DU NET À PAYER                                  *
      *================================================================*
       4000-CALCUL-NET.
           COMPUTE INT-NET-A-PAYER ROUNDED =
               INT-SALAIRE-NET-AVANT-IR - INT-IMPOT-MENSUEL

      *-- Vérification : net à payer ne peut pas être négatif
           IF INT-NET-A-PAYER < ZEROS
               MOVE ZEROS TO INT-NET-A-PAYER
               DISPLAY 'WARN: Net negatif EMP=' CALL-EMP-ID
                   ' BRUT=' INT-SALAIRE-BRUT
                   ' COTIS=' INT-TOTAL-COTISATIONS
                   ' IMPOT=' INT-IMPOT-MENSUEL
           END-IF

           MOVE INT-NET-A-PAYER TO CALL-NET-A-PAYER.
