      *================================================================*
      * GENDATAP.CBL - Générateur de données de test                  *
      * Crée un fichier séquentiel de 10 000+ enregistrements         *
      * employés avec des données variées pour tests complets         *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. GENDATAP.
       AUTHOR. SYSTEME-PAIE.
       DATE-WRITTEN. 2026-04-28.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-ZOS.
       OBJECT-COMPUTER. IBM-ZOS.
           SPECIAL-NAMES.
               DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FICHIER-SORTIE
               ASSIGN TO EMPOUTPT
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  FICHIER-SORTIE
           RECORDING MODE IS F
           RECORD CONTAINS 250 CHARACTERS
           LABEL RECORDS ARE STANDARD.
       01  FD-SORTIE-REC               PIC X(250).

       WORKING-STORAGE SECTION.
           COPY EMPRECORD.

       01  WS-FS                       PIC X(2).
       01  WS-COMPTEUR                 PIC 9(6) VALUE ZEROS.
       01  WS-NB-A-GENERER             PIC 9(6) VALUE 12000.
       01  WS-MOD                      PIC 9(4).
       01  WS-MODULO                   PIC 9(4).

      *-- Tables de noms/prénoms/départements pour variété
       01  WS-NOMS.
           05  WS-NOM OCCURS 20 TIMES  PIC X(30).
       01  WS-PRENOMS.
           05  WS-PRENOM OCCURS 10 TIMES PIC X(25).
       01  WS-DEPTS.
           05  WS-DEPT OCCURS 8 TIMES   PIC X(10).
       01  WS-POSTES.
           05  WS-POSTE OCCURS 6 TIMES  PIC X(20).
       01  WS-ZONES.
           05  WS-ZONE-T OCCURS 5 TIMES PIC X(3).

       PROCEDURE DIVISION.
       0000-DEBUT.
           PERFORM 1000-INIT-TABLES
           OPEN OUTPUT FICHIER-SORTIE
           IF WS-FS NOT = '00'
               DISPLAY 'ERREUR OUVERTURE FICHIER SORTIE: ' WS-FS
               STOP RUN
           END-IF
           PERFORM 2000-GENERER-ENREGISTREMENTS
           CLOSE FICHIER-SORTIE
           DISPLAY 'Generation terminee: ' WS-COMPTEUR
               ' enregistrements ecrits'
           STOP RUN.

       1000-INIT-TABLES.
           MOVE 'DUPONT                        ' TO WS-NOM(1)
           MOVE 'MARTIN                        ' TO WS-NOM(2)
           MOVE 'BERNARD                       ' TO WS-NOM(3)
           MOVE 'THOMAS                        ' TO WS-NOM(4)
           MOVE 'ROBERT                        ' TO WS-NOM(5)
           MOVE 'RICHARD                       ' TO WS-NOM(6)
           MOVE 'PETIT                         ' TO WS-NOM(7)
           MOVE 'DURAND                        ' TO WS-NOM(8)
           MOVE 'LEROY                         ' TO WS-NOM(9)
           MOVE 'MOREAU                        ' TO WS-NOM(10)
           MOVE 'SIMON                         ' TO WS-NOM(11)
           MOVE 'LAURENT                       ' TO WS-NOM(12)
           MOVE 'LEFEBVRE                      ' TO WS-NOM(13)
           MOVE 'MICHEL                        ' TO WS-NOM(14)
           MOVE 'GARCIA                        ' TO WS-NOM(15)
           MOVE 'DAVID                         ' TO WS-NOM(16)
           MOVE 'BERTRAND                      ' TO WS-NOM(17)
           MOVE 'ROUX                          ' TO WS-NOM(18)
           MOVE 'VINCENT                       ' TO WS-NOM(19)
           MOVE 'FOURNIER                      ' TO WS-NOM(20)

           MOVE 'Jean             ' TO WS-PRENOM(1)
           MOVE 'Marie            ' TO WS-PRENOM(2)
           MOVE 'Pierre           ' TO WS-PRENOM(3)
           MOVE 'Sophie           ' TO WS-PRENOM(4)
           MOVE 'Nicolas          ' TO WS-PRENOM(5)
           MOVE 'Isabelle         ' TO WS-PRENOM(6)
           MOVE 'Philippe         ' TO WS-PRENOM(7)
           MOVE 'Catherine        ' TO WS-PRENOM(8)
           MOVE 'Laurent          ' TO WS-PRENOM(9)
           MOVE 'Nathalie         ' TO WS-PRENOM(10)

           MOVE 'COMPTAB   ' TO WS-DEPT(1)
           MOVE 'INFORMATIQ' TO WS-DEPT(2)
           MOVE 'RH        ' TO WS-DEPT(3)
           MOVE 'COMMERCIAL' TO WS-DEPT(4)
           MOVE 'PRODUCTION' TO WS-DEPT(5)
           MOVE 'LOGISTIQUE' TO WS-DEPT(6)
           MOVE 'DIRECTION ' TO WS-DEPT(7)
           MOVE 'MARKETING ' TO WS-DEPT(8)

           MOVE 'Developpeur         ' TO WS-POSTE(1)
           MOVE 'Chef de projet      ' TO WS-POSTE(2)
           MOVE 'Analyste            ' TO WS-POSTE(3)
           MOVE 'Comptable           ' TO WS-POSTE(4)
           MOVE 'Responsable RH      ' TO WS-POSTE(5)
           MOVE 'Directeur           ' TO WS-POSTE(6)

           MOVE 'MTR' TO WS-ZONE-T(1)
           MOVE 'IDF' TO WS-ZONE-T(2)
           MOVE 'DOM' TO WS-ZONE-T(3)
           MOVE 'TOM' TO WS-ZONE-T(4)
           MOVE 'INT' TO WS-ZONE-T(5).

       2000-GENERER-ENREGISTREMENTS.
           PERFORM VARYING WS-COMPTEUR FROM 1 BY 1
               UNTIL WS-COMPTEUR > WS-NB-A-GENERER

               INITIALIZE WS-EMPLOYEE-RECORD

      *-- ID unique
               MOVE WS-COMPTEUR TO EMP-ID

      *-- Nom et prénom par rotation
               COMPUTE WS-MOD = FUNCTION MOD(WS-COMPTEUR, 20) + 1
               MOVE WS-NOM(WS-MOD) TO EMP-NOM
               COMPUTE WS-MOD = FUNCTION MOD(WS-COMPTEUR, 10) + 1
               MOVE WS-PRENOM(WS-MOD) TO EMP-PRENOM

      *-- Matricule
               STRING 'MAT' WS-COMPTEUR DELIMITED SIZE
                   INTO EMP-MATRICULE

      *-- Département
               COMPUTE WS-MOD = FUNCTION MOD(WS-COMPTEUR, 8) + 1
               MOVE WS-DEPT(WS-MOD) TO EMP-DEPARTEMENT

      *-- Poste
               COMPUTE WS-MOD = FUNCTION MOD(WS-COMPTEUR, 6) + 1
               MOVE WS-POSTE(WS-MOD) TO EMP-POSTE

      *-- Date embauche
               MOVE 2015 TO EMP-EMBAUCHE-AAAA
               COMPUTE WS-MOD = FUNCTION MOD(WS-COMPTEUR, 12) + 1
               MOVE WS-MOD TO EMP-EMBAUCHE-MM
               MOVE 15 TO EMP-EMBAUCHE-JJ

      *-- Salaires variés selon tranche
               EVALUATE TRUE
                   WHEN WS-COMPTEUR <= 5000
                       MOVE 2500.00   TO EMP-SALAIRE-BASE
                       MOVE 14.42     TO EMP-TAUX-HORAIRE
                   WHEN WS-COMPTEUR <= 8000
                       MOVE 4200.00   TO EMP-SALAIRE-BASE
                       MOVE 24.24     TO EMP-TAUX-HORAIRE
                   WHEN WS-COMPTEUR <= 10000
                       MOVE 7500.00   TO EMP-SALAIRE-BASE
                       MOVE 43.30     TO EMP-TAUX-HORAIRE
                   WHEN OTHER
                       MOVE 12000.00  TO EMP-SALAIRE-BASE
                       MOVE 69.27     TO EMP-TAUX-HORAIRE
               END-EVALUATE

               MOVE 151.67 TO EMP-HEURES-NORMALES

      *-- Heures sup pour ~30% des employés
               COMPUTE WS-MOD = FUNCTION MOD(WS-COMPTEUR, 3)
               IF WS-MOD = 0
                   MOVE 10.00 TO EMP-HEURES-SUP
               ELSE
                   MOVE 0.00 TO EMP-HEURES-SUP
               END-IF

      *-- Statut : 95% actifs, 3% inactifs, 2% suspendus
               COMPUTE WS-MODULO = FUNCTION MOD(WS-COMPTEUR, 100)
               EVALUATE TRUE
                   WHEN WS-MODULO <= 95
                       MOVE 'A' TO EMP-STATUT
                   WHEN WS-MODULO <= 98
                       MOVE 'I' TO EMP-STATUT
                   WHEN OTHER
                       MOVE 'S' TO EMP-STATUT
               END-EVALUATE

      *-- Type contrat
               COMPUTE WS-MOD = FUNCTION MOD(WS-COMPTEUR, 10)
               EVALUATE TRUE
                   WHEN WS-MOD <= 7
                       MOVE 'CDI' TO EMP-TYPE-CONTRAT
                   WHEN WS-MOD <= 9
                       MOVE 'CDD' TO EMP-TYPE-CONTRAT
                   WHEN OTHER
                       MOVE 'STG' TO EMP-TYPE-CONTRAT
               END-EVALUATE

      *-- Catégorie fiscale et parts
               MOVE 01 TO EMP-CATEGORIE-FISCALE
               COMPUTE WS-MOD = FUNCTION MOD(WS-COMPTEUR, 5)
               EVALUATE WS-MOD
                   WHEN 0 MOVE 1.0 TO EMP-NB-PARTS-FISCALES
                   WHEN 1 MOVE 1.5 TO EMP-NB-PARTS-FISCALES
                   WHEN 2 MOVE 2.0 TO EMP-NB-PARTS-FISCALES
                   WHEN 3 MOVE 2.5 TO EMP-NB-PARTS-FISCALES
                   WHEN 4 MOVE 3.0 TO EMP-NB-PARTS-FISCALES
               END-EVALUATE

      *-- Mutuelle et retraite
               MOVE 'MUTU1' TO EMP-MUTUELLE-CODE
               MOVE 01.50   TO EMP-MUTUELLE-TAUX
               MOVE 04.65   TO EMP-RETRAITE-COMPL

      *-- Ancienneté
               COMPUTE EMP-ANCIENNETE-ANS =
                   FUNCTION MOD(WS-COMPTEUR, 35)
               COMPUTE EMP-PRIME-ANCIENNETE ROUNDED =
                   EMP-SALAIRE-BASE * 5.00 / 100

      *-- Zone géographique
               COMPUTE WS-MOD = FUNCTION MOD(WS-COMPTEUR, 5) + 1
               MOVE WS-ZONE-T(WS-MOD) TO EMP-ZONE-GEO

      *-- IBAN factice (format valide FR)
               STRING 'FR76 1234 5678 9012 3456 7890 '
                   WS-COMPTEUR DELIMITED SIZE
                   INTO EMP-IBAN

      *-- Période de paie
               MOVE 2026 TO EMP-PAIE-AAAA
               MOVE 04   TO EMP-PAIE-MM

               WRITE FD-SORTIE-REC FROM WS-EMPLOYEE-RECORD
               IF WS-FS NOT = '00'
                   DISPLAY 'ERREUR ECRITURE ENR ' WS-COMPTEUR
                       ' FS=' WS-FS
               END-IF
           END-PERFORM.
