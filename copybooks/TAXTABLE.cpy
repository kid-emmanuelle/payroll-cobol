      *================================================================*
      * TAXTABLE.CPY - Table des tranches d'imposition (OCCURS/SEARCH) *
      * Barème fiscal progressif - mis à jour annuellement             *
      *================================================================*

      *----------------------------------------------------------------*
      * Table des tranches fiscales (SEARCH ALL = binaire sur clé tri) *
      *----------------------------------------------------------------*
       01  WS-TABLE-FISCALE.
           05  WS-NB-TRANCHES          PIC 9(2) VALUE 5.
           05  WS-TRANCHE OCCURS 5 TIMES
                          ASCENDING KEY IS TR-SEUIL-BAS
                          INDEXED BY IX-TRANCHE.
               10  TR-NUMERO           PIC 9(2).
               10  TR-SEUIL-BAS        PIC 9(9)V99.
               10  TR-SEUIL-HAUT       PIC 9(9)V99.
               10  TR-TAUX             PIC 9(3)V99.
               10  TR-LIBELLE          PIC X(30).

      *----------------------------------------------------------------*
      * Initialisation des tranches (valeurs barème standard France)   *
      *----------------------------------------------------------------*
       01  WS-INIT-TRANCHES.
           05  FILLER  PIC X(50) VALUE
               '010000000000999999990011Non imposable           '.
           05  FILLER  PIC X(50) VALUE
               '020000010000002757499911Tranche 11%             '.
           05  FILLER  PIC X(50) VALUE
               '030002757500007935000030Tranche 30%             '.
           05  FILLER  PIC X(50) VALUE
               '040007935001016886000041Tranche 41%             '.
           05  FILLER  PIC X(50) VALUE
               '050016886001999999999945Tranche 45%             '.

      *----------------------------------------------------------------*
      * Table des cotisations sociales par régime                      *
      *----------------------------------------------------------------*
       01  WS-TABLE-COTISATIONS.
           05  WS-COTIS-SS-SALARIAL    PIC 9(3)V99 VALUE 00.75.
           05  WS-COTIS-SS-PATRONAL    PIC 9(3)V99 VALUE 07.00.
           05  WS-COTIS-RETRAITE-TAUX  PIC 9(3)V99 VALUE 03.15.
           05  WS-COTIS-RETRAITE-COMPL PIC 9(3)V99 VALUE 04.65.
           05  WS-COTIS-CHOMAGE-TAUX   PIC 9(3)V99 VALUE 02.40.
           05  WS-COTIS-CSG-TAUX       PIC 9(3)V99 VALUE 09.20.
           05  WS-COTIS-CRDS-TAUX      PIC 9(3)V99 VALUE 00.50.
           05  WS-COTIS-PREVOYANCE     PIC 9(3)V99 VALUE 00.84.

      *----------------------------------------------------------------*
      * Table des primes d'ancienneté par palier (années)              *
      *----------------------------------------------------------------*
       01  WS-TABLE-ANCIENNETE.
           05  WS-PRIME-ANC OCCURS 8 TIMES
                            INDEXED BY IX-ANC.
               10  ANC-SEUIL-ANS       PIC 9(3).
               10  ANC-TAUX-PRIME      PIC 9(3)V99.
               10  ANC-LIBELLE         PIC X(20).

      *----------------------------------------------------------------*
      * Table zones géographiques (majorations)                        *
      *----------------------------------------------------------------*
       01  WS-TABLE-ZONES.
           05  WS-ZONE OCCURS 5 TIMES
                       INDEXED BY IX-ZONE.
               10  ZONE-CODE           PIC X(3).
               10  ZONE-MAJORATION     PIC 9(3)V99.
               10  ZONE-LIBELLE        PIC X(20).
