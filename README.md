# Système de Traitement de Paie COBOL

Système batch de paie conçu pour traiter plus de **10 000 enregistrements employés** sur mainframe IBM z/OS, avec calcul automatique des salaires bruts/nets, gestion fiscale progressive et génération de rapports mensuels.

---

## Structure du projet

```
payroll-cobol/
├── src/
│   ├── PAIEPROC.cbl      Programme principal (orchestration batch)
│   ├── CALCSALR.cbl      Sous-programme calcul salaire (CALL dynamique)
│   ├── PAIERAPT.cbl      Sous-programme génération rapport 133 col.
│   └── GENDATAP.cbl      Générateur de données de test (12 000 enreg.)
├── copybooks/
│   ├── EMPRECORD.cpy     Enregistrement employé (250 octets fixes)
│   ├── VSAMREC.cpy       Enregistrement VSAM KSDS résultats paie
│   ├── TAXTABLE.cpy      Tables fiscales OCCURS/SEARCH ALL
│   └── ERRHAND.cpy       Codes erreurs, compteurs, limites métier
├── jcl/
│   ├── PAIEJOB.jcl       JCL principal (compile + sort + exécute)
│   └── GENDATA.jcl       JCL génération données de test
└── README.md
```

---

## Architecture

### Flux de traitement

```
Fichier séquentiel EMPINPUT (FB, LRECL=250)
        │
        ▼ SORT par EMP-ID (DFSORT)
        │
        ▼ PAIEPROC (programme principal)
        ├── Lecture séquentielle
        ├── Validation 9 contrôles métier
        ├── CALL → CALCSALR (calcul salaire)
        │         ├── Salaire brut (base + heures sup majorées 25%)
        │         ├── Cotisations sociales (SS, retraite, chômage, CSG/CRDS)
        │         └── Impôt progressif par tranches (OCCURS 5)
        ├── WRITE → VSAM KSDS (clé EMP-ID + PÉRIODE)
        ├── WRITE → Fichier rejets (enregistrements invalides)
        └── CALL → PAIERAPT (rapport de synthèse 133 colonnes)
```

### Fichiers produits

| Fichier     | Organisation | Usage |
|-------------|-------------|-------|
| EMPINPUT    | SEQ FB/250  | Entrée employés |
| PAIEVSAM    | VSAM KSDS   | Résultats paie indexés |
| PAIERAPT    | SEQ VB/137  | Rapport mensuel 133 col. |
| PAIELOG     | SEQ VB/154  | Log des traitements |
| PAIEREJ     | SEQ FB/250  | Enregistrements rejetés |

---

## Copybooks détaillés

### EMPRECORD.cpy — Enregistrement employé (250 octets)

| Champ | Type | Description |
|-------|------|-------------|
| EMP-ID | PIC 9(8) | Identifiant unique |
| EMP-SALAIRE-BASE | PIC 9(8)V99 | Salaire mensuel brut contractuel |
| EMP-TAUX-HORAIRE | PIC 9(5)V99 | Taux horaire pour calcul heures |
| EMP-HEURES-SUP | PIC 9(3)V99 | Heures supplémentaires du mois |
| EMP-STATUT | PIC X(1) | A=Actif, I=Inactif, S=Suspendu |
| EMP-CATEGORIE-FISCALE | PIC 9(2) | Code régime fiscal |
| EMP-NB-PARTS-FISCALES | PIC 9(2)V5 | Quotient familial (0.5 à 5.0) |
| EMP-ZONE-GEO | PIC X(3) | MTR/IDF/DOM/TOM/INT |

### VSAMREC.cpy — Enregistrement VSAM

- **Clé primaire** : `VSAM-EMP-ID (8) + VSAM-PERIODE (6)` = 14 octets
- **Clé alternative** : `VSAM-DEPARTEMENT` (avec doublons)
- Tous les montants en `COMP-3` (packed decimal) pour performance

### TAXTABLE.cpy — Tables fiscales

| Table | Mécanisme | Usage |
|-------|-----------|-------|
| WS-TABLE-FISCALE | OCCURS 5 / ASCENDING KEY | Tranches IR 0/11/30/41/45% |
| WS-TABLE-COTISATIONS | PIC | Taux SS, retraite, CSG/CRDS |
| WS-TABLE-ANCIENNETE | OCCURS 8 | Primes 0→15% selon palier |
| WS-TABLE-ZONES | OCCURS 5 | Majorations géographiques |

---

## Calculs métier

### Salaire brut
```
Brut = (Heures normales × Taux horaire × Majoration zone)
     + (Heures sup × Taux horaire × 1,25)
     + Prime ancienneté
```

### Cotisations salariales (taux 2026)

| Cotisation | Taux salarial |
|-----------|--------------|
| Sécurité Sociale | 0,75% (sur plafond SS = 3 666 €) |
| Retraite base + compl. | 7,80% |
| Assurance chômage | 2,40% |
| CSG | 9,20% (assiette 98,25%) |
| CRDS | 0,50% (assiette 98,25%) |
| Mutuelle | paramétré par employé |
| Prévoyance | 0,84% |

### Impôt sur le revenu (barème progressif)
```
Base imposable annuelle = (Net avant IR × 12) × 90%
Base par part = Base / Nb parts fiscales
Impôt annuel = Σ (Tranche_i × Taux_i) × Nb parts
Impôt mensuel = Impôt annuel / 12
```

---

## Validations et gestion des erreurs

### Contrôles à l'entrée (2100-VALIDER-ENREGISTREMENT)
1. Statut employé = 'A' (actif)
2. Salaire de base > 0 et ≤ 99 999 999,99
3. Taux horaire > 0
4. Heures normales ∈ [0 ; 173,33]
5. Heures supplémentaires ≤ 220
6. Catégorie fiscale ∈ [1 ; 99]
7. Parts fiscales ∈ [0,5 ; 5,0]
8. Période de paie AAAA ∈ [2000 ; 2099], MM ∈ [1 ; 12]

### Codes retour JCL
| RC | Signification |
|----|---------------|
| 0  | Succès complet |
| 4  | Rejets ou aucun traitement |
| 8  | Plus de 1 000 erreurs techniques |
| 12 | Erreur ouverture fichiers |
| 16 | Erreur fatale |

---

## Exécution

### 1. Générer les données de test (12 000 employés)
```jcl
SUBMIT SYS.PAIE.JCL(GENDATA)
```

### 2. Lancer le traitement mensuel
```jcl
SUBMIT SYS.PAIE.JCL(PAIEJOB)
```
Remplacer `&PERIODE` par le membre voulu, ex. `202604` pour avril 2026.

### Performances attendues
- 10 000 enregistrements : ~2–5 min CPU (dépend du profil VSAM)
- Mémoire : REGION=0M recommandé (utilisation effective ~64 Mo)
- SORT DFSORT : tri préalable obligatoire pour éviter les conflits de clés VSAM

---

## Prérequis
- IBM Enterprise COBOL 6.x pour z/OS
- DFSORT ou SYNCSORT
- VSAM (IDCAMS pour la définition du cluster)
- Bibliothèque de copybooks : `SYS.PAIE.COPYLIB`
- Bibliothèque sources : `SYS.PAIE.SRC`
- Bibliothèque load : `SYS.PAIE.LOADLIB`
