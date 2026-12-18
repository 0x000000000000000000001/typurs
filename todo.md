# Grand plan de réalisation de `typurs`

Ce document définit la feuille de route complète pour mener `typurs` au bout de son objectif : un compilateur TypeScript 7 complet en PureScript idiomatique, fonctionnel, immuable et maintenable, compilé en natif par `purust`, validé face à TypeScript 7 et capable de rivaliser avec TS7 (y compris sur de gros projets réels à la Credo) sans contorsions dictées par le backend ni déplacement de la logique métier vers la FFI.

> **Consigne pour la suite du chantier** : ne pas clore le `/goal` à un palier intermédiaire. Avancer par jalons vérifiés et mesurés jusqu'à l'ensemble des critères ci-dessous.

---

## 0. Principes et invariants non négociables

- **Idiomaticité et portabilité** : le code PureScript de `typurs` reste clair, immuable, maintenable et 100 % compatible entre le backend Rust natif (`bin/typurs`) et le backend Node portable (`tools/typurs-js.mjs`), avec parité octet pour octet sur les sorties.
- **Optimisations au bon niveau d'abstraction** : toute optimisation intervient au niveau le plus général pertinent (bibliothèques PureScript, `mu-purust`, `purescript-backend-optimizer-purust`, `purust`, ou algorithmes propres dans `typurs`). Zéro overfitting benchmark, zéro logique métier déplacée en FFI.
- **Isolation stricte des worktrees** : travailler exclusivement dans `htdocs/typurs`, `htdocs/purust`, `htdocs/mu-purust`, `htdocs/purescript-backend-optimizer-purust` et `htdocs/altbak.pub-purust`. Ne jamais modifier les checkouts principaux (`htdocs/mu`, `htdocs/purescript-backend-optimizer`, `htdocs/altbak.pub`) ni les worktrees d'autres backends.
- **Empirisme et cycles courts** : toujours profiler avant d'optimiser, valider sur Node (`make portable`) avant les builds Cargo release, vérifier les passes `purust` sur plusieurs types (`Int`, `Number` avec cas IEEE-754, `String`, `Boolean`, `Record`, ADT, `newtype`), et ne jamais lancer de benchmarks en concurrence avec une compilation.
- **Préservation de la v1.0.0** : conserver intacts `bin/typurs-v1`, ses artefacts et sa procédure d'installation.

---

## 1. État de référence actuel (`bin/typurs-opt10` vs baseline et TS7 `4ba2fafe`)

### Performances mesurées (médianes, processus frais)

| Benchmark | Baseline (`054299c0`) | Actuel (`opt10`) | TS7 (`4ba2fafe`) | Cible |
| --- | ---: | ---: | ---: | --- |
| Full Credo (`--noEmit`) | `1 342 ms` | `587,9 ms` (`581,6 ms` min) | `82,8 ms` | `< 350 ms` (Phase 1), `< 100 ms` / rivaliser avec TS7 (Phase 2) |
| 500 modules, minimal (`--emit`) | `78,2 ms` | `87,4 ms` | `89,2 ms` | `< 75 ms` (récupérer le surcoût `--threaded` et creuser l'écart) |
| 500 modules, defaultLib (`--emit`) | `68,5 ms` | `74,1 ms` | `97,8 ms` | `< 65 ms` |
| `@stablelib/int` (check + JS + `.d.ts`) | `5,49 ms` | `5,14 ms` | `6,48 ms` | `<= 5,0 ms` |
| `compare-versions` (check + JS + `.d.ts`) | `10,15 ms` | `9,56 ms` | `~8,2 ms` | `< 8,0 ms` (devant TS7) |
| `@stablelib/binary` (check + JS + `.d.ts`) | `13,58 ms` | `13,03 ms` | `8,53 ms` | `< 8,5 ms` (devant TS7) |

### Compatibilité mesurée

| Suite | État actuel | Écarts restants | Cible |
| --- | --- | --- | --- |
| Projets multi-fichiers | `742 / 742` (`100 %`) | `0` | `742 / 742` (`100 %`) |
| Corpus isolé strict ESNext | `4 543 / 4 923` (`92,3 %`, `0` falseAccept, `0` falseReject) | `380` `differentDiagnostics` (dont `24` positions seules) | `>= 4 850 / 4 923` (`~98,5-99,5 %`, `0` régression) |
| Parité Node vs Rust natif | `6 002 / 6 002` (`100 %`) | `0` | `100 %` |
| Déclarations `.d.ts` (`declarations.json`, 578 cas) | `107` concordants (`27` identiques + `80` normalisés) | `1` `typursRejected`, `15` `different` | `0` `typursRejected`, réduire `different` au minimum |
| Déclarations explicites (`explicit-declarations.json`, 355 cas) | `26` concordants | `38` `typursRejected`, `12` `different` | `<= 2` `typursRejected`, réduire `different` |
| Déclarations projets (`project-declarations.json`, 742 projets) | `213` concordants (`86` identiques + `127` normalisés) | `0` `typursRejected`, `29` `different` | réduire nettement `different` |

---

## 2. Phase 1 : Optimisations propres sur l'architecture actuelle

Objectif du jalon : ramener Full Credo vers `250-400 ms`, faire passer `compare-versions` et `@stablelib/binary` devant TS7, et regagner le surcoût `--threaded` sur `500 modules minimal`.

- [ ] **1.1 Éliminer les retraversées redondantes dans `Namespaces` et `Modules.publishScope`** (`94` échantillons CPU, `41,3 ms` mur-horloge sur `Namespaces.checkIn` dans `opt10`)
  - [ ] Analyser les 4 niveaux de récursion de `Typurs.Namespaces.checkIn` sur les namespaces imbriqués (notamment `kmp-mdoc-core.d.ts` en Phase A4 et `@types/node` en Phase A2).
  - [ ] Éviter la double/multiple qualification dans `Namespaces.purs` et `Modules.purs` (`publishScope` : `captured`, `namespace name types`, `exposed.surface.definitions` re-parcourus à chaque niveau d'imbrication).
  - [ ] Réduire les allocations de closures par nœud dans `Typurs/Modules/Qualification.purs` (`member`, `argument`, `parameter`, `rewriteTp`, `part`) et éviter de traverser inutilement quand aucun nom local/query n'est applicable (tout en préservant `NoInfer` et `TUnique`).
- [ ] **1.2 Optimiser `Typurs.Modules.linkWithIndex`** (`34` échantillons dans `opt10`)
  - [ ] Retour anticipé immédiat quand `activeSpecs = A.filter (\spec -> spec.local /= "*") dep.names` est vide (ex. tous les `export * from "..."` et imports side-effect).
  - [ ] Rendre `assignmentShape`, `properties`, `members` et `assignmentDeclarations` paresseux vis-à-vis de `assigned surface` et des specifiers effectivement demandés (ne pas résoudre `assignmentShape` pour un simple import par défaut `keyFor spec == "="`).
  - [ ] Quand `requested spec.local` fournit un petit ensemble de membres utilisés, éviter de matérialiser tout `namespaces surface` avant filtrage (et vérifier si l'exclusion `not (assigned surface)` peut être levée de façon saine).
- [ ] **1.3 Optimiser `Typurs.Umd.visible`** (`20` échantillons dans `opt10`)
  - [ ] Éviter la reconversion complète `S.slice s 0 ...` sur les fichiers `Storage::Utf16` (réutiliser le texte source déjà chargé ou éviter l'allocation inutile).
  - [ ] Réduire les scans `contains` répétés sur l'intégralité des fichiers `.d.ts` sans changer la sémantique de détection UMD (y compris `\u` et réouverture dans les scripts).
- [ ] **1.4 Supprimer le clonage atomique inutile dans `Typurs/NameIndex.rs`**
  - [ ] Passer `table` par référence (`&Offsets`) et emprunter la clé (`&str` si compatible avec l'ABI `purust`) dans `Typurs_NameIndex_position`, afin d'éliminer les millions d'`Arc::clone`/`Arc::drop` atomiques durant `Qualification.rewrite`.
- [ ] **1.5 Accélérer les petits et moyens projets (`compare-versions`, `@stablelib/binary`, `500 modules`)**
  - [ ] Profiler `@stablelib/binary` (`13,0 ms` vs `8,5 ms` TS7 : ~4,7 ms parse + ~6,3 ms check + ~1,7 ms emit) et `compare-versions` (`9,56 ms` vs `8,2 ms` TS7, dont le surcoût de `tryParallel` sur 7 petits fichiers).
  - [ ] Profiler l'écart de ~8-9 ms apparu sur `500 modules minimal` (`78 ms -> 87 ms`) suite au passage à `--threaded`.
  - [ ] Appliquer les corrections générales identifiées (dans `typurs` et/ou `purust`) jusqu'à passer devant TS7 sur `compare-versions`, `@stablelib/binary`, `@stablelib/int` et `500 modules`.
- [ ] **1.6 Jalon de contrôle Phase 1**
  - [ ] Vérifier parité Node/Rust, `test/demand-skiplib.mjs`, `test/umd-augment.mjs`, `test/conditional-cache.mjs`, `test/parallel.mjs`, `TYPURS_RESOLUTION_CACHE=0` et `TYPURS_VERIFY_COMPARISONS=1` sur Credo.
  - [ ] Mesurer Credo, 500 modules et `npm-sources` sans contention et archiver le profil `sample`.

---

## 3. Phase 2 : Le grand saut performance (cible : Credo `< 100 ms` / rivaliser avec TS7)

Objectif du jalon : attaquer les causes architecturales profondes qui séparent encore `typurs` des `83 ms` de TS7 sur Credo, tout en faisant progresser l'ensemble de l'écosystème `purust`.

- [ ] **2.1 Vérification et qualification paresseuses au niveau du symbole sur les `.d.ts`**
  - [ ] Profiler la répartition exacte des déclarations réellement atteintes par les 10 fichiers racines de Credo par rapport aux milliers de symboles exportés par `dcql`, `valibot`, `kmp-mdoc-core`, `@credo-ts/*` et `@types/node`.
  - [ ] Étendre `Typurs.Demand` du niveau fichier au niveau **déclaration/symbole** pour les fichiers `.d.ts` externes sous `--skipLibCheck` : ne vérifier, qualifier et exposer que la clôture transitive des symboles demandés depuis les fichiers racines (types, valeurs, héritages de classes/interfaces, `typeof`, augmentations `declare module` / `declare global`, exports `export =` et UMD).
  - [ ] Maintenir une détection de repli 100 % sûre (escalade vers le module complet dès qu'un motif dynamique, une réouverture globale, un `export *` non résolu ou une absence de `--skipLibCheck` l'exige).
  - [ ] Couvrir tous les cas limites par des tests différentiels dédiés face à `tools/.cache/tsc` (cycles inter-symboles, fusions d'interfaces multi-fichiers, namespaces imbriqués, `export =` + namespace, UMD, `--skipLibCheck` actif et inactif).
- [ ] **2.2 Accélération de fond du parser (`dcql` 1,16 Mo : `97,7 ms -> 20-30 ms`)**
  - [ ] Profiler le parsing isolé de `dcql/dist/index.d.mts`, `valibot/dist/index.d.mts` et `@types/node/fs.d.ts` (vérifier pourquoi `fs.d.ts` met `151 ms` avec `--noCheck`, notamment les `/// <reference>`).
  - [ ] Vérifier pourquoi `Typurs.Parser.statementList` génère une récursion profonde non-TCO (`purs_local_11_s3_rec_1_impl`) dans le code Rust émis par `purust`, et corriger la cause générale (dans `purust` ou dans la forme de boucle).
  - [ ] Réduire les clones d'état du curseur (`History` à ~30 champs) et les allocations intermédiaires dans les boucles chaudes du parser (`Parser.purs`, `Parser/Types.purs`, `Parser/Cursor.purs`).
- [ ] **2.3 Optimisations générales dans `purust` / `mu-purust` / `purescript-backend-optimizer-purust`**
  - [ ] **Refcounting hybride / réduction des atomiques en mode `--threaded`** : identifier les structures et modules strictement thread-local qui paient inutilement des `Arc` / `PerceusPtr` atomiques, et concevoir une passe générale dans `purust` (bénéfice direct sur `500 modules` et Credo).
  - [ ] **Réduction des closures et des allocations dans les parcours récursifs d'AST** : examiner le code généré par `purust` sur `Qualification.rewrite`, `Check.Structural`, `Check.Types` et `Check.TypeModel.replaceParams` (`drop_in_place<Value>`, closures capturant des arguments invariants).
  - [ ] **Coût de teardown / `drop` massif en fin de processus (`~40-50 ms` sur Credo)** : évaluer une stratégie propre et générale côté runtime `purust` (régions/arènes ou nettoyage rapide des graphes immuables en fin de CLI quand aucun destructeur à effet de bord n'est présent).
  - [ ] Valider chaque amélioration `purust` par `npm run check:conventions`, tests unitaires multi-types (`Int`, `Number`, `String`, `Boolean`, `Record`, ADT, `newtype`), `test:codegen`, `test:runtime`, `tools/build-native.sh --self-host` et benchmarks `altbak.pub-purust` vs baselines officielles de `altbak.pub/README.md`.
- [ ] **2.4 Jalon de contrôle Phase 2**
  - [ ] Mesurer le nouveau profil mur-horloge sur Full Credo (objectif `< 150 ms`, idéalement `< 100 ms` / proche ou devant TS7 `83 ms`).
  - [ ] Confirmer zéro régression sur `500 modules`, `npm-sources`, Credo sans cache (`TYPURS_RESOLUTION_CACHE=0`), `TYPURS_VERIFY_COMPARISONS=1` et les 742 projets.

---

## 4. Phase 3 : Compatibilité des diagnostics sur le corpus isolé (`4 543 / 4 923` -> `~99 %+`)

Objectif du jalon : résorber méthodiquement les `380` fichiers `differentDiagnostics` en corrigeant des causes générales en PureScript idiomatique, avec `0` régression, `0` `falseAccept` et `0` `falseReject` vérifiés par `tools/compare-corpus.mjs`.

- [ ] **3.1 Référence de départ propre**
  - [ ] Générer un rapport `tools/corpus.mjs` complet sur le binaire natif courant et vérifier `0` régression par rapport à la référence `4 543 / 4 923`.
- [ ] **3.2 Lot A : les 24 fichiers avec écarts de position uniquement**
  - [ ] `TS2678` (colonne `case` dans `switch`), `TS2348` (colonne callee sans `new`), `TS2413` (colonne index signature `static`), `TS2322` (spans d'élaboration arrow/union), `TS2345` (spans d'arguments d'appels génériques).
- [ ] **3.3 Lot B : les échanges de codes nets à fort effet de levier**
  - [ ] `TS1164` vs `TS1132` (propriété calculée dans `enum`).
  - [ ] `TS2833` vs `TS2503` (suggestion de namespace introuvable).
  - [ ] `TS2322` vs `TS2741` (membres privés/protégés ou propriété manquante sur intersections/classes).
  - [ ] `TS2345` vs `TS2739` (propriétés manquantes sur appels / paramètres rest).
  - [ ] `TS1003` vs `TS1005` (nom de type incomplet).
- [ ] **3.4 Lot C : les grands clusters sémantiques et syntaxiques**
  - [ ] `TS7006` en trop (`80` occurrences extra : inférence contextuelle de paramètres).
  - [ ] `TS2322` / `TS2345` isolés (extra ou manquants, notamment `typeRelationships` et assignabilité structurelle).
  - [ ] `conformance/parser/ecmascript5` (`24` fichiers : récupération syntaxique `TS1005` / `TS1109` / `TS1128`).
  - [ ] `destructuring` (`12` fichiers), `thisType` (`5` fichiers, incluant la différence documentée d'inférence de `this`), `typeGuards` (`5`), `classes/members` (`5`).
  - [ ] Codes manquants récurrents : `TS2300` (`23`), `TS2353` (`13`), `TS2454` (`11`), `TS2729` (`9`), `TS2526` (`8`), `TS2506` (`8`).
- [ ] **3.5 Lot D : longue traîne (`>= 4 750` vers `>= 4 850-4 900 / 4 923`)**
  - [ ] Traiter les clusters restants par ordre décroissant de généralité.
  - [ ] Pour chaque lot : ajouter des tests différentiels ciblés sous `test/`, valider sur Node puis en natif, et contrôler via `tools/compare-corpus.mjs` (`lost == 0`, `newFalseAccepts == []`).

---

## 5. Phase 4 : Parité d'émission `.d.ts` et démonstration « travail équivalent »

Objectif du jalon : rendre la génération de déclarations `.d.ts` exemplaire et consolider la crédibilité scientifique des benchmarks face à TS7.

- [ ] **4.1 Éliminer les rejets unilatéraux en mode `--declaration`**
  - [ ] Analyser et corriger la cause du rejet unique dans `bench/results/declarations.json` (`typursRejected: 1`).
  - [ ] Analyser et classer les `38` rejets unilatéraux dans `bench/results/explicit-declarations.json` et corriger leurs causes générales dans `src/Typurs/Declarations.purs` et le checker.
- [ ] **4.2 Réduire les paires `.d.ts` divergentes**
  - [ ] Traiter les `15` paires `different` de `declarations.json`, les `12` de `explicit-declarations.json` et les `29` de `project-declarations.json`.
  - [ ] Vérifier par re-consommation avec TS7 que chaque `.d.ts` émis est valide et sémantiquement équivalent.
- [ ] **4.3 Renforcer les benchmarks représentatifs à travail strictement équivalent**
  - [ ] Vérifier que les limites de couverture de chaque benchmark (bibliothèques minimales vs `defaultLib` vs `node_modules`) sont parfaitement documentées et reproductibles.
  - [ ] Si pertinent, ajouter un benchmark de projet réel supplémentaire (ou une configuration Credo à jeu de bibliothèques aligné) démontrant des gains reproductibles à travail strictement équivalent.

---

## 6. Phase 5 : Validation finale de l'écosystème, benchmarks officiels et publication

- [ ] **6.1 Validation complète de l'écosystème (dans les worktrees autorisés uniquement)**
  - [ ] `mu-purust` : `scripts/test.sh` 100 % vert.
  - [ ] `purust` : `npm run build`, `npm run check:conventions`, `npm run test:codegen`, `npm run test:runtime`, et reconstruction native + point fixe (`bash tools/build-native.sh --self-host`).
  - [ ] `altbak.pub-purust` : exécuter les benchmarks et vérifier zéro régression face aux baselines documentées dans `altbak.pub/README.md`.
- [ ] **6.2 Installation du binaire final `bin/typurs` et suite complète `typurs`**
  - [ ] Enregistrer tous les nouveaux tests (dont `test/demand-skiplib.mjs` et les nouveaux tests de régression) dans `Makefile`.
  - [ ] Compiler le binaire final `bin/typurs` (sans toucher `bin/typurs-v1`).
  - [ ] Exécuter `make test compare demo test-portable`, `node --stack_size=7168 tools/compare-hosts.mjs --emit` (parité 100 % Node vs Rust), corpus complet (`4 923`), projets (`742`), déclarations, et vérifications Credo avec `TYPURS_RESOLUTION_CACHE=0` et `TYPURS_VERIFY_COMPARISONS=1`.
- [ ] **6.3 Campagnes de benchmarks propres sans contention**
  - [ ] Régénérer toutes les séries officielles dans `bench/results/` (`credo-check`, `credo-check-repeat`, `credo-rss`, `npm-sources`, `npm-sources-repeat`, `current/emit-500`, `current/emit-500-repeat`, `current/corpus`, `projects-current`, `declarations`, `explicit-declarations`, `project-declarations`, `progress`, `uncached/*`).
  - [ ] Régénérer les graphiques SVG (`tools/gen-readme-charts.mjs`) en vérifiant la conformité à la formule automatique de couleurs des barres.
- [ ] **6.4 Documentation, vérification et nettoyage final**
  - [ ] Mettre à jour `README.md`, `BUILDING.md`, `bench/RESULTS.md` et `bench/PROGRESS.md` (sans aucun tiret cadratin).
  - [ ] Exécuter `node bench/verify.mjs --local` et confirmer 100 % de succès.
  - [ ] Supprimer les binaires intermédiaires (`bin/typurs-opt*`) et fichiers temporaires (`/tmp/typurs-*`, `/tmp/purust-native-*`).
  - [ ] Auditer `git status` et `git diff` dans `mu-purust`, `purescript-backend-optimizer-purust`, `purust` et `typurs` avant clôture.
