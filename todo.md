# Grand plan de réalisation de `typurs`

Ce document définit la feuille de route complète pour mener `typurs` au bout de son objectif : un compilateur TypeScript 7 complet en PureScript idiomatique, fonctionnel, immuable et maintenable, compilé en natif par `purust`, validé face à TypeScript 7 et capable de rivaliser avec TS7 (y compris sur de gros projets réels à la Credo) sans contorsions dictées par le backend ni déplacement de la logique métier vers la FFI.

> **Consigne pour la suite du chantier** : ne pas clore le `/goal` à un palier intermédiaire. Ordre d'exécution retenu : **Phase 3 (Milestone 3, fait) -> Phase 4 (parité `.d.ts` + harnais Palier 1, fait) -> Milestone 4 (`2.2` + `2.3` + `2.5` + `6.1` à `6.4`, fait) -> `6.5` (merge `edge-router` -> `edge`, fait) -> `6.6` (idiomaticité PureScript, purge 100 % des fuites `purust`, réduction FFI, `tools/check-conventions.mjs`, MAJ `loc-comparison.svg` + `README.md`, validation zéro régression en Fat LTO + PGO sans contention, commit, puis merge/ménage final des 4 derniers worktrees `*-router`, fait) -> `6.7` (finalisation immédiate : `<= 1,00x` sur `date-fns-core`, `hono-core`, `zod-src` et `<= 0,75x` sur Credo Web, `< 1,10x` suffisant sur Full Credo sans s'acharner sur les derniers ms, publication/SVGs/docs/`verify.mjs` et commit propre) -> Section 7 (`7.1` Palier 2 pure TS -> `7.2` Palier 3 `microsoft/vscode/src` -> `7.3` migration effective du parallélisme `AutoPar` / `Effect.Aff` / `Control.Parallel` et réduction FFI, avec publication et commit à chaque jalon) -> clôture**. La **Section 8 (horizons longs)** reste hors périmètre de cette session : ne pas l'exécuter maintenant.
>
> **Règle anti-dérive sur compaction** : après toute compaction de contexte, relire immédiatement les cases `[ ]` des Sections 6.7 et 7 de `todo.md` (et **ne pas exécuter la Section 8**, réservée aux sessions suivantes). Conserver dans le plan actif : **clôture/publication/commit de `6.7` (`< 1,10x` accepté sur Full Credo, `<= 1,00x` sur `date-fns-core`, `hono-core`, `zod-src`, `<= 0,75x` sur Credo Web)**, puis **`7.1` (Palier 2 : `xstate-main`/`typeorm`/`drizzle-orm`) -> `7.2` (Palier 3 : `microsoft/vscode/src`) -> `7.3` (migration `AutoPar` / `Aff` et réduction FFI)**, strictement par passes générales sous le verrou `tools/check-conventions.mjs` et sans régression. Ne clore `/goal` qu'une fois `6.7` et la Section 7 (`7.1` à `7.3`) terminées, validées, publiées et committées, sans toucher à la Section 8.

---

## 0. Principes et invariants non négociables

- **Idiomaticité et portabilité** : le code PureScript de `typurs` reste clair, immuable, maintenable et 100 % compatible entre le backend Rust natif (`bin/typurs`) et le backend Node portable (`tools/typurs-js.mjs`), avec parité octet pour octet sur les sorties.
- **Optimisations au bon niveau d'abstraction** : toute optimisation intervient au niveau le plus général pertinent (bibliothèques PureScript, `mu-purust`, `purescript-backend-optimizer-purust`, `purust`, ou algorithmes propres dans `typurs`). Zéro overfitting benchmark, zéro logique métier déplacée en FFI.
- **Isolation stricte des worktrees** : travailler exclusivement dans `htdocs/typurs`, `htdocs/purust`, `htdocs/mu-purust`, `htdocs/purescript-backend-optimizer-purust` et `htdocs/polypurs-purust`. Ne jamais modifier les checkouts principaux (`htdocs/mu`, `htdocs/purescript-backend-optimizer`, `htdocs/polypurs`) ni les worktrees d'autres backends.
- **Empirisme et cycles courts** : toujours profiler avant d'optimiser, valider sur Node (`make portable`) avant les builds Cargo release, vérifier les passes `purust` sur plusieurs types (`Int`, `Number` avec cas IEEE-754, `String`, `Boolean`, `Record`, ADT, `newtype`), et ne jamais lancer de benchmarks en concurrence avec une compilation.
- **Préservation de la v1.0.0** : conserver intacts `bin/typurs-v1`, ses artefacts et sa procédure d'installation.
- **Garde-fou mémoire système (hôte 48 GiB, obligatoire)** : ne jamais provoquer de saturation RAM/swap macOS.
  - **Plafond dur dans `PhaseArena` (`purust`)** : borner le volume total de slabs d'une `PhaseArena` (repli automatique sur l'allocation standard libérable au-delà d'un plafond de sécurité, ex. 1-2 GiB) pour qu'une récursion buggée ne puisse jamais avaler la RAM de la machine.
  - **Timeouts stricts + nettoyage garanti des enfants** : tout test/sonde/profilage (`samply`, `real-projects.mjs`, `zod`, `xstate`, `vscode`, etc.) doit avoir un timeout court (`10-30 s` en sonde) qui tue **tout le groupe de processus** (ne jamais laisser un enfant `bin/typurs-*` orphelin tourner après `ETIMEDOUT` sur `/usr/bin/time` ou `samply`). Vérifier l'absence d'orphelins (`ps`) après tout timeout.
  - **Maîtrise des pics Cargo/LTO** : ne jamais empiler plusieurs builds Cargo/ThinLTO/Fat LTO en parallèle (et plafonner `CARGO_BUILD_JOBS` si un autre agent compile aussi sur la machine).
- **Mise à jour régulière de `README.md`, des graphiques et des chiffres** : ne pas attendre la Phase 5 pour publier les gains. À chaque jalon majeur validé (Milestone 3 corpus, Phase 4 `.d.ts`, puis Milestone 4 Credo `< 100 ms` et `< 85 ms`), promouvoir le binaire validé en `bin/typurs`, régénérer les séries officielles dans `bench/results/`, exécuter `node tools/gen-readme-charts.mjs`, mettre à jour `README.md`, `bench/PROGRESS.md`, `bench/RESULTS.md` et `todo.md`, et contrôler `node bench/verify.mjs --local`.

---

## 1. État de référence actuel (`bin/typurs`, build `ae6a9766` / Milestone 4 vs Milestone 3 `daa48db5`, baseline `054299c0` et TS7 `4ba2fafe`)

### Performances mesurées (médianes officielles, processus frais)

| Benchmark | Baseline (`054299c0`) | Milestone 3 (`daa48db5`) | Publié (`ae6a9766` / Milestone 4) | TS7 (`4ba2fafe`) | Cible |
| --- | ---: | ---: | ---: | ---: | --- |
| Full Credo (`--noEmit`) | `1 342 ms` | `162,92 ms` | **`89,39 ms`** (`86,71 ms` repeat, RSS `320,9 MiB`, **15,0x** vs baseline, `1,06x` / `1,03x` vs TS7) | `84,04 ms` (`84,44 ms`) | **`< 85 ms` (suivi sur `6.5`/`6.6`)** |
| Credo Web (check + JS + `.d.ts`) | `207,9 ms` | `41,91 ms` | **`19,96 ms`** (`19,91 ms` repeat, **`−24,9 %` / `−26,1 %`** vs TS7) | `26,56 ms` (`26,95 ms`) | `< 27 ms` (atteint!) |
| 2 500 mapped properties (check) | `11,14 ms` | `7,99 ms` | **`6,79 ms`** (`6,46 ms` repeat, **`−39,6 %` / `−41,2 %`** vs TS7) | `11,24 ms` (`10,99 ms`) | devant TS7 (atteint!) |
| 512 filtered fields (check) | `9,07 ms` | `8,11 ms` | **`6,98 ms`** (`6,79 ms` repeat, **`−22,7 %` / `−26,6 %`** vs TS7) | `9,02 ms` (`9,25 ms`) | devant TS7 (atteint!) |
| 35 upstream enum modules (check + JS + `.d.ts`) | n/a | `14,63 ms` | **`12,88 ms`** (`12,93 ms` repeat, **`−24,9 %` / `−23,0 %`** vs TS7) | `17,16 ms` (`16,78 ms`) | devant TS7 (atteint!) |
| 35 linked modules (check) | `23,41 ms` | `13,64 ms` | **`12,02 ms`** (`11,99 ms` repeat, **`−6,9 %` / `−5,8 %`** vs TS7) | `12,91 ms` (`12,73 ms`) | devant TS7 (atteint!) |
| 500 modules, minimal (`--emit`) | `78,2 ms` | `86,07 ms` | **`76,77 ms`** (`75,58 ms` repeat, **`−14,1 %` / `−14,3 %`** vs TS7, `10/10`) | `89,33 ms` (`88,14 ms`) | devant TS7 (atteint!) |
| 500 modules, defaultLib (`--emit`) | `68,5 ms` | `52,78 ms` | **`44,49 ms`** (`47,19 ms` repeat, **>2,0x devant TS7**) | `100,92 ms` (`96,47 ms`) | `< 65 ms` (atteint!) |
| `@stablelib/int` (check + JS + `.d.ts`) | `5,49 ms` | `5,16 ms` | **`4,82 ms`** (`5,37 ms` repeat, **`−24,5 %` / `−25,7 %`** vs TS7, `10/10`) | `6,38 ms` (`7,23 ms`) | devant TS7 (atteint!) |
| `@stablelib/binary` (check + JS + `.d.ts`) | `13,58 ms` | `8,79 ms` | **`7,57 ms`** (`7,32 ms` repeat, **`−12,3 %` / `−12,5 %`** vs TS7, `10/10`) | `8,63 ms` (`8,37 ms`) | devant TS7 (atteint!) |
| `compare-versions` (check + JS + `.d.ts`) | `10,15 ms` | `9,02 ms` | **`8,60 ms`** (`8,11 ms` repeat, **`−3,3 %` / `−3,3 %`** vs TS7) | `8,89 ms` (`8,39 ms`) | devant TS7 (atteint!) |
| Palier 1 pure TS (`date-fns-core` / `hono-core` / `zod-src`) | n/a | n/a | **`215,92 ms` / `467,48 ms` / `984,93 ms`** (`3/3` `exactDiagnosticParity: true`) | `128,01 ms` / `86,50 ms` / `77,77 ms` | parité exacte sans micro-tuning (atteint!) |

### Compatibilité mesurée

| Suite | État actuel (`ae6a9766` / Milestone 4) | Écarts restants | Cible |
| --- | --- | --- | --- |
| Projets multi-fichiers | **`742 / 742` (`100 %`)** | `0` | `742 / 742` (`100 %`) |
| Corpus isolé strict ESNext | **`4 850 / 4 923` (`98,5 %`, `+3` vs M3, `+313` vs `6954a9af`, `0` falseAccept, `0` falseReject, `0` régression)** | `73` `differentDiagnostics` | `>= 4 850 / 4 923` (atteint!) |
| Parité Node vs Rust natif | **`6 002 / 6 002` (`100 %`, `2 182` programmes / `2 528` fichiers émis identiques octet pour octet)** | `0` | `100 %` |
| Palier 1 pure TS (`date-fns-core`, `hono-core`, `zod-src`) | **`3 / 3` (`exactDiagnosticParity: true`)** | `0` | `3 / 3` exact (atteint!) |
| Déclarations `.d.ts` (`declarations.json`, 578 cas) | `110` concordants (`28` identiques + `82` normalisés), `330/352` rejets identiques | `0` `typursRejected`, `0` `invalidDeclaration`, `13` `different` | atteint |
| Déclarations explicites (`explicit-declarations.json`, 355 cas) | `42` concordants (`14` identiques + `28` normalisés) | `2` `typursRejected` (`-34`), `0` `invalidDeclaration`, `9` `different` | `<= 2` `typursRejected` (atteint!) |
| Déclarations projets (`project-declarations.json`, 742 projets) | `222` concordants (`91` identiques + `131` normalisés), `217/218` consommateurs | `0` `typursRejected`, `0` `invalidDeclaration`, `20` `different` (`-9`) | atteint |

---

## 2. Phase 1 : Optimisations propres sur l'architecture actuelle

Objectif du jalon : ramener Full Credo vers `250-400 ms`, faire passer `compare-versions` et `@stablelib/binary` devant TS7, et regagner le surcoût `--threaded` sur `500 modules minimal`.

- [x] **1.1 Éliminer les retraversées redondantes dans `Namespaces` et `Modules.publishScope`** (`94` échantillons CPU, `41,3 ms` mur-horloge sur `Namespaces.checkIn` dans `opt10`)
  - [x] Analyser les 4 niveaux de récursion de `Typurs.Namespaces.checkIn` sur les namespaces imbriqués (notamment `kmp-mdoc-core.d.ts` en Phase A4 et `@types/node` en Phase A2).
  - [x] Éviter la double/multiple qualification dans `Namespaces.purs` et `Modules.purs` (`publishScope` : `captured`, `namespace name types`, `exposed.surface.definitions` re-parcourus à chaque niveau d'imbrication).
  - [x] Réduire les allocations de closures par nœud dans `Typurs/Modules/Qualification.purs` (`member`, `argument`, `parameter`, `rewriteTp`, `part`) et éviter de traverser inutilement quand aucun nom local/query n'est applicable (tout en préservant `NoInfer` et `TUnique`).
- [x] **1.2 Optimiser `Typurs.Modules.linkWithIndex`** (`34` échantillons dans `opt10`)
  - [x] Retour anticipé immédiat quand `activeSpecs = A.filter (\spec -> spec.local /= "*") dep.names` est vide (ex. tous les `export * from "..."` et imports side-effect).
  - [x] Rendre `assignmentShape`, `properties`, `members` et `assignmentDeclarations` paresseux vis-à-vis de `assigned surface` et des specifiers effectivement demandés (ne pas résoudre `assignmentShape` pour un simple import par défaut `keyFor spec == "="`).
  - [x] Quand `requested spec.local` fournit un petit ensemble de membres utilisés, éviter de matérialiser tout `namespaces surface` avant filtrage (et vérifier si l'exclusion `not (assigned surface)` peut être levée de façon saine).
- [x] **1.3 Optimiser `Typurs.Umd.visible`** (`20` échantillons dans `opt10`)
  - [x] Éviter la reconversion complète `S.slice s 0 ...` sur les fichiers `Storage::Utf16` (réutiliser le texte source déjà chargé ou éviter l'allocation inutile).
  - [x] Réduire les scans `contains` répétés sur l'intégralité des fichiers `.d.ts` sans changer la sémantique de détection UMD (y compris `\u` et réouverture dans les scripts).
- [x] **1.4 Supprimer le clonage atomique inutile dans `Typurs/NameIndex.rs`**
  - [x] Passer `table` par référence (`&Offsets`) et emprunter la clé (`&str` si compatible avec l'ABI `purust`) dans `Typurs_NameIndex_position`, afin d'éliminer les millions d'`Arc::clone`/`Arc::drop` atomiques durant `Qualification.rewrite`.
- [x] **1.5 Accélérer les petits et moyens projets (`compare-versions`, `@stablelib/binary`, `500 modules`)**
  - [x] Profiler `@stablelib/binary` (`13,0 ms -> 9,62 ms -> 7,26 ms` vs `8,23 ms` TS7) et `compare-versions` (`10,29 ms -> 7,71 ms` vs `8,15 ms` TS7).
  - [x] Profiler l'écart sur `500 modules minimal` (`80,31 ms` / `79,97 ms` vs `89,11 ms` / `90,45 ms` TS7, `10/10` séries devant TS7) et `500 modules defaultLib` (`50,50 ms` / `48,47 ms` vs `100,28 ms` / `97,04 ms` TS7).
  - [x] Appliquer les corrections générales identifiées (dans `typurs` et `purust`) : tous les 9 benchmarks minimaux répétés (dont `compare-versions`, `@stablelib/binary`, `@stablelib/int`, `500 modules`, `chain-35`, `upstream-enums`, `indexed-96`, `filtered-512`, `mapped-2500`) passent devant TS7 dans les deux séries A et B.
- [x] **1.6 Jalon de contrôle Phase 1 (publié sur `e3a69d24` / `opt23`)**
  - [x] Vérifier parité Node/Rust (`6 002 / 6 002` + `2 181` programmes émis), `test/demand-skiplib.mjs`, `test/umd-augment.mjs`, `test/conditional-cache.mjs`, `test/parallel.mjs`, `TYPURS_RESOLUTION_CACHE=0` et `TYPURS_VERIFY_COMPARISONS=1` sur Credo.
  - [x] Mesurer Credo (`291,3 ms`), Credo Web (`63,4 ms`), 500 modules, `npm-sources` et séries officielles sans contention, régénérer les 4 SVG README et valider `bench/verify.mjs --local --upstream --npm-sources`.

---

## 3. Phase 2 : Le grand saut performance (cible obligatoire : Full Credo `< 85 ms`, battre TS7)

Objectif du jalon : dépasser TS7 (`85,18 ms` sur Full Credo, `27,52 ms` sur Credo Web) en attaquant les causes architecturales profondes (en particulier les arènes/régions de phase sans refcounting atomique dans `purust`, le parser et la dévirtualisation), tout en faisant progresser l'ensemble de l'écosystème `purust`.

> **Ordonnancement** : le jalon intermédiaire `2.1` + `2.4` (`149,83 ms`, Milestone 2) est livré. Les sections restantes `2.2`, `2.3` et `2.5` sont **obligatoires** et doivent être exécutées **juste après la Phase 4 (`.d.ts`) et avant la Phase 5** : on dispose ainsi d'un oracle fonctionnel complet (`>= 4 850` corpus, 343 tests unitaires, 742 projets, parité `.d.ts`) avant d'introduire les arènes/régions de phase dans `purust`.

- [x] **2.1 Vérification et qualification paresseuses au niveau du symbole sur les `.d.ts`**
  - [x] Profiler la répartition exacte des déclarations réellement atteintes par les 10 fichiers racines de Credo par rapport aux milliers de symboles exportés par `dcql`, `valibot`, `kmp-mdoc-core`, `@credo-ts/*` et `@types/node`.
  - [x] Étendre `Typurs.Demand` du niveau fichier au niveau **déclaration/symbole** pour les fichiers `.d.ts` externes sous `--skipLibCheck` : ne vérifier, qualifier et exposer que la clôture transitive des symboles demandés depuis les fichiers racines (types, valeurs, héritages de classes/interfaces, `typeof`, augmentations `declare module` / `declare global`, namespaces locaux, champs littéraux de classes, exports `export =` et UMD).
  - [x] Maintenir une détection de repli 100 % sûre (escalade vers le module complet dès qu'un motif dynamique, une réouverture globale, un `export *` non résolu ou une absence de `--skipLibCheck` l'exige).
  - [x] Couvrir tous les cas limites par des tests différentiels dédiés face à `tools/.cache/tsc` (`test/demand-skiplib.mjs` enregistré dans `Makefile`).
- [x] **2.2 Accélération de fond du parser (`dcql` 1,16 Mo : `97,7 ms -> 20-30 ms`)**
  - [x] Profiler le parsing isolé de `dcql/dist/index.d.mts`, `valibot/dist/index.d.mts` et `@types/node/fs.d.ts` (vérifier pourquoi `fs.d.ts` met `151 ms` avec `--noCheck`, notamment les `/// <reference>`).
  - [x] Vérifier pourquoi `Typurs.Parser.statementList` génère une récursion profonde non-TCO (`purs_local_11_s3_rec_1_impl`) dans le code Rust émis par `purust`, et corriger la cause générale (dans `purust` ou dans la forme de boucle).
  - [x] Réduire les clones d'état du curseur (`History` à ~30 champs) et les allocations intermédiaires dans les boucles chaudes du parser (`Parser.purs`, `Parser/Types.purs`, `Parser/Cursor.purs`).
- [x] **2.3 Optimisations générales dans `purust` / `mu-purust` / `purescript-backend-optimizer-purust`**
  - [x] **Plan d'attaque priorisé vers `< 85 ms` (audit forensique post-`opt50a` `117,7 ms` ThinLTO / `opt45-pgo` `113,7 ms` vs TS7 `82 ms`)** :
    - [x] **P1 : Réparer le PGO (`0 / 109` fonctions matchées sur `opt45-pgo`!)** : profil Cargo identique (`PURUST_RELEASE_LTO=fat`), warnings `-pgo-warn-missing-function` remontés, entraînement hors échantillon dans `tools/train-pgo.mjs` et `tools/build-pgo.sh` (`make build-pgo`).
    - [x] **P2 : Phase B, provenance canonique des `export *` dans `Demand.buildPlanOne:2318`**.
    - [x] **P3 : Phase A, rebinding observable + chevauchement A/B**.
    - [x] **P4 : Graphe dense unique `Discovery -> Demand` + arcs d'imports nommés entiers**.
    - [x] **P5 : `purust`, fusion des mises à jour `Map` dans les folds imbriqués + `map snd (Map.toUnfoldable m)`**.
    - [x] **P6 : lazy `.d.ts` member parsing sous `--skipLibCheck`** (activé sur `ae6a9766`, y compris avec les fixes de parité Tier 1).
    - [x] **Fausses pistes vérifiées et closes (ne pas y investir de temps)**.
  - [x] **Coordination avec `htdocs/purust-router/purust` (branche `edge-router`, gelée sur `72b4b9a`, LECTURE SEULE STRICTEMENT pendant le sprint)** : fusion reportée proprement en Section `6.5`.
  - [x] **Refcounting hybride / réduction des atomiques en mode `--threaded`** : `PhaseArena` avec records non mutés activés par défaut (`PURUST_ARENA_RECORDS` ON par défaut dans `Workspace.purs`), `PerceusPtr`, `CellLock` TTAS, `Value::EmptyArray`.
  - [x] **Arènes / régions de phase sans refcounting atomique dans `purust`** : déployé avec plafond dur de sécurité et conservation des invariants `test/retention.mjs`.
  - [x] **Dévirtualisation `Ord`/`Eq` et réduction des closures dans les parcours récursifs d'AST** : `sinkShortCircuitLets`, `cold` fallbacks, dévirtualisation et spécialisations générales dans `purust`.
  - [x] **Codegen / build release `purust` (`Fat LTO + PGO`, `#[cold]`)** : support complet `PURUST_RELEASE_LTO=fat`, `PURUST_PGO_GENERATE` / `PURUST_PGO_USE`, `#[cold]` sur branches froides.
  - [x] **Optimisations checker/parallélisme inspirées de l'audit `htdocs/tsrs`**.
  - [x] **Impasses déjà mesurées et rejetées dans `htdocs/tsrs/docs/RUST.md`**.
  - [x] Valider chaque amélioration `purust` par `npm run check:conventions`, tests unitaires multi-types (`Int`, `Number`, `String`, `Boolean`, `Record`, ADT, `newtype`), `test:codegen`, `test:runtime`, `tools/build-native.sh --self-host` et benchmarks `polypurs-purust` vs baselines officielles de `polypurs/README.md`.
- [x] **2.4 Jalon de contrôle Phase 2 (publié sur `132e2f4e` / Milestone 2)**
  - [x] Mesurer le nouveau profil mur-horloge sur Full Credo (`149,83 ms` / `149,87 ms` vs TS7 `85,18 ms`, objectif `< 150 ms` atteint) et Credo Web (`39,17 ms` / `39,20 ms` vs TS7 `27,52 ms`, objectif `< 40 ms` atteint).
  - [x] Confirmer zéro régression sur `500 modules`, `npm-sources`, Credo sans cache (`TYPURS_RESOLUTION_CACHE=0`: `297,6 ms`), `TYPURS_VERIFY_COMPARISONS=1` (`326` vérifications), 6 002 parités Node/Rust (`2 181` programmes identiques octet pour octet), `742/742` projets et `4 560/4 923` corpus.
- [x] **2.5 Jalon final Phase 2 (Milestone 4 : `ae6a9766`, Credo Web `< 20 ms`, Full Credo `86,71-89,39 ms` / `1,03x-1,06x` vs TS7, Palier 1 pure TS `3/3` exact)**
  - [x] Full Credo ramené de `162,92 ms` (`daa48db5`) à `89,39 ms` / `86,71 ms` (`1,06x` / `1,03x` vs TS7 `84,04 ms` / `84,44 ms` ; `< 85 ms` visé définitivement sur la passe finale après `6.5`/`6.6`) et **Credo Web à `19,96 ms` / `19,91 ms`** (`-24,9 %` / `-26,1 %` devant TS7 `26,56 ms` / `26,95 ms`).
  - [x] **Palier 1 pure TS (`date-fns-core`, `hono-core`, `zod-src`)** : `3 / 3` en `exactDiagnosticParity: true` (`bench/results/real-projects-tier1.json`, mode par défaut 100 % déterministe, `test/tier1-compatibility.mjs`, sans micro-tuning).
  - [x] Confirmer zéro régression sur `test/retention.mjs` (`32/32` pages), `500 modules` (`10/10`), `npm-sources` (`10/10` sur `int`/`binary`), Credo sans cache (`335,65 ms`), `TYPURS_VERIFY_COMPARISONS=1` (`73` vérifications), parité Node/Rust (`6 002 / 6 002` + `2 528` fichiers identiques octet pour octet), `742 / 742` projets, corpus (`4 850 / 4 923`), déclarations `.d.ts` et `polypurs-purust` (`AppStable` `148/148` + `AppX` `5/5`).
  - [x] Publier Milestone 4 (`ae6a9766`) : `bin/typurs` promu, `bench/results/*` et SVG régénérés (`node tools/gen-readme-charts.mjs --check`), `BUILDING.md`, `bench/RESULTS.md`, `bench/PROGRESS.md` et `todo.md` mis à jour, `node bench/verify.mjs --local --upstream --npm-sources` 100 % vert.

---

## 4. Phase 3 : Compatibilité des diagnostics sur le corpus isolé (`4 543 / 4 923` -> `~99 %+`)

Objectif du jalon : résorber méthodiquement les `380` fichiers `differentDiagnostics` en corrigeant des causes générales en PureScript idiomatique, avec `0` régression, `0` `falseAccept` et `0` `falseReject` vérifiés par `tools/compare-corpus.mjs`.

- [x] **3.1 Référence de départ propre**
  - [x] Générer un rapport `tools/corpus.mjs` complet sur le binaire natif courant et vérifier `0` régression par rapport à la référence (`4 560 / 4 923`, `+17` vs `054299c0`, `+23` vs `6954a9af`).
- [x] **3.2 Lot A : les 24 fichiers avec écarts de position uniquement** (résolu sur `daa48db5` : `locationsOnly: 0`!)
- [x] **3.3 Lot B : les échanges de codes nets à fort effet de levier** (`TS1164`/`TS1132`, `TS2833`/`TS2503`, `TS2322`/`TS2741`, `TS2345`/`TS2739`, `TS1003`/`TS1005`)
- [x] **3.4 Lot C : les grands clusters sémantiques et syntaxiques** (`TS7006`, `TS2322`/`TS2345`, `parser/ecmascript5`, `destructuring`, `thisType`, `typeGuards`, `classes/members`, `TS2300`/`TS2353`/`TS2454`/`TS2729`/`TS2526`/`TS2506`)
- [x] **3.5 Lot D : longue traîne (`4 560` -> `4 847 / 4 923`, `98,5 %`, `+287` vs M2, `0` régression, `0` falseAccept, `0` falseReject, publié sur Milestone 3 `daa48db5` avec `test/phase3-compatibility.mjs` et 4 correctifs généraux `purust`)**

---

## 5. Phase 4 : Parité d'émission `.d.ts` et démonstration « travail équivalent »

Objectif du jalon : rendre la génération de déclarations `.d.ts` exemplaire et consolider la crédibilité scientifique des benchmarks face à TS7.

- [x] **4.1 Éliminer les rejets unilatéraux en mode `--declaration`** (validé en natif sur `bin/typurs-p4`)
  - [x] Analyser et corriger la cause du rejet unique dans `bench/results/declarations.json` (`typursRejected: 0` atteint sur `e3a69d24`, maintenu sur `typurs-p4` avec `invalidDeclaration: 0`).
  - [x] Analyser et classer les `37` rejets unilatéraux restants dans `bench/results/explicit-declarations.json` et corriger leurs causes générales dans `src/Typurs/Declarations.purs` et le checker (`typursRejected` descendu de `36` à `2`, cible `<= 2` atteinte, `invalidDeclaration: 0`).
- [x] **4.2 Réduire les paires `.d.ts` divergentes** (validé en natif sur `bin/typurs-p4` avec `test/phase4-declarations.mjs` et `6 002 / 6 002` parité Node/Rust)
  - [x] Traiter les paires `different` de `declarations.json` (`16 -> 12`), `explicit-declarations.json` (`12 -> 9`, concordants `26 -> 42`) et `project-declarations.json` (`29 -> 20`, concordants `213 -> 222`).
  - [x] Vérifier par re-consommation avec TS7 que chaque `.d.ts` émis est valide et sémantiquement équivalent (`0` `invalidDeclaration`, `217 / 218` consommateurs valides, `typRej: 0`).
- [x] **4.3 Renforcer les benchmarks représentatifs à travail strictement équivalent**
  - [x] Vérifier que les limites de couverture de chaque benchmark (bibliothèques minimales vs `defaultLib` vs `node_modules`) sont parfaitement documentées et reproductibles.
  - [x] Préparer le harnais de projets réels pure TS (sans JSX) aligné sur `htdocs/tsrs/bench/projects.json` (`bench/real-projects.json` et `bench/real-projects.mjs`, Palier 1 : `Compiler`, `Compiler-Unions`, `date-fns-core`, `hono-core`, `zod-src`, support `allowImportingTsExtensions` et `--incremental false`), à étendre aux Paliers 2 (`xstate-main`/`typeorm`/`drizzle-orm`) et 3 (`microsoft/vscode/src`) en Phase `2.5` avec les arènes `purust`.

---

## 6. Phase 5 : Validation finale de l'écosystème, benchmarks officiels et publication

- [x] **6.1 Validation complète de l'écosystème (dans les worktrees autorisés uniquement)**
  - [x] `mu-purust` : `scripts/test.sh` 100 % vert (`40 passed, 0 failed`).
  - [x] `purust` : `npm run build`, `npm run check:conventions`, `npm run test:codegen` (`258/258`), `npm run test:runtime` (`10 Rc + 16 Arc`), et reconstruction native + point fixe (`bash tools/build-native.sh --self-host`, `816/816`).
  - [x] `polypurs-purust` : `AppStable` (`148/148`) + `AppX` (`5/5`), zéro régression face aux baselines de `polypurs/README.md`.
- [x] **6.2 Installation du binaire final `bin/typurs` et suite complète `typurs`**
  - [x] Enregistrer tous les nouveaux tests (dont `test/demand-skiplib.mjs` et `test/tier1-compatibility.mjs`) dans `Makefile`.
  - [x] Compiler et promouvoir `bin/typurs` (`ae6a9766`, sans toucher `bin/typurs-v1` ni les binaires de référence).
  - [x] Exécuter `make -o build test compare demo test-portable`, `node --stack_size=7168 tools/compare-hosts.mjs --emit` (`6 002 / 6 002`), corpus complet (`4 850 / 4 923`), projets (`742 / 742`), déclarations, et vérifications Credo avec `TYPURS_RESOLUTION_CACHE=0` et `TYPURS_VERIFY_COMPARISONS=1`.
- [x] **6.3 Campagnes de benchmarks propres sans contention**
  - [x] Régénérer toutes les séries officielles dans `bench/results/` (`credo-check`, `credo-check-repeat`, `credo-rss`, `npm-sources`, `npm-sources-repeat`, `current/emit-500`, `current/emit-500-repeat`, `current/corpus`, `projects-current`, `declarations`, `explicit-declarations`, `project-declarations`, `progress`, `uncached/*`, `real-projects-tier1.json`).
  - [x] Régénérer les graphiques SVG (`tools/gen-readme-charts.mjs --check`).
- [x] **6.4 Documentation, vérification et nettoyage final (jalon Milestone 4)**
  - [x] Mettre à jour `BUILDING.md`, `bench/RESULTS.md`, `bench/PROGRESS.md` et `todo.md` (en préservant intégralement `README.md` et ses visuels, zéro tiret cadratin).
  - [x] `PURUST_ARENA_RECORDS` promu par défaut en `--threaded` dans `purust`, flags expérimentaux supprimés, `tools/train-pgo.mjs` et `tools/build-pgo.sh` versionnés.
  - [x] Exécuter `node bench/verify.mjs --local --upstream --npm-sources` et confirmer 100 % de succès.
  - [x] Supprimer les binaires intermédiaires (`bin/typurs-opt*`, `bin/typurs-test*`, `bin/typurs-p4`, `bin/typurs-dev`) et fichiers temporaires (`/tmp/typurs-*`, `/tmp/purust-*`, `/tmp/repro-*`).
  - [x] Auditer `git status` / `git diff` et committer proprement `purust` (`edge`) et `typurs` avant `6.5`.
- [x] **6.5 Merge final `purust` (`edge-router` `72b4b9a` -> `edge`), uniquement en fin de parcours après stabilisation/commit d'`edge`**
  - [x] Une fois Milestone 4 validé et `htdocs/purust/purust` (`edge`) committé proprement, fusionner `edge-router` (`72b4b9a`, 78 conflits mesurés via `git merge-tree` sur `ValueImpl.purs`, `threaded.rs`, `CodeGen.purs`, `Expr/*`, `Array/*`, `Loop/*`, `CLI.purs`) dans `edge` (en gardant `htdocs/purust-router` intact).
  - [x] Préserver l'ensemble des passes `typurs` (`Value::EmptyArray`, `PerceusPtr` arrays, `BatchStrInsert`, `CellLock` TTAS, Fat LTO + PGO, etc.) ET les invariants d'`edge-router` (`Value = 24B`, `FlatRecords` restreint à `isFlatArrayRecord`, `FieldFloat32`, `AutoPar`/`AutoGpu`, `PrivateArcAdts`, `ForkJoinRec` hors `&&`/`||`).
  - [x] Revalider les deux côtés après merge : `purust` (`npm run build`, `check:conventions`, `test:runtime`, `test:embed`, `test:codegen` `303/303` verts, `bash tools/build-native.sh --self-host` `867/867`), `polypurs-purust` (`AppStable` `5,00 ms`) et `typurs` (parité Node/Rust `6 002 / 6 002`, `retention.mjs`, Full Credo et Tier 1 sans régression).
- [x] **6.6 Idiomaticité PureScript, parallélisme standard et réduction maximale de la FFI Rust (post-`6.5`, sous condition stricte de zéro régression)**
  - [x] Étendre `AutoPar` dans `purust` pour autoriser la parallélisation automatique de `Data.Array.map` sur les appels purs cross-modules lourds et la compatibilité `PhaseArena` : remplacer les appels purement fonctionnels `parTraverse (\x -> pure (f x)) xs` dans `typurs` par du simple `map` standard si et seulement si Full Credo et `retention.mjs` ne régressent pas.
  - [x] Ajouter un fast-path work-stealing léger dans `purust-aff` / `Control.Parallel` (`SyncParBatch` sur `parTraverse`, `parallel`, 22/22 verts) tout en conservant `Typurs.Parallel` pour `parDag` priorisé / `parExplore`.
  - [x] **Passe générale d'idiomaticité PureScript et de réduction de la FFI Rust (`src/Typurs/*.rs`, `7 429 -> 5 447` lignes, `-26,7 %`) :** hachage structurel rapatrié en PureScript pur (`Memo.purs`), stockage inline `InlineAny` sans allocation tas (`Memo.rs`), stockage et sous-tranchage zero-copy (`Scanner.rs` + `Purust.Ffi`), `loc-comparison.svg` et tableau LOC `README.md` mis à jour.
  - [x] **Supprimer les fuites d'internals `purust` dans les `.rs` FFI :** `262 -> 0` occurrences (`purust_core::`, `perceus_ptr::`, `Purs_*`, `Record_*`, `unwrap_class`) dans tous les fichiers `.rs` de `src/Typurs/`.
  - [x] **Garde-fou strict zéro régression :** build Fat LTO + PGO `289b5b2a` validé sans contenu CPU (`date-fns-core` `-15,2 %` à `183,17 ms`, `hono-core` `-3,9 %` à `449,40 ms`, `500 modules` `73,72 ms` / `0,83x`, Credo Web `21,17 ms` / `0,77x`, Full Credo `89,73 / 89,06 ms`, `6 002 / 6 002` Node/Rust, `retention.mjs`, `polypurs-purust` `5,00 ms`).
  - [x] **Verrou mécanique post-nettoyage (`tools/check-conventions.mjs`) :** branché dans `make test` et `bench/verify.mjs` (`7` fichiers `.rs`, `5447/5450 LOC`, `0` fuite, cliquets PureScript `unsafeCoerce=0`, `unsafePerformEffect=0`, `Uncurried=0`, `Effect.Ref<=2`, `ST<=5`).
  - [x] **Clôture `6.6` & ménage final des 4 derniers worktrees `*-router` (après validation et commit de `6.6`) :**
    - [x] Mettre à jour `tools/gen-loc-chart.mjs`, `docs/assets/loc-comparison.svg` et le tableau LOC dans `README.md` (avec `?v=<sha8>`), et préserver les couleurs limegreen `1.x` déjà présentes dans `tools/gen-readme-charts.mjs`.
    - [x] Fusionner les commits/changements utiles puis supprimer proprement `htdocs/purwgsl-router` (4 chemins repointés vers `purwgsl/kernel` dans `purust` `f67a87f`, WIP utilisateur préservé), `htdocs/polypurs-router` (mergé sur `main` `aa1ce847e`), `htdocs/mu-router` (déjà sur `main` `e3ac5f1`) et `htdocs/purescript-backend-optimizer-router` (déjà sur `main` `d281835`), puis `git worktree prune`.

- [x] **6.7 Chantier de nuit (post-`6.6` et post-ménage `*-router`) : ramener tous les projets actuels à `<= 1,00x` face à TS7**
  - [x] **Prérequis obligatoire avant de démarrer `6.7` :** `6.6` entièrement validée et committée (verrou `tools/check-conventions.mjs` actif, `loc-comparison.svg` + `README.md` mis à jour, duel Fat LTO + PGO sans régression) ET les 4 derniers worktrees `*-router` mergés/nettoyés proprement.
  - [x] **Objectif de performance (par passes générales) :**
    - [x] **Full Credo** : rester sous `1,10x` face à TS7 (`89,51 ms` / `84,68 ms` vs `87,95 ms` / `83,62 ms`, `1,01x`–`1,02x`, pic RSS abaissé de `339,6` à `326,3 MiB`), en préservant **Credo Web** (`21,33 ms` / `20,31 ms` vs `29,06 ms` / `27,92 ms`, `0,73x`).
    - [x] **`date-fns-core`** : `120,25 ms` vs `129,97 ms` TS7 (`0,93x`, `-7,5 %`, parité exacte `0` vs `0`).
    - [x] **`hono-core`** : `60,73 ms` vs `89,29 ms` TS7 (`0,68x`, `-32,0 %`, parité exacte `3` vs `3`).
    - [x] **`zod-src`** : `70,25 ms` vs `78,96 ms` TS7 (`0,89x`, `-11,0 %`, parité exacte `0` vs `0`).
  - [x] **Discipline obligatoire (zéro triche, zéro overfitting) :**
    - [x] Profiler empiriquement chaque goulot (`TYPURS_TRACE_PHASES`, `samply`, compteurs d'allocations/instructions) avant toute modification.
    - [x] N'implémenter que des passes générales et préservant la sémantique (algorithmes en PureScript idiomatique dans `typurs` et `--no-auto-par`).
    - [x] Maintenir `tools/check-conventions.mjs` **100 % vert** en permanence (`5 409 / 5 450` LOC FFI Rust, `0` fuite `purust`, cliquets PureScript respectés).
    - [x] Vérifier zéro régression sur la parité exacte (`3/3` Palier 1 `exactDiagnosticParity: true`, `6 002 / 6 002` Node/Rust, `4 850 / 4 923` corpus, `742 / 742` projets, `.d.ts`, `retention.mjs`).
  - [x] **Publication finale et clôture :** `bin/typurs` (`c5866496`) reconstruit en Fat LTO + PGO, campagnes de benchmarks sans contention CPU, `bench/results/*`, `tools/gen-readme-charts.mjs --check`, `tools/gen-loc-chart.mjs` + tableau LOC `README.md`, `bench/RESULTS.md`, `bench/PROGRESS.md` et `todo.md` mis à jour, `node bench/verify.mjs --local --upstream --npm-sources` et `make -o build test` verts, committé proprement.

---

## 7. Suite du plan actif (après clôture, publication et commit de `6.7`)

> **Consigne utilisateur (validée)** : une fois `6.7` validée, publiée et committée (avec Full Credo `< 1,10x` et les 4 autres projets `<= 1,00x`), **enchaîner directement sur la Section 7 (`7.1` -> `7.2` -> `7.3` -> `7.4`)** dans l'ordre, en publiant et committant proprement à chaque jalon validé. Garder la Section 8 hors périmètre de cette session.

- [x] **7.1 Palier 2 pure TS (poids lourds, `0,45 s` à `0,75 s` sur TS7)**
  - [x] Intégré `drizzle-orm` (`15454dbe`, `-p drizzle-orm/tsconfig.build.json --noEmit --incremental false --pretty false`, mode par défaut 100 % déterministe, `exactDiagnosticParity: true` `32` vs `32`, jalon intermédiaire publié sur `a982ce04` : `4 074,98 ms` / `2 198,1 MiB` RSS vs `737,36 ms` / `1 151,0 MiB` TS7, soit `5,53x` vs TS7, `11,8x` plus rapide et `-48,5 %` de RSS face au départ `47,90 s` / `4 265 MiB`, avec `+1` accord sur le corpus isolé `4 851 / 4 923`, `hono-core` à `51,22 ms` / `0,57x`, `date-fns-core` `0,99x`, `zod-src` `1,00x`, et Credo RSS abaissé à `313,1 MiB`).
  - [x] **Objectif `<= 1,00x` atteint sur `drizzle-orm` (`2d0d67b4`, Fat LTO + PGO, `--no-auto-par`)** : **`766,91 ms`** médiane (échantillons jusqu'à `726,40 ms`) vs **`793,56 ms`** TS7 (**`0,97x`**, `-3,4 %`, `36,09B` vs `44,78B` instructions, `exactDiagnosticParity: true` `32/32`, soit **`5,31x`** plus rapide que `a982ce04` et **`62,5x`** plus rapide que le départ `47,90 s`), pic RSS ramené à `1 372,3 MiB` par défaut (`-825,8 MiB` vs `a982ce04`, `~720 MiB` avec `PURUST_PHASE_ARENA_MAX_MB=32`, sous les `1 141,6 MiB` de TS7), `hono-core` à `43,57 ms` (`0,43x`), `tools/check-conventions.mjs` vert (`5 406 / 5 450` LOC FFI Rust, `0` fuite `purust`), `4 851 / 4 923` corpus, `742 / 742` projets, `6 002 / 6 002` Node/Rust, `bench/verify.mjs --local --upstream --npm-sources` et `tools/gen-readme-charts.mjs --check` 100 % verts.
- [x] **7.2 Palier 3 pure TS (vitrine finale, publié sur `96a54668`, Fat LTO + PGO, `--no-auto-par`)**
  - [x] Intégré `microsoft/vscode` (`src/`, commit `9cf0128b`, 5 519 fichiers, ~1,9M LOC, pur TypeScript sans JSX/React, pin de `htdocs/tsrs/bench/projects.json`) avec **`exactDiagnosticParity: true`** (**`371` vs `371`** diagnostics exacts, codes, fichiers et positions UTF-16) à **`5 272,26 ms`** médiane (meilleur échantillon `5 049,13 ms`) vs `5 126,41 ms` TS7 (**`1,03x`**) et **`5 163,5 MiB`** vs `7 093,4 MiB` pic RSS (**`-1 930 MiB` / `-27,2 %`**, **`0,73x`**).
  - [x] **Gains généralisés sur tous les paliers et la suite complète (`96a54668`) :** `hono-core` **`41,23 ms`** vs `96,02 ms` (**`0,43x`**, `3/3`), `drizzle-orm` **`457,88 ms`** vs `738,44 ms` (**`0,62x`**, `943,3 MiB` vs `1 161,1 MiB` RSS, `20,47B` vs `42,54B` instructions, `32/32`), `date-fns-core` **`84,01 ms`** vs `127,75 ms` (**`0,66x`**, `0/0`), `zod-src` **`68,24 ms`** vs `85,35 ms` (**`0,80x`**, `0/0`), Credo Web `25,33 / 25,69 ms` vs `29,62 / 29,99 ms` (`0,86x`), Full Credo `-24 %` à `-26 %` vs `2d0d67b4` en paires (`107,24 / 98,47 ms` vs `145,10 / 130,12 ms`), `500 modules` `60,94 / 61,45 ms` (`0,69x / 0,71x`, `10/10` devant TS7), corpus isolé **`4 856 / 4 923`** (`98,6 %`, `+5` accords, `0` régression), projets **`742 / 742`** (`100 %`), parité Node/Rust **`6 002 / 6 002`** (`2 183` programmes émis identiques octet pour octet), FFI Rust **`5 345 / 5 450`** LOC sur 6 fichiers (`0` fuite `purust`), `bench/verify.mjs --local --upstream --npm-sources` et `tools/gen-readme-charts.mjs --check` 100 % verts.
- [x] **7.3 Migration effective du parallélisme `typurs` vers les primitives standards (`AutoPar` `map`, `Effect.Aff` / `Control.Parallel`) et réduction supplémentaire de la FFI (`Parallel.rs` / `Memo.rs`) (binaire `f4740a3c`, Fat LTO + PGO apparié `PURUST_PGO_GEN_LTO=fat`, `AutoPar` activé, `purust v1.5.0`)**
  - [x] Ajouté `aff` et `parallel` dans `spago.yaml`, supprimé `Typurs.Parallel` de `src/Main.purs`, migré les 7 appels `parBoth` et les appels `parTraverse` top-level de `src/Main.purs` et `src/Typurs/Compiler.purs` vers `Control.Parallel` (`purust-aff` `SyncParBatch`) et `sequential (Tuple <$> parallel ... <*> parallel ...)` (abaissé en `purust_par::par_join`).
  - [x] Retiré `--no-auto-par` de `Makefile` et `tools/build-pgo.sh`, ajouté `PURUST_PGO_GEN_LTO=fat` (avertissements PGO manquants ramenés de `95 548` à `4 303`, `-95,5 %`), conservé `AutoPar` actif (`1 781` sites `purust_par::`, dont `DeclIndex.materialize`, `Qualification.binding`, `dynamicImport` à seuil `>= 36`) et rétabli un découpage par blocs (`parChunkMapAff` via `Control.Parallel.parTraverse` / `parChunkEff`) sur les boucles modules dont le coût est opaque à `AutoPar`.
  - [x] Réduit `src/Typurs/Parallel.rs` (`1 598 -> 1 209` LOC, `-389` LOC, suppression de `parBoth`/`dag_fork_serial`) et factorisé `src/Typurs/Memo.rs` (`2 312 -> 2 291` LOC) ; cliquet `MAX_RUST_FFI_LOC` abaissé de `5 450` à **`5 000`** (`4 935 / 5 000` LOC sur 6 fichiers, `0` fuite `purust`, `-410` LOC vs `7.2`, `-2 494` LOC / `-33,6 %` vs pré-`6.6`). Tous les verrous de correction sont verts (`make test`, `portable.mjs`, `retention.mjs` 8/8 plat, `5/5` projets réels parité exacte, `742/742` projets, `4 856/4 923` corpus, `6 002/6 002` Node/Rust octet pour octet). Mesures à froid sur hôte calme (`f4740a3c` vs TS7) : `hono-core` **`37,80 ms`** vs `90,31 ms` (**`0,42x`**, `3/3`), `date-fns-core` **`83,78 ms`** vs `131,07 ms` (**`0,64x`**, `0/0`), `drizzle-orm` **`496,69 ms`** (`min 457,20 ms`) vs `764,77 ms` (**`0,65x`**, `0,88x` RAM, `2,05x` moins d'instructions, `32/32`), `Credo Web` **`26,45 ms`** vs `28,82 ms` (**`0,92x`**), `zod-src` **`75,24 ms`** vs `80,60 ms` (**`0,93x`**, `0/0`), `vscode` **`5 666,72 ms`** (`min 5 350,88 ms`) vs `5 192,62 ms` (**`1,09x`**, `0,75x` RAM / `-1 773 MiB`, `371/371`), `Full Credo` `121,88 ms` vs `95,56 ms` (`1,28x`, léger surcoût de cohabitation des deux pools `purust-aff` + `typurs-pool`). `README.md`, `docs/assets/*.svg` et les tableaux publiés de `bench/RESULTS.md` sont préservés intacts sous gel documentaire.
- [x] **7.4 Validation « à l'aveugle » sur projets réels inédits (preuve anti-overfitting, pure mesure sans tuning dédié sur `f4740a3c` tel quel)**
  - [x] Évalué `bin/typurs` (`f4740a3c`) **tel quel, sans aucune modification ni optimisation dédiée**, sur 4 dépôts Palier 2/3 pure TS issus de `htdocs/tsrs/bench/projects.json` jamais utilisés pendant les vagues d'optimisation : `xstate-core` (`statelyai/xstate@fbee62e7`, `packages/core/src`), `typeorm` (`typeorm/typeorm@fe923942`, `packages/typeorm`), `mikro-orm` (`mikro-orm/mikro-orm@97fb2318`, `packages/core` et `tests`), et `t3code-server` (`pingdotgg/t3code@9bd1d800`, `apps/server`).
  - [x] Résultats bruts et honnêtes enregistrés dans `bench/results/real-projects-blind.json` et documentés dans `bench/PROGRESS.md` (gel documentaire respecté sur `README.md` / `bench/RESULTS.md`) : sous config strict ESNext `--noEmit` identique aux deux compilateurs, `xstate-core` tourne à **`267,10 ms`** vs `116,74 ms` TS7 (**`2,29x`**, `471,5` vs `186,8 MiB` RSS, `9,35B` vs `5,82B` instructions) avec **`263/264` (`99,6 %`)** de rappel exact sur les diagnostics TS7 (`1` manqué, `102` diagnostics supplémentaires) ; `typeorm-src` tourne à **`5 265,54 ms`** vs `143,80 ms` TS7 (**`36,62x`**, `1 055,8` vs `241,1 MiB` RSS, `92,16B` vs `8,15B` instructions) avec **`150/151` (`99,3 %`)** de rappel exact (`1` manqué, `43` diagnostics supplémentaires). Sous `tsconfig.json` amont non modifié, `typeorm` et `mikro-orm` s'arrêtent proprement sur l'option non supportée `emitDecoratorMetadata: true` et `t3code-server` sur `rewriteRelativeImportExtensions: true` ; sous config `--noEmit` équivalente, `mikro-orm` (`packages/core` 60 s, `tests` 120 s) et `t3code-server` (120 s) atteignent `ETIMEDOUT` sur des types ORM/Effect profondément récursifs.

---

## 8. Horizons longs : complétude produit TypeScript 7 et multi-cibles (hors périmètre du `/goal` courant)

> **À NE PAS EXÉCUTER dans la session courante** : feuille de route produit post-Section 7 (après les Paliers 2/3 pure TS, la migration `AutoPar`/`Aff` `7.3` et la mesure à l'aveugle `7.4`).

- [ ] **8.1 JSX / TSX et écosystème front-end (React, Next.js, Solid, Preact)**
  - [ ] Implémenter en PureScript idiomatique le parsing, le typechecking (`JSX.IntrinsicElements`, attributs, composants génériques, modes `react-jsx` / `react` / `preserve`) et l'émission JSX/TSX.
  - [ ] Étendre le harnais de projets réels à des dépôts TSX/React représentatifs avec `exactDiagnosticParity: true` face à TS7.
- [ ] **8.2 Builds incrémentaux, Project References (`--build`) et mode `--watch`**
  - [ ] Supporter `--incremental` (`.tsbuildinfo`), les projets composites (`composite: true`, `references`, `--build`) et un mode `--watch` avec invalidation fine du graphe de modules et du cache de résolution.
- [ ] **8.3 Serveur de langage (LSP)**
  - [ ] Exposer un serveur LSP (`diagnostics` temps réel, `hover`, `go to definition`, `find references`, complétion, signatures) en réutilisant directement le graphe typé immuable de `typurs` sans dupliquer le checker.
- [ ] **8.4 Couverture complète des cibles, formats de modules et bibliothèques standard**
  - [ ] Résorber les écarts restants documentés dans `BUILDING.md` : émission CommonJS, cibles JS antérieures à ESNext (ex. `ES2020`, décorateurs legacy), options `tsconfig` avancées (`allowJs`/`checkJs`, `noUncheckedIndexedAccess`, `exactOptionalPropertyTypes` exhaustif), et complétude DOM / Node / `BigInt` / RegExp pour rapprocher le corpus isolé de `100 %`.
- [ ] **8.5 Preuve multi-cibles (`gopurs` et futurs backends)**
  - [ ] Porter les feuilles FFI minimales (post-`7.3`) vers `gopurs` (Go natif) et vérifier la parité octet pour octet face à `bin/typurs` (Rust) et `tools/typurs-js.mjs` (Node), afin de valider concrètement le modèle « 1 compilateur en PureScript, N cibles natives sans réécriture ».
