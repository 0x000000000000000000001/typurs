# Grand plan de réalisation de `typurs`

Ce document définit la feuille de route complète pour mener `typurs` au bout de son objectif : un compilateur TypeScript 7 complet en PureScript idiomatique, fonctionnel, immuable et maintenable, compilé en natif par `purust`, validé face à TypeScript 7 et capable de rivaliser avec TS7 (y compris sur de gros projets réels à la Credo) sans contorsions dictées par le backend ni déplacement de la logique métier vers la FFI.

> **Consigne pour la suite du chantier** : ne pas clore le `/goal` à un palier intermédiaire. Ordre d'exécution retenu : **Phase 3 (Milestone 3, fait) -> Phase 4 (parité `.d.ts` + harnais Palier 1, fait sur `typurs-p4`) -> Phase 2 suite EN COURS (`2.2` + `2.3` + `2.5` : arènes/régions de phase sans atomiques dans `purust`, refcounting hybride, parser, dévirtualisation `Ord`/`Eq`, Fat LTO + PGO, `#[cold]`, `lazy-members`/`splitcheck`, avec objectif obligatoire Full Credo `< 85 ms` pour battre TS7 + Paliers 1/2/3 pure TS jusqu'à `microsoft/vscode/src`, Milestone 4) -> Phase 5 (validation finale de l'écosystème et clôture)**.
>
> **Règle anti-dérive sur compaction** : après toute compaction de contexte, relire immédiatement les cases `[ ]` de `todo.md` (notamment `2.2`, `2.3` et `2.5`) et conserver explicitement dans le plan actif la **trajectoire priorisée vers `< 85 ms`** issue de l'audit forensique (`opt50a` `117,7 ms` ThinLTO nu, `opt45-pgo` `113,7 ms` Fat LTO sans PGO effectif) : **(1) réparer le PGO (`0/109` fonctions matchées sur `opt45-pgo` à cause du mismatch `PURUST_RELEASE_LTO=off` vs `fat`, préserver les warnings `-pgo-warn-missing-function`, entraîner hors échantillon avec 2-3 vrais gros projets `.d.ts` + garde-fou ARM64)**, **(2) provenance canonique des `export *` dans `Demand.buildPlanOne` pour rétrécir les SCC (sonde JS d'abord)**, **(3) Phase A observable + chevauchement A/B**, **(4) graphe dense unique `Discovery -> Demand` + arcs d'imports nommés entiers**, **(5) fusion des mises à jour `Map` dans les folds imbriqués dans `purust`**, **(6) lazy `.d.ts` member parsing sous `--skipLibCheck` (inspiré de `tsrs/notes/mem-lazy-dts-build.md`)**, plus **Full Credo `< 85 ms`**, **Credo Web `< 27 ms`** (atteint : `23,5 ms`) et les **3 paliers pure TS (`Compiler`, `Compiler-Unions`, `date-fns`/`Hono`/`Zod`, `xstate`/`typeorm`/`drizzle-orm`, `microsoft/vscode/src`)**. Ne jamais modifier `htdocs/purust-router` (lecture seule uniquement). Ne jamais passer à la Phase 5 ni clore `/goal` tant que `2.2`, `2.3` et `2.5` ne sont pas réalisés et validés.

---

## 0. Principes et invariants non négociables

- **Idiomaticité et portabilité** : le code PureScript de `typurs` reste clair, immuable, maintenable et 100 % compatible entre le backend Rust natif (`bin/typurs`) et le backend Node portable (`tools/typurs-js.mjs`), avec parité octet pour octet sur les sorties.
- **Optimisations au bon niveau d'abstraction** : toute optimisation intervient au niveau le plus général pertinent (bibliothèques PureScript, `mu-purust`, `purescript-backend-optimizer-purust`, `purust`, ou algorithmes propres dans `typurs`). Zéro overfitting benchmark, zéro logique métier déplacée en FFI.
- **Isolation stricte des worktrees** : travailler exclusivement dans `htdocs/typurs`, `htdocs/purust`, `htdocs/mu-purust`, `htdocs/purescript-backend-optimizer-purust` et `htdocs/altbak.pub-purust`. Ne jamais modifier les checkouts principaux (`htdocs/mu`, `htdocs/purescript-backend-optimizer`, `htdocs/altbak.pub`) ni les worktrees d'autres backends.
- **Empirisme et cycles courts** : toujours profiler avant d'optimiser, valider sur Node (`make portable`) avant les builds Cargo release, vérifier les passes `purust` sur plusieurs types (`Int`, `Number` avec cas IEEE-754, `String`, `Boolean`, `Record`, ADT, `newtype`), et ne jamais lancer de benchmarks en concurrence avec une compilation.
- **Préservation de la v1.0.0** : conserver intacts `bin/typurs-v1`, ses artefacts et sa procédure d'installation.
- **Garde-fou mémoire système (hôte 48 GiB, obligatoire)** : ne jamais provoquer de saturation RAM/swap macOS.
  - **Plafond dur dans `PhaseArena` (`purust`)** : borner le volume total de slabs d'une `PhaseArena` (repli automatique sur l'allocation standard libérable au-delà d'un plafond de sécurité, ex. 1-2 GiB) pour qu'une récursion buggée ne puisse jamais avaler la RAM de la machine.
  - **Timeouts stricts + nettoyage garanti des enfants** : tout test/sonde/profilage (`samply`, `real-projects.mjs`, `zod`, `xstate`, `vscode`, etc.) doit avoir un timeout court (`10-30 s` en sonde) qui tue **tout le groupe de processus** (ne jamais laisser un enfant `bin/typurs-*` orphelin tourner après `ETIMEDOUT` sur `/usr/bin/time` ou `samply`). Vérifier l'absence d'orphelins (`ps`) après tout timeout.
  - **Maîtrise des pics Cargo/LTO** : ne jamais empiler plusieurs builds Cargo/ThinLTO/Fat LTO en parallèle (et plafonner `CARGO_BUILD_JOBS` si un autre agent compile aussi sur la machine).
- **Mise à jour régulière de `README.md`, des graphiques et des chiffres** : ne pas attendre la Phase 5 pour publier les gains. À chaque jalon majeur validé (Milestone 3 corpus, Phase 4 `.d.ts`, puis Milestone 4 Credo `< 100 ms` et `< 85 ms`), promouvoir le binaire validé en `bin/typurs`, régénérer les séries officielles dans `bench/results/`, exécuter `node tools/gen-readme-charts.mjs`, mettre à jour `README.md`, `bench/PROGRESS.md`, `bench/RESULTS.md` et `todo.md`, et contrôler `node bench/verify.mjs --local`.

---

## 1. État de référence actuel (`bin/typurs`, build `daa48db5` / Milestone 3 vs Milestone 2 `132e2f4e`, baseline `054299c0` et TS7 `4ba2fafe`)

### Performances mesurées (médianes officielles, processus frais)

| Benchmark | Baseline (`054299c0`) | Milestone 2 (`132e2f4e`) | Publié (`daa48db5` / Milestone 3) | TS7 (`4ba2fafe`) | Cible |
| --- | ---: | ---: | ---: | ---: | --- |
| Full Credo (`--noEmit`) | `1 342 ms` | `149,83 ms` | **`162,92 ms`** (`163,39 ms` repeat, RSS `254,4 MiB`, **8,2x** vs baseline) | `84,29 ms` | **cible obligatoire Milestone 4 : `< 85 ms` (battre TS7 via arènes `purust` + `2.2`/`2.3`)** |
| Credo Web (check + JS + `.d.ts`) | `207,9 ms` | `39,17 ms` | **`41,91 ms`** (`41,90 ms` repeat, RSS `95,8 MiB`) | `28,07 ms` | **cible Milestone 4 : `< 27 ms` (battre TS7)** |
| 2 500 mapped properties (check) | `11,14 ms` | `6,61 ms` | **`7,99 ms`** (`8,60 ms` repeat, **`−33,3 %` / `−32,0 %`** vs TS7) | `11,98 ms` | devant TS7 (atteint!) |
| 512 filtered fields (check) | `9,07 ms` | `6,40 ms` | **`8,11 ms`** (`8,83 ms` repeat, **`−20,8 %` / `−25,9 %`** vs TS7) | `10,24 ms` | devant TS7 (atteint!) |
| 35 upstream enum modules (check + JS + `.d.ts`) | n/a | `12,24 ms` | **`14,63 ms`** (`13,57 ms` repeat, **`−21,7 %` / `−20,9 %`** vs TS7) | `18,68 ms` | devant TS7 (atteint!) |
| 96 indexed records (check) | n/a | `5,60 ms` | **`7,79 ms`** (`7,97 ms` repeat, **`−16,2 %` / `−16,7 %`** vs TS7) | `9,30 ms` | devant TS7 (atteint!) |
| 35 linked modules (check) | `23,41 ms` | `12,07 ms` | `13,64 ms` (`13,85 ms` repeat) | `12,90 ms` | repasser devant TS7 en Milestone 4 |
| 500 modules, minimal (`--emit`) | `78,2 ms` | `80,31 ms` | **`86,07 ms`** (`85,84 ms` repeat, `−2,9 %` / `−6,7 %` vs TS7) | `88,65 ms` | devant TS7 (atteint!) |
| 500 modules, defaultLib (`--emit`) | `68,5 ms` | `50,50 ms` | **`52,78 ms`** (`51,63 ms` repeat, **1,9x devant TS7**) | `100,67 ms` | `< 65 ms` (atteint!) |
| `@stablelib/int` (check + JS + `.d.ts`) | `5,49 ms` | `4,50 ms` | **`5,16 ms`** (`4,93 ms` repeat, **`−20,0 %` / `−20,2 %`** vs TS7) | `6,45 ms` | devant TS7 (atteint!) |
| `@stablelib/binary` (check + JS + `.d.ts`) | `13,58 ms` | `7,26 ms` | `8,79 ms` (`8,65 ms` repeat) | `8,86 ms` | repasser devant TS7 en Milestone 4 |
| `compare-versions` (check + JS + `.d.ts`) | `10,15 ms` | `7,71 ms` | `9,02 ms` (`8,76 ms` repeat) | `8,26 ms` | repasser devant TS7 en Milestone 4 |

### Compatibilité mesurée

| Suite | État actuel (`daa48db5` / Milestone 3) | Écarts restants | Cible |
| --- | --- | --- | --- |
| Projets multi-fichiers | **`742 / 742` (`100 %`)** | `0` | `742 / 742` (`100 %`) |
| Corpus isolé strict ESNext | **`4 847 / 4 923` (`98,5 %`, `+287` vs M2, `+304` vs `054299c0`, `+310` vs `6954a9af`, `0` falseAccept, `0` falseReject, `0` régression)** | `76` `differentDiagnostics` | `>= 4 850 / 4 923` (quasi atteint, `+1` avec `subtypingWithNumericIndexer5.ts`) |
| Parité Node vs Rust natif | **`6 002 / 6 002` (`100 %`, `2 182` programmes / `2 528` fichiers émis identiques octet pour octet)** | `0` | `100 %` |
| Déclarations `.d.ts` (`declarations.json`, 578 cas) | `107` concordants (`27` identiques + `80` normalisés), `330/352` rejets identiques | `0` `typursRejected` (atteint), `16` `different` | `0` `typursRejected`, réduire `different` au minimum |
| Déclarations explicites (`explicit-declarations.json`, 355 cas) | `26` concordants (`175` paires importées) | `36` `typursRejected` (`-1`), `12` `different` | `<= 2` `typursRejected`, réduire `different` |
| Déclarations projets (`project-declarations.json`, 742 projets) | `213` concordants (`86` identiques + `127` normalisés) | `0` `typursRejected`, `29` `different` | réduire nettement `different` |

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
- [ ] **2.2 Accélération de fond du parser (`dcql` 1,16 Mo : `97,7 ms -> 20-30 ms`)**
  - [ ] Profiler le parsing isolé de `dcql/dist/index.d.mts`, `valibot/dist/index.d.mts` et `@types/node/fs.d.ts` (vérifier pourquoi `fs.d.ts` met `151 ms` avec `--noCheck`, notamment les `/// <reference>`).
  - [ ] Vérifier pourquoi `Typurs.Parser.statementList` génère une récursion profonde non-TCO (`purs_local_11_s3_rec_1_impl`) dans le code Rust émis par `purust`, et corriger la cause générale (dans `purust` ou dans la forme de boucle).
  - [ ] Réduire les clones d'état du curseur (`History` à ~30 champs) et les allocations intermédiaires dans les boucles chaudes du parser (`Parser.purs`, `Parser/Types.purs`, `Parser/Cursor.purs`).
- [ ] **2.3 Optimisations générales dans `purust` / `mu-purust` / `purescript-backend-optimizer-purust`**
  - [ ] **Plan d'attaque priorisé vers `< 85 ms` (audit forensique post-`opt50a` `117,7 ms` ThinLTO / `opt45-pgo` `113,7 ms` vs TS7 `82 ms`)** :
    - [ ] **P1 : Réparer le PGO (`0 / 109` fonctions matchées sur `opt45-pgo`!)** : `PURUST_PGO_GENERATE` avec `PURUST_RELEASE_LTO=off` (`codegen-units = 64`, `incremental = true` dans `Workspace.purs:232`) vs `PURUST_PGO_USE` avec `PURUST_RELEASE_LTO=fat` (`codegen-units = 1`, `incremental = false` dans `Workspace.purs:231`) change le mangling de 100 % des crates (`3 168` warnings `no profile data available` dans `.fingerprint/Purs_Typurs_Demand-...`, masqués par `Host/Cargo.rs:58-71` et `Host/Cargo.js` quand `cargo` réussit). Corriger pour utiliser exactement le même profil Cargo (ou profil `fat` + override `-Clto=thin` en gen via `RUSTFLAGS`, validé sur un mini workspace multi-crates, cf. `tsrs/notes/perf-pgo.md:145-166`), remonter les warnings `-pgo-warn-missing-function` même en cas de succès, enrichir le jeu d'entraînement PGO hors échantillon avec 2-3 vrais projets indépendants riches en `.d.ts` / `--skipLibCheck` (vérifier les codes retour dans `train-pgo.mjs`), et contrôler Thin nu vs Fat nu vs Fat+PGO sur une même révision (vérifier aussi l'absence de dé-vectorisation ARM64 sur `Clone` manuel, cf. `tsrs/notes/perf-arm64-pgo-bolt.md`). Gain attendu : **`4 à 9 ms+`**.
    - [ ] **P2 : Phase B, provenance canonique des `export *` dans `Demand.buildPlanOne:2318` (sonde JS rapide d'abord)** : `buildStarBarrelIndex` connaît déjà la provenance par symbole, mais `buildPlanOne` garde toute arête étoilée dès que sa cible est active ailleurs (`Set.member tk activeSet`), recréant des faux cycles et gonflant les SCC (`Compiler.purs:1607`). Résoudre la provenance avant le checker (évite le doublement des `expansions` de `#@exp#`) ; sonder d'abord en JS sans build Rust la réduction réelle des SCC (dont `dag-cyc(124)`) et du chemin critique. Gain attendu : **`6 à 11 ms`** si les SCC rétrécissent nettement.
    - [ ] **P3 : Phase A (`~2,3` cœurs actifs sur 10 P-cores), rebinding observable + chevauchement A/B** : remplacer la fermeture transitive grossière de `needsPass2` (`Compiler.purs:1283-1337`, attention à `Cycles.same` incomplet) par un résumé des entrées effectivement observées lors du binding, et lancer dès A1 sur les workers inoccupés les sous-graphes Phase B prouvés indépendants des globals (`StubPhase.isPureIndependentDecl`, `readsPhaseBShared`, `Checker.signatureInputs`). Sonder d'abord en JS les motifs d'invalidation des 21 globals + 19 non-globals rejoués. Gain attendu : **`5 à 8 ms`**.
    - [ ] **P4 : Graphe dense unique `Discovery -> Demand` + arcs d'imports nommés entiers** : conserver un `DiscoveryGraph` indexé par entiers depuis `walkDiscoveredBfs` (`~3 ms` séquentiels) jusqu'à `Demand` (sans reconstruire `Map -> Array -> Index`), geler `SharedMap` par shards, étendre les IDs denses aux imports nommés simples (`Demand.toSplitPreRef`), et filtrer les deltas vides dès `enqueueEdgeTop`. Gain attendu : **`5 à 8 ms`**.
    - [ ] **P5 : `purust`, fusion des mises à jour `Map` dans les folds imbriqués + `map snd (Map.toUnfoldable m)`** : généraliser `EmitFoldMapBatch.purs` / `EmitFoldRecAcc.purs` / `AvlVecOps.purs` pour accumuler les petits deltas successifs de `loadBatchParallel`/`tryDagSegment` dans un builder commun avant fusion finale, et fusionner `map snd (Map.toUnfoldable m)` vers `__purust_map_values_to_array`. Gain attendu : **`3 à 7 ms`**.
    - [ ] **P6 (complément `Discovery`, inspiré de `tsrs/notes/mem-lazy-dts-build.md`) : lazy `.d.ts` member parsing sous `--skipLibCheck`** : sauter au brace-matching les corps `{ ... }` des interfaces/classes/namespaces dans les `.d.ts` externes pendant `Discovery` pour ne parser que les déclarations retenues par `Demand` (`-19 %` instructions et `-33 % à -39 %` RSS dans `tsrs`).
    - [ ] **Fausses pistes vérifiées et closes (ne pas y investir de temps)** : le teardown rapide (`res.keep` + `System.rs` `_exit`) contourne déjà `PhaseArenaGuard::drop` en CLI normale (`~6,8 ms` = coût processus/Mach-O résiduel) ; `187/193` samples `__open` viennent des vraies lectures uniques de `readInput` (les 63 fichiers d'écart avec TS7 sont les 63 libs `bundled:///libs/`).
  - [ ] **Coordination avec `htdocs/purust-router/purust` (branche `edge-router`, gelée sur `72b4b9a`, LECTURE SEULE STRICTEMENT pendant le sprint)** : Phases 17 et 18 de `todo3.md` sont terminées et `purust-router` est gelé (`72b4b9a`, `Value = 24B`, 266/266 `test:codegen`, 16/16 Bend 2). Ne **pas** fusionner pendant le sprint `< 85 ms` (`git merge-tree` compte 151 fichiers en overlap et 78 conflits dans `ValueImpl.purs`, `threaded.rs`, `CodeGen.purs`, `Expr/*`, `Array/*`, `Loop/*`, `CLI.purs`, et le gain sur `typurs` est marginal : `RoSendPtr ≈ 0 ms`, `FlatRecords ≈ 0,5-2 ms`). Éviter de dupliquer `FlatRecords`/`NativeArrayOwner` sur `edge`, et reporter la fusion propre `edge-router -> edge` en fin de parcours (Section `6.5`).
  - [ ] **Refcounting hybride / réduction des atomiques en mode `--threaded`** : identifier les structures et modules strictement thread-local qui paient inutilement des `Arc` / `PerceusPtr` atomiques, et concevoir une passe générale dans `purust` (bénéfice direct sur `500 modules` et Credo).
  - [ ] **Arènes / régions de phase sans refcounting atomique dans `purust`** : s'appuyer sur `Purust.Opt.ArenaRegion` et l'immutabilité garantie par PureScript pour allouer en bump pointer les graphes immuables par phase (`AST`, `Type`, `Surface`), éliminer les atomiques en lecture multi-thread et les `drop` individuels en fin de CLI (tout en préservant les invariants de rétention mémoire sur les tests `pages at exit`).
  - [ ] **Dévirtualisation `Ord`/`Eq` et réduction des closures dans les parcours récursifs d'AST** : éliminer les appels indirects `.compare.invoke` / `.eq.invoke` et examiner le code généré par `purust` sur `Qualification.rewrite`, `Check.Structural`, `Check.Types` et `Check.TypeModel.replaceParams` (`drop_in_place<Value>`, closures capturant des arguments invariants).
  - [ ] **Codegen / build release `purust` (`Fat LTO + PGO`, `#[cold]`)** : ajouter le support général de `lto = "fat"` (`codegen-units = 1`), PGO (`-Cprofile-generate` / `-Cprofile-use` : mesuré à `-13 à -14 %` d'instructions et `-10 à -23 %` mur-horloge dans `htdocs/tsrs/notes/perf-pgo.md`) et `#[cold]` sur les branches d'erreur / slow-paths du parser (`-10 %` d'instructions dans `htdocs/tsrs/notes/perf-parse.md`).
  - [ ] **Optimisations checker/parallélisme inspirées de l'audit `htdocs/tsrs`** : évaluer `lazy-members` (matérialisation à la demande des membres d'un type générique instancié), mémoïsation des appels génériques répétés et des parcours de flow (`htdocs/tsrs/notes/perf-checker-algorithms.md`), et découpage parallèle des très gros `.d.ts` type `dcql` (`htdocs/tsrs/crates/tsrs_compiler/src/splitcheck.rs`).
  - [ ] **Impasses déjà mesurées et rejetées dans `htdocs/tsrs/docs/RUST.md` (ne pas tenter sans nouvelle preuve)** : interning global des identifiants (`+9 %` au parsing), compression de pointeurs 32 bits (`+6,5 %` d'instructions pour `-14 %` RAM), champ hash précalculé sur chaque identifiant (`FxHash` < `1,4 %`), et `madvise`/`munmap` multi-thread avant sortie (TLB shootdowns).
  - [ ] Valider chaque amélioration `purust` par `npm run check:conventions`, tests unitaires multi-types (`Int`, `Number`, `String`, `Boolean`, `Record`, ADT, `newtype`), `test:codegen`, `test:runtime`, `tools/build-native.sh --self-host` et benchmarks `altbak.pub-purust` vs baselines officielles de `altbak.pub/README.md`.
- [x] **2.4 Jalon de contrôle Phase 2 (publié sur `132e2f4e` / Milestone 2)**
  - [x] Mesurer le nouveau profil mur-horloge sur Full Credo (`149,83 ms` / `149,87 ms` vs TS7 `85,18 ms`, objectif `< 150 ms` atteint) et Credo Web (`39,17 ms` / `39,20 ms` vs TS7 `27,52 ms`, objectif `< 40 ms` atteint).
  - [x] Confirmer zéro régression sur `500 modules`, `npm-sources`, Credo sans cache (`TYPURS_RESOLUTION_CACHE=0`: `297,6 ms`), `TYPURS_VERIFY_COMPARISONS=1` (`326` vérifications), 6 002 parités Node/Rust (`2 181` programmes identiques octet pour octet), `742/742` projets et `4 560/4 923` corpus.
- [ ] **2.5 Jalon final Phase 2 (Milestone 4 : battre TS7 sur Credo complet + benchmarks réels pure TS, prérequis obligatoire avant Phase 5)**
  - [ ] Atteindre **Full Credo `< 85 ms`** (battre les `85,18 ms` de TS7 en processus frais sur séries A et B répétées) et **Credo Web `< 27 ms`** (battre les `27,52 ms` de TS7) via les passes générales `2.2` et `2.3` (arènes/régions de phase sans refcounting atomique dans `purust`, parser, dévirtualisation, Fat LTO + PGO, `lazy-members` / `splitcheck`), et pousser au-delà si les arènes ouvrent encore un gain net reproductible.
  - [ ] **Élargir les benchmarks réels à des projets pure TypeScript (sans JSX) issus de `microsoft/typescript-benchmarking`, `htdocs/tsrs/bench/projects.json` et `htdocs/ts-rust`** (montée en charge progressive, même commande `-p <project> --noEmit`, **mode par défaut 100 % déterministe** sans option de type `--fast` sacrifiant le déterminisme, parité exacte des diagnostics `exactDiagnosticParity: true` exigée avant toute publication dans `README.md`, temps mur-horloge + pic RSS) :
    - [ ] **Palier 1 (rapides, modernes, 100 % strict ESNext pure TS)** : `date-fns-core`, `zod-src` et `hono-core` (oublier les vieux projets TS 2.x non-strict `Compiler` et `Compiler-Unions` pour ne pas disperser l'effort hors strict ESNext).
    - [ ] **Palier 2 (poids lourds pure TS, `0,45 s` à `0,75 s` sur TS7)** : 1 à 2 projets parmi `xstate-main`, `typeorm` et `drizzle-orm` (pour prouver les gains d'échelle temps et RSS des arènes `purust` sur de gros graphes de types).
    - [ ] **Palier 3 (vitrine finale, après arènes `purust`)** : `microsoft/vscode` (`src/`, pur TypeScript sans JSX/React, pin de `htdocs/tsrs/bench/projects.json`), en visant parité des diagnostics face à TS7 puis passage devant TS7 en vitesse et en RSS.
    - [ ] *Hors périmètre de ce `/goal`* : projets JSX/TSX lourds (`mui-docs`, `supabase-studio`, `formbricks-web`, `cal-diy`, `storybook`, `Excalidraw`), diagnostics plugin Effect (`@effect/tsgo`) et serveur LSP/extension VS Code.
    - [ ] *Annexe comparative (optionnelle mais très utile)* : situer `typurs`, `TS7` et `tsrs` côte à côte sur la même machine sur les projets pure TS validés.
  - [ ] Confirmer zéro régression sur `test/retention.mjs` (invariants `pages at exit`), `500 modules`, `npm-sources`, Credo sans cache (`TYPURS_RESOLUTION_CACHE=0`), `TYPURS_VERIFY_COMPARISONS=1`, parité Node/Rust (`6 002 / 6 002` + octets émis identiques), `742 / 742` projets, corpus (`>= 4 850 / 4 923`), déclarations `.d.ts` et `altbak.pub-purust`.
  - [ ] Publier Milestone 4 : promouvoir `bin/typurs`, régénérer `bench/results/*` et les SVG (`node tools/gen-readme-charts.mjs --check`), mettre à jour `README.md`, `bench/RESULTS.md`, `bench/PROGRESS.md` et `todo.md`, puis valider `node bench/verify.mjs --local --upstream --npm-sources`.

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
  - [ ] Mettre à jour `README.md` (en préservant intégralement la refonte et les ajouts de `## Why PureScript?`, `## Why TypeScript?`, `## Why AI & humans move faster in PureScript than in hand-written Rust`, la carte Beauvais `assets/beauvais-foundations.png`, `docs/assets/ecosystem-flywheel.svg` et `docs/assets/loc-comparison.svg`), `BUILDING.md`, `bench/RESULTS.md` et `bench/PROGRESS.md` (sans aucun tiret cadratin).
  - [ ] Promouvoir `PURUST_ARENA_RECORDS=1` (records non mutés dans `PhaseArena` en mode `--threaded`) par défaut dans `purust` après validation complète (`test:codegen`, `test:runtime`, `altbak.pub-purust`, `retention.mjs`), supprimer les flags expérimentaux inutiles (`PURUST_ARENA_RECORDS=all`, `PURUST_ARENA_ARRAYS=1`), et versionner proprement le script d'entraînement hors-échantillon PGO (actuellement `/tmp/train-pgo.mjs`) dans `tools/` afin que le build release soit reproductible sans variables cachées.
  - [ ] Exécuter `node bench/verify.mjs --local` et confirmer 100 % de succès.
  - [ ] Supprimer les binaires intermédiaires (`bin/typurs-opt*`) et fichiers temporaires (`/tmp/typurs-*`, `/tmp/purust-native-*`).
  - [ ] Auditer `git status` et `git diff` dans `mu-purust`, `purescript-backend-optimizer-purust`, `purust` et `typurs` avant clôture.
- [ ] **6.5 Merge final `purust` (`edge-router` `72b4b9a` -> `edge`), uniquement en fin de parcours après stabilisation/commit d'`edge`**
  - [ ] Une fois Milestone 4 validé et `htdocs/purust/purust` (`edge`) committé proprement, fusionner `edge-router` (`72b4b9a`, 78 conflits mesurés via `git merge-tree` sur `ValueImpl.purs`, `threaded.rs`, `CodeGen.purs`, `Expr/*`, `Array/*`, `Loop/*`, `CLI.purs`) dans `edge` (en gardant `htdocs/purust-router` intact).
  - [ ] Préserver l'ensemble des passes `typurs` (`Value::EmptyArray`, `PerceusPtr` arrays, `BatchStrInsert`, `CellLock` TTAS, Fat LTO + PGO, etc.) ET les invariants d'`edge-router` (`Value = 24B`, `FlatRecords`, `FieldFloat32`, `AutoPar`/`AutoGpu`, `PrivateArcAdts`, `ForkJoinRecGuard`).
  - [ ] Revalider les deux côtés après merge : `purust` (`npm run build`, `check:conventions`, `test:runtime`, `test:embed`, `test:codegen` 266+ verts, `bash tools/build-native.sh --self-host`), `altbak.pub-purust` (`AppStable` 148/148 + Bend 2) et `typurs` (parité Node/Rust `6 002 / 6 002`, `retention.mjs`, Full Credo sans régression).
- [ ] **6.6 Parallélisme PureScript standard (post-`6.5`, sous condition stricte de zéro régression)**
  - [ ] Étendre `AutoPar` dans `purust` pour autoriser la parallélisation automatique de `Data.Array.map` sur les appels purs cross-modules lourds et la compatibilité `PhaseArena` : remplacer les appels purement fonctionnels `parTraverse (\x -> pure (f x)) xs` dans `typurs` par du simple `map` standard si et seulement si Full Credo et `retention.mjs` ne régressent pas.
  - [ ] Ajouter un fast-path work-stealing léger dans `purust-aff` / `Control.Parallel` (`parTraverse`, `parallel`) pour évaluer le remplacement des `parTraverse` d'effet et de `parBoth` par `purescript-parallel` + `purescript-aff` standard (en ne conservant dans `Typurs.Parallel` que le strict nécessaire spécialisé comme `parDag` priorisé / `parExplore`).
  - [ ] **Garde-fou strict zéro régression :** chaque migration n'est conservée que si Full Credo, Credo Web, la parité Node/Rust (`6 002 / 6 002`), `retention.mjs`, `test:codegen` et `altbak.pub-purust` (`AppStable` + Bend 2) ne subissent aucune régression de latence ni de mémoire ; sinon, rollback propre de la migration concernée.
