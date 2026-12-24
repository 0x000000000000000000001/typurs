# Plan Playground v2 : moteur WASM (`purust`) + toggle `JS (purjs)` / `WASM (purust)`

Ce document définit le plan d'exécution de la **v2 du Playground statique** de `typurs` sur GitHub Pages (`https://0x000000000000000000001.github.io/typurs/`), en ajoutant un moteur WebAssembly compilé par `purust` (`wasm32-unknown-unknown`) à côté du moteur JS (`purjs`) déjà livré en v1, avec toggle en direct, vérification de parité et comparaison des temps dans le navigateur.

---

## 0. Acquis de la v1 et invariants à respecter

### Déjà en place (v1 JS)
- Garde navigateur dans `src/Typurs/Parallel.js`.
- Shims VFS et timings en mémoire dans `playground/shims/` (`vfs.js`, `system.js`, `project.js`, `timing.js`).
- Contrat Worker découplé dans `playground/worker-entry.js` :
  - Requête : `{ id, type: "compile", payload: { source?, files?, entry?, options? } }`
  - Réponse : `{ id, type: "result", engine, entry, js, dts, outputs, diagnostics, timingMs: { parse, check, emit, total } }`
- Artefacts statiques GitHub Pages générés par `make playground-build` dans `docs/` (`index.html`, `.nojekyll`, `playground/worker.js` à `716,5 KiB` gzip, `playground/app.js`, `playground/style.css`).
- Serveur local `make playground-serve` (`playground/serve.mjs`), test smoke `make test-playground` (`test/playground.mjs`), et lien Playground déjà présent en haut de `README.md`.

### Invariants non négociables
- **Verrou `tools/check-conventions.mjs`** : les 7 fichiers `src/Typurs/*.rs` sont déjà à `5 409 / 5 450 LOC` (41 lignes de marge) et la liste blanche interdit d'ajouter un 8e `.rs` sous `src/`. Ne pas alourdir `src/Typurs/*.rs` pour le navigateur : passer par des overrides FFI dédiés (`playground/wasm/ffi/` via `--ffi-dir`).
- **Généralité dans `purust`** : toute adaptation de `purust` pour `wasm32-unknown-unknown` doit rester générale, propre, validée par les tests de `purust` et réalisée en respectant l'isolation des worktrees.
- **100 % statique sur GitHub Pages** : zéro backend, zéro dépendance CDN obligatoire, et préservation absolue de `docs/assets/` (SVGs de benchmarks référencés par `README.md`).
- **Zéro fuite mémoire et zéro bug ABA** : un Worker WASM vit sur des centaines de compilations successives ; la mémoire linéaire doit rester bornée et aucun cache statique ne doit réutiliser d'anciennes adresses 32-bit entre deux compilations.

---

## 1. Préparation de la toolchain et premier smoke test `wasm32`

- [ ] Installer la cible Rust `wasm32-unknown-unknown` (`rustup target add wasm32-unknown-unknown`).
- [ ] Vérifier si `wasm-opt` (Binaryen) est installé ou installable en option pour la passe finale de réduction de taille (`-Oz`), sans le rendre obligatoire pour un build local.
- [ ] Valider un **smoke test minimal** hors `typurs` (un petit module PureScript compilé via `purust` en `wasm32-unknown-unknown`, appelé depuis Node avec `WebAssembly.instantiate`) avant de porter l'ensemble de `typurs`.

---

## 2. Adaptation générale de `purust` pour `wasm32-unknown-unknown`

Audit préalable identifié dans `purust` (`Workspace.purs`, `output/purust_output/src/main.rs`, `runtime/perceus_ptr/src/local.rs`) :
- [ ] **Allocateur (`mimalloc`)** : conditionner la dépendance `mimalloc`, le `#[global_allocator]` custom et les appels `extern "C"` (`mi_heap_new`, `mi_heap_malloc_aligned`, etc.) à `#[cfg(not(target_arch = "wasm32"))]`, en laissant l'allocateur standard Rust (`dlmalloc`) sur `wasm32`.
- [ ] **`perceus_ptr` (mode non-`threaded` / `local.rs`)** :
  - Valider la compilation et l'exécution de `local.rs` sur `wasm32-unknown-unknown` (alignement `ARENA_SLAB_ALIGN`, calculs `usize` 32-bit, `InlineThunk`).
  - Confirmer que `PhaseArena::enter()` et son `Drop` libèrent intégralement les slabs et exécutent tous les destructeurs sur `wasm32`.
- [ ] **Mode bibliothèque / export workspace pour `cdylib`** :
  - Permettre à `purust` de produire le workspace Rust sans forcer un binaire natif (`--no-build` ou mode cible `wasm32` / crate consommable par une crate wrapper `cdylib`), avec `perceus_ptr` sans feature `threaded`.
- [ ] **Validation de non-régression** : exécuter la suite de tests `purust` pour garantir zéro régression sur la cible native.

---

## 3. Shims FFI WASM et audit 32-bit de `typurs`

### 3.1 Shims FFI dédiés (`playground/wasm/ffi/`, injectés via `--ffi-dir`)
Garder `src/Typurs/*.rs` intact pour le natif et sous le plafond de `5 450 LOC` :
- [ ] **`Parallel.rs` (WASM)** :
  - Implémentation strictement séquentielle : zéro `std::thread`, zéro `pthread_set_qos_class_self_np`, zéro `std::time::Instant::now()` (qui panique sur `wasm32-unknown-unknown`).
  - Relier l'horloge interne à un import hôte JS `extern "C" { fn js_now_ms() -> f64; }` (branché sur `performance.now()` côté Worker) afin de conserver des timings `parse / check / emit / total` fidèles.
- [ ] **`System.rs` (WASM)** :
  - Implémentation sur un VFS POSIX en mémoire (`BTreeMap<String, String>` ou `HashMap`) reproduisant exactement la sémantique de `playground/shims/vfs.js` (normalisation, `readText`, `readDir`, `fileExists`, `canonical`, `relativeTo`, `commonDir`, `outputPath`), sans `std::fs` ni `_exit`.
- [ ] **`Project.rs` (WASM)** :
  - Implémentation de `locate`, `resolvePath` et `enumerate` sur le même VFS en mémoire, en séquentiel (sans `std::fs` ni `std::thread::scope`) et avec tri déterministe par octets UTF-8.

### 3.2 Audit 32-bit et mémoire inter-compilations (`Memo.rs`, `Scanner.rs`)
- [ ] **`Memo.rs` (pointeurs 32-bit et reset complet)** :
  - Auditer `InlineAny<WORDS>` (`[u64; WORDS]`, `size_of` / `align_of`), les fonctions de hachage et toutes les conversions `usize` / `u64` sur `wasm32`.
  - Identifier **tous** les caches statiques et `thread_local!` de `Memo.rs` (et `SharedMap.rs` si applicable) et garantir leur purge intégrale entre deux appels `compile()` (prévient la croissance infinie de la mémoire linéaire WASM et les faux cache-hits ABA dus à la réutilisation rapide d'adresses 32-bit).
- [ ] **`Scanner.rs` (blocs `unsafe` et alignement)** :
  - Auditer `SharedStr`, `Storage`, `Builder` (`UnsafeCell`) et les offsets `u32`/`usize` sur `wasm32`, puis couvrir par un test dédié en cible WASM.
- [ ] **Cycle de vie `PhaseArena`** :
  - Encadrer chaque compilation WASM dans un scope `PhaseArena::enter()` afin de récupérer systématiquement tous les slabs temporaires avant de retourner le JSON au Worker.

---

## 4. Crate `cdylib`, ABI C minimale, stack et poids du `.wasm`

- [ ] **Crate wrapper `playground/wasm/` (`crate-type = ["cdylib"]`)** :
  - ABI C brute sans dépendance `wasm-bindgen` :
    - Exports WASM : `wasm_alloc(len: usize) -> *mut u8`, `wasm_dealloc(ptr: *mut u8, len: usize)`, `wasm_compile(req_ptr: *const u8, req_len: usize) -> u64` (packant `(ptr, len)` de la réponse JSON UTF-8), `wasm_reset()`.
    - Imports hôte : `js_now_ms() -> f64`, `js_panic_log(ptr: *const u8, len: usize)` (hook panic lisible dans la console du Worker).
  - Réutilisation exacte du schéma JSON de la v1 (`{ source?, files?, entry?, options? }` -> `{ engine, entry, js, dts, outputs, diagnostics, timingMs }`).
- [ ] **Stack et profil de compilation** :
  - Configurer `-C link-arg=-zstack-size=8388608` (8 Mo de stack pour les types conditionnels/mappés récursifs profonds).
  - Comparer empiriquement `opt-level = "s"` / `"z"` / `3` avec `lto = true`, `codegen-units = 1`, `panic = "abort"`, puis appliquer `wasm-opt -Oz` (si disponible) et documenter le meilleur compromis taille/vitesse.
- [ ] **Instrumentation `parse / check / emit` en WASM** :
  - Vérifier comment exposer les 3 sous-timings proprement côté WASM (via `js_now_ms()` autour des phases parse / check / emit ou via les hooks `traceSpan` dans le shim `Parallel.rs`), sans surcoût notable.
- [ ] **Mesures intermédiaires avant intégration UI** :
  - Mesurer la taille brute + gzip de `docs/playground/typurs.wasm`.
  - Mesurer la mémoire linéaire (`memory.buffer.byteLength`) sur une boucle de 50 compilations successives (vérification de plateau stable).
  - Mesurer les temps `JS (purjs)` vs `WASM (purust)` sur tous les presets (en particulier *Synthetic Benchmark* 120 / 250 / 400 et types mappés).

---

## 5. Intégration Worker WASM et UI du Playground

- [ ] **Worker WASM (`playground/worker-wasm.js` -> `docs/playground/worker-wasm.js` + `docs/playground/typurs.wasm`)** :
  - Implémenter le pont JS minimal (~50 lignes) chargeant `typurs.wasm` via `WebAssembly.instantiateStreaming` (avec fallback `arrayBuffer`), fournissant `js_now_ms`, et exposant exactement le même protocole de messages que `worker.js` (`engine: { kind: "wasm", label: "PureScript -> Rust -> WASM (browser)" }`).
- [ ] **Toggle en direct et mode comparaison dans `playground/ui/`** :
  - Ajouter le sélecteur **`JS (purjs)` / `WASM (purust)`** dans la barre d'outils.
  - **Chargement paresseux (lazy-load)** du `.wasm` : démarrage instantané sur `JS (purjs)` (`716 KiB` gzip), téléchargement/instanciation du `.wasm` à la demande lors du passage sur `WASM` ou du clic sur **Compare** (avec indicateur de progression de chargement).
  - Ajouter un bouton **Compare JS vs WASM** exécutant les deux moteurs sur le workspace courant, avec :
    - badge de **parité stricte** (`Parity OK: JS === WASM` sur JS émis, `.d.ts` et diagnostics, ou diff détaillé en cas d'écart),
    - tableau/bandeau comparatif des temps (`Parse`, `Check`, `Emit`, `Total` et facteur d'accélération).
  - Ajouter (ou enrichir) un preset exigeant sur les types mappés / conditionnels pour mettre en évidence l'écart de vitesse JS vs WASM en direct.
- [ ] **Note discrète et honnête dans l'UI** :
  - Adapter le bandeau moteur pour rappeler que le mode WASM s'exécute en **monothread dans le navigateur**, et que le binaire natif Rust (`purust`) est encore plus rapide (liens vers `bench/RESULTS.md`, `purust` et le dépôt).

---

## 6. Build reproductible, tests de parité et documentation

- [ ] **`Makefile`** :
  - Ajouter `playground-wasm-build` et mettre à jour `playground-build` pour produire les deux moteurs (`docs/playground/worker.js`, `docs/playground/worker-wasm.js`, `docs/playground/typurs.wasm`) + les fichiers UI dans `docs/`, sans jamais toucher à `docs/assets/`.
  - Garder `playground-js-build` (ou fallback propre) pour les cycles rapides sur l'UI seule.
- [ ] **Tests smoke et parité (`test/playground.mjs`)** :
  - Exécuter le moteur WASM directement dans Node (`WebAssembly.instantiate`) aux côtés du moteur JS en sandbox VM.
  - Vérifier la **parité stricte `JS === WASM`** (JS émis, `.d.ts`, liste exacte des diagnostics `file/line/column/code/message`) sur :
    - tous les presets (`mapped-conditional`, `generics-inference`, `narrowing-adt`, `type-errors`, `multi-file`, `synthetic-bench`),
    - les options `--declaration`, `--noUncheckedIndexedAccess`, `--noCheck`, `--noEmitOnError`,
    - les erreurs inter-fichiers en mode multi-fichiers.
  - Ajouter un test de stabilité mémoire/ABA : 50 compilations successives alternant code valide et invalide en WASM avec vérification de parité à chaque itération et absence de dérive de la mémoire linéaire.
- [ ] **Vérifications globales** :
  - `make test-playground`
  - `node tools/check-conventions.mjs`
  - `make playground-serve` + vérification HTTP 200 et MIME (`application/wasm` ajouté dans `playground/serve.mjs` pour `.wasm`).
- [ ] **`README.md`** :
  - Mettre à jour la mention du Playground en haut de `README.md` (lien `https://0x000000000000000000001.github.io/typurs/`) pour signaler le toggle en direct `JS (purjs)` / `WASM (purust)`.

---

## 7. Critères de validation (Definition of Done)

- `make playground-build` produit de façon reproductible les deux moteurs JS et WASM dans `docs/` sans altérer `docs/assets/`.
- `make test-playground` valide la parité stricte `JS === WASM` sur tous les presets et confirme la stabilité mémoire sur 50 compilations consécutives en WASM.
- `node tools/check-conventions.mjs` passe toujours sans relâcher les verrous (`<= 5 450 LOC` FFI Rust dans `src/Typurs/*.rs`).
- Dans le navigateur (`make playground-serve`), le toggle `JS (purjs)` / `WASM (purust)` et le mode comparaison fonctionnent sans bloquer l'éditeur, affichent la parité et des timings réalistes, et le `.wasm` se charge paresseusement sans ralentir l'ouverture initiale.
