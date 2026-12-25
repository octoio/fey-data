# fey-data - agent guide

OCaml pipeline: ATD schemas (`lib/data/*.atd`) + entity JSON -> validation -> generated Rust types. The ATD schemas are the source of truth for every Fey data type. Details for humans: [`README.md`](README.md).

## Commands
```sh
eval "$(opam env --set-switch)"       # from bash/zsh; the scripts (watch.fish, test.fish) assume fish
export PATH="$PATH:$HOME/.opam/default/bin"   # the local switch is ocaml-system; ocamlc lives in the default switch
dune build            # also regenerates lib/data/dune.inc from the *.atd glob
dune runtest
dune exec gamedata    # validate the JSON and media, then write the index and the Rust types
```
If linking fails against OpenSSL after a Homebrew upgrade, the `ssl` bindings were built against the old version: recreate the old Cellar version folder as a symlink to the new one, or reinstall `ssl`.

## Outputs (`fey-data.config`)
- Input JSON: `../fey-rs/data/json` (`json_path`), named `<name>.<type>.json`. The game data lives in `fey-rs`; the Unity project `fey` is a reference only, the pipeline neither reads nor writes it.
- Media the entities name (images, audio, models): `../fey-assets/game-media` (`media_path`, private repo); validation checks the files exist, so the pipeline needs `fey-assets` checked out next to it.
- Entity reference index: `../fey-rs/data/entity-reference-indices.json` (`entity_index_path`), rewritten on every run.
- Rust serde types: `../fey-rs/crates/fey_data/src/generated` (`rust_output_path`). Commit the regenerated output in `fey-rs`.
- Never hand-edit generated code; change the ATD schema and regenerate.

## Schema coverage
`dune exec gamedata` fails when a sum-type variant or an optional field (`?f`, or `f : T option`) reachable from the entity root is used by no entity of `data/json`, unless `coverage-allowlist.txt` names it as `module.type.name: reason` (`coverage_allowlist_path` of `fey-data.config`). `lib/rust/coverage.ml` walks the schema through the emitter's context (`Rust.Main.build_context`: one parser, one name resolution) and the JSON by the schema's types. The list can only shrink: a row that is used now, or names nothing in the schema, fails too. Delete the unused part of the schema, or give the row a real reason; do not add a row to make the run pass. Also a finding: a field that may be left unset (`?f`, `f : T option`, `~f`, or a required list) that no entity sets (null and an empty list are not a use), and a type no root reaches (roots: the entity root, `other_roots` in `bin/main.ml`: the portrait metadata and the entity index); a row `module.type` lists such a type. A row reads `key: verdict: evidence`, the verdict being `default`, `built`, `for #N` (an open issue with a tested reader) or `remove`; the check rejects another first word, a missing evidence and a duplicate key. Tests: `test/test_rust.ml` group `coverage`.

## Pipeline reads
Some schema fields are read by the fey-assets art pipeline and not by the game (`Weapon.model_anchor_set`, the `Model` fields): no game code protects them, and coverage cannot see a required field. fey-assets owns the list of them, `pipeline/data-reads.txt` (`pipeline_reads_path` of `fey-data.config`, resolved like `media_path`), one row `module.type.field: script` per field, the coverage allowlist's key. `dune exec gamedata` fails when the file is missing, a row is malformed (its line number), or a row names a field that is not in the schema or that no entity sets, naming the reading script: change the script and its row first, then the schema. An empty list is fine. The check is `Rust.Coverage.check_pipeline_reads` in `lib/rust/coverage.ml`; tests `test/test_rust.ml` group `coverage`. On its side fey-assets' `pipeline/test_data_reads.py` fails on a script that reads the data and is neither listed nor marked, and on a row whose script is gone; it does not see a listed script that reads one more field (fey-assets `AGENTS.md`), and `gamedata` does not check that a row's script exists (#439).

## Entity reachability
- `dune exec gamedata` rejects every entity reached from no root and tells the author to reference it from content or remove it.
- The roots table is in `lib/dataset.ml`: wholesale readers, the learnable-skill quality predicate, and named Rust keys. A `WeaponClass` is reached only by an Achievement reward reference.
- Add a root only when Rust reads that type wholesale, by a rule over a field, or by a named key; never add one to keep unused content.
- A declared code-key root whose entity is missing fails `gamedata` validation and has a `dune runtest` fixture; its error names the key and the Rust reader to check.
- Conversely, a Rust key reader omitted from the table leaves that entity unreached, so `gamedata` reports it until the reader is added to the table.

## Data stamp
The texts a screen in fey-rs shows whole have one limit each, in characters (not bytes), in `lib/validate.ml` (`text_length_error_messages`): a skill's description 200 (`skill_description_max`, the skill card, #450), a status description 160 (`status_description_max`, an item's effect line), a quest description 220 (`quest_description_max`, the six lines of the board card), an objective's title 120 (`objective_title_max`, the board card and the accepted banner), a quest's Message 160 (`quest_message_max`, the foot of the tracker) (#457). The client has no cut of its own, so the validation is the one owner of each number. Tests: `test/test_dataset.ml`.

After validation, coverage and the index passed, `gamedata` writes `data_stamp_path` (`../fey-rs/data/data-stamp.txt`, one line of hex): FNV-1a 64 over every file of `data/json` in sorted relative-path order (`lib/data_stamp.ml`; the Rust side is `fey_core::data::data_stamp`, same fixture and expected hex in `test/test_stamp.ml` and `fey-rs/crates/fey_core/tests/data_stamp.rs`). A fey-rs test refuses data whose bytes no longer match it, so run `gamedata` after any data edit; on a merge of two data branches rerun it (the stamp conflicts). It does not cover a schema change without a data change (the generated Rust can be stale with a matching stamp) nor the media. It is not the sim's data fingerprint (`GameData::fingerprint`, parsed gameplay entities, for replays and baselines).

## Adding an entity type (registration points)
1. `lib/data/<name>.atd` (the entity record; polymorphic parts are a sum with the `Type_field` JSON adapter).
2. `lib/data/common.atd`: add to the `entity_type` enum.
3. `lib/data/entity.atd`: abstract import, `<name>_entity_definition`, variant in `entity_definition_internal`.
4. `lib/dataset.ml`: `entity_reference_of_entity_definition` match and reference extraction.
5. `lib/data/validation.ml`: `validate_entity_definition_internal` match (enum-keyed entities also check the key against a helper in `entity_util.ml`).
6. `lib/parity.ml`: `test_entity_parity` match.
7. Tests: `test/test_fixtures.ml`, `test_parity.ml`, `test_dataset.ml` (all-entity-types lists).
8. Consumers: `../fey-console` (`src/models/common.types.ts` EntityType enum, a `<name>.types.ts` model, the entity count in `test/app.test.tsx`), `../fey-rs` (regenerate, round-trip test `crates/fey_data/tests/roundtrip.rs`).

## Map generation data
`generator.atd` (spec, `anchor_binding`), `room_prefab.atd` (the `RoomPrefab` entity), `stage.atd` (`?generator`), `anchor.atd` (`?binding`, repeated in every variant). `lib/mapgen_check.ml` is a port of the Rust generator's `spec_problems`, `quest::demands` and `quest::apply_demands` (fey-rs `crates/fey_core/src/mapgen`); `Validate.generator_error_messages` applies it to every stage with a `generator`. Keep both sides in step. Tests: `test/test_mapgen.ml`. Ranges reuse `int_range` / `float_range`.

## Visual effects (not an entity)
`vfx.atd` types the effect keys skills, projectiles and statuses name (`?vfx` on `skill`, on every `projectile` variant and on `status`): an element plus optional effect keys per phase (cast, release, impact, area for skills; body, trail, impact for projectiles; one effect for a status). Keys are `lowercase-words/groups` (`Validation.vfx_key`); the client owns the recipe behind a key, so the data holds no art and no colours.

The `visual` of a weapon or an equipment piece (`item_visual`, `visual.atd`) may name an `element`: the damage kind the item shows on its own model (fey-rs#777). `Validation.validate_shown_element` refuses `Physical`. Test: `test/test_validation.ml`.

## Status names (not an entity)
`lib/status_check.ml` (run by `Validate.validate_entity_definitions`): a status is never titled after a stat (its key or title, read without case, spaces or a trailing "Modifier"), a StatChange status is applied as a gain or as a loss only (the sign of its scalers against the stat's `lower_is_better`), and its `vfx.effect` family (`buff/` or `debuff/`) agrees. One status per meaning. Tests: `test/test_status_check.ml`.

## A monster's rota (fey-rs#896)
`character.rota` is what a monster casts in a fight, phase by phase; `Validate.rota_error_messages` refuses a step whose skill is not on the character's `skills`. A character may be `rooted` (fights, never leaves its place) and `closed` (nothing touches it but under an `Open` status), and its `enrage` may have the floor close in (`closing_in`). A patch with `shelter` harms nobody and keeps off every `floor` hit. A `Closing` projectile is a channelled ring: it draws in over the channel's `duration` and never turns (`Validate.channel_error_messages`). Tests: `test/test_validation.ml`, `test/test_dataset.ml`.

## Parked quests (fey-rs#862)
A quest whose `origin` is `Parked` is out of the game: the Rust loader skips it, so no player reaches it, while its file is still validated and its characters stay reached. `Validate.parked_quest_error_messages` refuses any achievement, stage, balance row or quest that names one. Tests: `test/test_dataset.ml`.

## Free skills (#478)
`Validate.free_skill_error_messages` (run by `Validate.validate_entity_definitions`): only a basic attack costs no mana. It refuses a free skill on a character's `skills` that is not its `auto_attack`, a free skill a book can teach (quality above `None`) that is no weapon's `basic_attack`, and a free skill cast by a skill's trigger unless that owner skill is a basic attack (a weapon's or a character's auto attack). Skills are matched by entity id. fey-console shows the same rule in its character and skill editors (`src/utils/free-skill-check.ts`); keep both sides in step. Tests: `test/test_dataset.ml`.

## Portrait metadata (not an entity)
`lib/data/portrait.atd` types the portrait pipeline output (`portraits.json`); `dune exec portraitcheck -- <path>...` validates files against it (`lib/portrait_check.ml`). `(string * T) list <json repr="object">` is how JSON maps are declared (Rust `BTreeMap`). The pipeline lives in the private `fey-assets` repo; its `pipeline/build.py` calls the checker when `../fey-data` is present. Characters are 3D models: the `model_family` of a character (`character.atd`) is the family of its model in a pack.

## Rules
- Public repo: no personal details, absolute home paths or licensed content names (vendor names only) in code, docs or commits.
- Every commit builds and passes `dune runtest`.
