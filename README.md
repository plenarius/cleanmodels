# cleanmodels

Validate, repair, compile, and decompile Neverwinter Nights MDL model files.

A complete rewrite of [OldManBeard's CleanModels](https://neverwintervault.org/project/nwn1/other/tool/cleanmodels-0) in Go — zero dependencies, single static binary, cross-platform.

## Overview

Model files that load in the toolset can still misbehave in game: broken walkmeshes, wrong tile fade data, corrupt texture coordinates, skin weights that do not add up, animations that overrun their length. cleanmodels is the quality gate between your 3D editor (NWMax, Blender) or an inherited hak and the game.

- **Check** a model or a whole folder against 59 rules, with a plain-language explanation of each finding.
- **Repair** what can be repaired automatically (walkmesh pivots, AABB trees, tilefade, degenerate faces and more). Originals are never touched when you write to a separate folder, and the output lists every change it made.
- **Compile and decompile** between ASCII and binary MDL. The compiler follows the engine's own mesh pipeline and is checked against models the game's compiler produced.
- **Script it**: `--json` for one structured result, `--json-lines` for a live event stream. Both are stable and complete, and they are what the GUI uses.

![cleanmodels check on a folder of 16 models: one line per file with its result, then a summary](docs/screenshots/check-folder.png)

```
$ cleanmodels check amp01_d01_01.mdl
amp01_d01_01.mdl  1 warning
  [WARNING] aabb_fields (Walkmesh_D01): AABB node "Walkmesh_D01" has empty AABB tree (use --fix-aabb to rebuild)

1 file, 1 warning, 0 errors
```

Prefer a window to a terminal? [cleanmodels-qt](https://github.com/plenarius/cleanmodels-qt) is the desktop GUI: drop in a folder, see per-file results, preview the model in 3D. Its downloads include this CLI, so there is nothing else to install.

Working in Python? `python/cleanmodels` is a port of the decompiler, ASCII parser and compiler that writes the same bytes as this CLI, checked against it in CI. [Neverblender](https://github.com/plenarius/neverblender) ships it, so Blender reads and writes binary models with or without cleanmodels installed. See [python/README.md](python/README.md).

## Download

Grab the latest binary for your platform from the [Releases](https://github.com/plenarius/cleanmodels/releases) page.

The builds are also on the [Neverwinter Vault](https://neverwintervault.org/project/nwnee/other/tool/clean-models-extended-edition-model-decompile-repair-and-compile). GitHub always has the latest.

| Platform | File |
|---|---|
| Linux (x86_64) | `cleanmodels-linux-amd64.zip` |
| Linux (ARM64) | `cleanmodels-linux-arm64.zip` |
| macOS (Intel) | `cleanmodels-darwin-amd64.zip` |
| macOS (Apple Silicon) | `cleanmodels-darwin-arm64.zip` |
| Windows (x86_64) | `cleanmodels-windows-amd64.zip` |

Each release also has a `SHA256SUMS.txt` listing the checksum of every zip.

Windows code signing: free code signing provided by [SignPath.io](https://signpath.io), certificate by [SignPath Foundation](https://signpath.org). This is being set up; until the first signed release, see the note below.

> **Windows warns about the download?** The Windows build is not code-signed yet, so SmartScreen may say "Windows protected your PC" (unknown publisher), and Defender sometimes flags small unsigned Go programs by mistake. These warnings are about the file having no reputation yet, not about anything found in it. To check that your copy is the one GitHub Actions built from this repository, compare its checksum with the release's `SHA256SUMS.txt`:
>
> ```
> Get-FileHash cleanmodels-windows-amd64.zip -Algorithm SHA256
> ```
>
> If Defender quarantines it, please [open an issue](https://github.com/plenarius/cleanmodels/issues) with the detection name so it can be reported to Microsoft as a false positive.

> **Looking for the legacy Prolog version?** The last Prolog-based release is
> [build3.7.0-HEAD](https://github.com/plenarius/cleanmodels/releases/tag/build3.7.0-HEAD).
> Its sources (the `.pl` files cited in code comments) are at
> [that tag](https://github.com/plenarius/cleanmodels/tree/build3.7.0-HEAD).
> The GUI companion is at [cleanmodels-qt](https://github.com/plenarius/cleanmodels-qt).

## Building from source

Requires [Go 1.26.2 or newer](https://go.dev/dl/) (the version `go.mod` pins; Go 1.21 and later download the right toolchain automatically). No external dependencies.

```
git clone https://github.com/plenarius/cleanmodels
cd cleanmodels
go build -o cleanmodels ./cmd/cleanmodels
```

## Usage

cleanmodels uses subcommands. Run `cleanmodels <command> --help` for full flag details.

Most flags have short aliases for interactive use (e.g. `-r` for `--recursive`, `-v` for `--verbose`). The tables below show both forms.

### Quick start

```bash
# Check a single model
cleanmodels check plc_torch.mdl

# Check an entire directory recursively
cleanmodels check -r models/

# Repair all common issues in a tileset, output to a separate folder
cleanmodels repair -a -r tiles/ repaired/

# A tile (a model with an aabb walkmesh node) also gets its walkmesh written
# beside the output as <name>.wok, by repair, compile and decompile

# Decompile a binary MDL to ASCII
cleanmodels decompile plc_torch.mdl plc_torch.mdl

# Make a robe's versions for every other race and phenotype
cleanmodels variants pmh0_robe200.mdl
```

A repair lists every change it made, and compile and decompile work in both directions:

![cleanmodels repair --all --check on two models, listing each fix](docs/screenshots/repair.png)

![cleanmodels compile to binary, then decompile the result back to ASCII](docs/screenshots/compile-decompile.png)

### Batch processing

Point any subcommand at a directory to process all `.mdl` files inside it. No shell loops or scripts needed.

```bash
# See what would be repaired in a folder of models; nothing is written
cleanmodels repair -a models/

# Repair them in place: name the folder twice
cleanmodels repair -a models/ models/

# Recursive (includes subdirectories)
cleanmodels repair -a -r haks/ haks/

# Output to a separate folder (originals untouched)
cleanmodels repair -a -r haks/ cleaned/

# Control parallelism (defaults to CPU count)
cleanmodels repair -a -r -w 4 haks/
```

Several files and directories can be given at once. `check` takes any number of inputs and never writes a file, so a shell glob is safe:

```bash
cleanmodels check *.mdl
cleanmodels check plc_torch.mdl tiles/ more_tiles/
```

For `repair`, `compile` and `decompile`, give several inputs and the **last argument is the output folder**, as with `cp` and `mv`:

```bash
cleanmodels repair -a plc_torch.mdl plc_chest.mdl cleaned/
```

cleanmodels will not replace an existing file with the result for a different input: `cleanmodels repair -a a.mdl b.mdl` stops with an error if `b.mdl` exists, instead of overwriting it. Pass `--overwrite` if that is what you mean. Writing a model over itself (`repair -a a.mdl a.mdl`) and writing into an output folder are always allowed.

![repair refusing to overwrite an existing file, with a hint line](docs/screenshots/overwrite-refused.png)

`compile` is the same: it needs an output, because with none it would replace your ASCII source with the binary.

![compile refusing to run without an output](docs/screenshots/compile-needs-output.png)

A file that is not a model is an error for that file only; the rest of the batch carries on:

![check on a folder with a notes file among the models: that file is reported as an error](docs/screenshots/not-a-model-batch.png)

A live progress bar is shown automatically when output is a terminal.

### Output and logging

Warnings and progress are written to **stderr**. Structured results (JSON) go to **stdout**. This matters when redirecting output:

```bash
# Save warnings/progress to a file
cleanmodels check -r -v models/ 2> log.txt

# Save everything (stdout + stderr)
cleanmodels check -r -v models/ &> log.txt

# See output on screen AND save to file
cleanmodels check -r -v models/ 2>&1 | tee log.txt

# Machine-readable JSON output
cleanmodels check -r -j models/ > results.json
```

### check — validate models

```bash
cleanmodels check models/
cleanmodels check -r -j haks/
cleanmodels check -f -n plc_torch.mdl
cleanmodels check --exclude-checks emitter_spread,missing_bitmap models/
```

| Flag | Short | Description |
|---|---|---|
| `--fix` | `-f` | Make only the repairs that change nothing drawn, walked on or animated (see below) |
| `--dry-run` | `-n` | Report what would be fixed without writing output |
| `--include-checks` | | Comma-separated check names to run exclusively |
| `--exclude-checks` | | Comma-separated check names to skip |

Without `--fix`, `check` changes nothing, not even in memory: every check sees the model as written, each finding has `"fixed": false` in `--json`/`--json-lines`, and its message says what the fix would do. With `--fix` (safe fixes only) or `repair --check` (every fix), each fix is applied before the next check runs and its finding has `"fixed": true`. `check --list` prints every check; [CLEAN.md](CLEAN.md) explains the severities that are easy to misread.

`--fix` makes two repairs, and otherwise writes the model as it reads it:

- a walkmesh whose AABB tree is missing or is not a complete tree over its faces gets one built from the same faces, as a compile would;
- a mesh with no faces gets `render 0`, since it draws nothing.

Everything else that can be repaired (pivots, tilefade splits, zero-area faces, animation lengths, names, parents, textures, emitters, ...) changes the model, so `--fix` leaves it alone and says so in one line, with the `repair` command that does it:

```
tcn01_a01_01.mdl  1 warning
  [LEFT] left alone, because the repair changes the model: move the walkmesh pivot, split meshes for tilefade; to make it: cleanmodels repair --fix-pivots --fix-tilefade fixed/tcn01_a01_01.mdl fixed/tcn01_a01_01.mdl
```

A batch prints that line once, for all its models. In `--json` and `--json-lines` a result has it as `"left_undone": {"repairs": [...], "command": "..."}`. `check --list` marks the checks whose fix is safe with `"safe": true`. Up to 4.18.6 `--fix` made every repair; `repair --all --check` still does.

`check` exits with 0 when no error was found, 1 when a model has an error finding or could not be processed, and 2 for wrong usage. A repair left undone does not change that.

To see how a skinned model is put together, without sharing the model, run the skin checks verbosely:

```bash
cleanmodels check --verbose --include-checks skin_summary,skin_unknown_bone,skin_influence_count,skin_unbound_vertex,skin_part_binding,skin_skeleton_bone,part_attach_node model.mdl
```

`skin_summary` prints, for each skin node, only names, counts and tree positions: the chain of nodes above it, how many vertices and bones it has, where each bone sits in the node tree (`head_g@4`, marked `(ancestor)` when it is above the skin), and the range of influences and weight sums per vertex. No coordinates are included, so the text can be pasted into a bug report. `skin_unknown_bone` warns when weights name a bone that is not a node of the model, and `skin_influence_count` when a vertex has more than four influences.

Skinned body parts (`pmh0_neck001`, `pfe0_chest003`, ...) are bound in game to the creature skeleton (`pmh0`), hung from the node the part attaches to (`neck_g`), not to the part's own nodes. Heads and robes are the exception: the game loads them as separate objects, so their skins bind to their own nodes like a whole model's. Their bones must be skeleton nodes; `skin_unbound_vertex` warns about vertices left with no usable bone, which the game draws at the origin. For body parts, `skin_skeleton_bone` and `part_attach_node` read the skeleton and its `capart.2da` from the same places compile does (`--game-dir`, `--supermodel-dir`, `--resource-dir`, the model's folder) and warn when a bone or the attach node is missing from it, before a compile would bind the part wrongly. `skin_part_binding` warns when weights name a node called after the part itself (its root `pmh0_neck001`, its meshes `pmh0_neck001g`), which no skeleton has, and `skin_unknown_bone` leaves parts alone. Models exported by NeverBlender 4.0 (the Blender add-on for NWN, which needs Blender 4.0.x) round-trip through cleanmodels with their nodes, skins, dangly meshes and animations intact; NeverBlender rounds positions to 5 decimals and weights to 3. Compiling and decompiling a skinned part needs the skeleton: stock skeletons are read from the game install (`--game-dir`), custom ones from `--supermodel-dir` or `--resource-dir`. A custom skeleton's `capart.2da` (which node each part hangs from) is read from the same places, so keep it next to the model or in the hak you pass. Without it, compile warns that the part will render torn, and decompile leaves the bones unnamed rather than guessing.

### repair — fix and transform models

```bash
cleanmodels repair -a plc_torch.mdl repaired/
cleanmodels repair --fix-pivots --fix-aabb walkables/
cleanmodels repair --scale 2.0 plc_chair.mdl
cleanmodels repair --fix-tilefade --tilefade-z 5.0 tiles/
```

| Flag | Short | Description |
|---|---|---|
| `--all` | `-a` | Enable all structural repairs |
| `--dry-run` | `-n` | Report what would be fixed without writing output |
| `--fix-pivots` | | Repair walkmesh pivot points |
| `--fix-aabb` | | Rebuild AABB trees from walkmesh geometry |
| `--fix-tilefade` | | Slice tile geometry for tilefade |
| `--tilefade-z` | | Z height for tilefade slicing (default: 5.0) |
| `--strip-degenerate` | | Remove zero-area faces |
| `--fix-animations` | | Clamp negative/too-short animation lengths |
| `--fix-tangents` | | Drop a mesh's tangents when any has zero length (they draw as white streaks), so the compiler computes them |
| `--fix-robe-turns` | | Put the turn of a robe's nodes under `torso_g` into their geometry: on a worn robe the game draws those nodes unturned (a cape panel on a turned shoulder pad stands up above the shoulder; nwn-mdl-spec MDL-NODE-050). Body bones, and nodes the robe's own animations turn, are left alone |
| `--reparent-children` | | Reparent children of AABB/light nodes |
| `--wrap-root` | | Wrap non-dummy root nodes in a dummy parent |
| `--split-multiedge` | | Split faces sharing multiple edges (ASCII; a binary is rewritten, use `--open-multiedges` instead) |
| `--open-multiedges` | | Binary models: set the stored face neighbours across edges shared by 3+ faces to none, so the shadow doesn't tear (nwn-mdl-spec E68). Writes the input's own bytes with only those 2-byte fields changed; not combined with other repairs, not part of `--all` |
| `--check` | | Run the checks after the repairs and make their fixes; `--include-checks` picks which |
| `--scale` | | Scale all vertex positions |
| `--scale-x/y/z` | | Scale individual axes |
| `--classification` | | Override classification (CHARACTER, DOOR, EFFECT, ITEM, TILE) |
| `--snap` | | Vertex snapping mode: `binary`, `decimal`, `fine` |
| `--render` | | Force render flag: `all`, `none` |
| `--shadow` | | Force shadow flag: `all`, `none` |
| `--force-white` | | Set ambient/diffuse to 1,1,1 |
| `--merge-by-bitmap` | | Merge sibling trimeshes sharing a bitmap |
| `--cull-invisible` | | Convert invisible meshes to dummy nodes |
| `--force` | | Write the model even when reading the binary lost triangles: a render list drawing triangles that are in no mesh's faces, which ASCII cannot hold. Without it such a model is not written |

### compile — ASCII to binary MDL

```bash
cleanmodels compile plc_torch.mdl plc_torch.mdl
cleanmodels compile -r models/ compiled/

# Body-part models and normal-mapped tiles: let the compiler see the game's data
cleanmodels compile --game-dir "/path/to/Neverwinter Nights" -r parts/ compiled/
cleanmodels compile --resource-dir my_haks/ --resource-dir ts_pbr.hak -r tiles/ compiled/

# A build that compiles everything every time: only what changed is compiled
cleanmodels compile --cache-dir ~/.cache/cleanmodels -r models/ compiled/
cleanmodels cache prune --unused-for 30d ~/.cache/cleanmodels
```

| Flag | Description |
|---|---|
| `--game-dir DIR` | NWN install directory (the one with `data/nwn_base.key`). Stock supermodels and materials are read straight from its BIF files. Defaults to `$NWN_ROOT`, then the usual Steam and GOG install locations. |
| `--resource-dir PATH` | Extra folder, or `.hak`/`.erf`/`.mod` archive, searched for supermodels and for `.mtr` materials (repeatable). The input file's own folder is always searched. |
| `--supermodel-dir DIR` | Extra folder searched for the model's supermodel (repeatable). |
| `--cache-dir DIR` | Keep each compile in this folder (created if missing) and write it again, without compiling, while nothing it depends on has changed. See below. |
| `--force` | Write the binary even when meshes hang under an earlier root than the last one, or are in no tree at all (no parent line, a parent no node is named). The game's compiler keeps only the last root's tree, so those meshes would be missing from the binary, and without `--force` such a model is not written. The usual cause is a `newanim <name>` line whose model name is on the next line: the animation's nodes are then read as a second geometry tree. Also writes a model whose binary lost triangles (see `repair`). |

`compile` always needs an output. `cleanmodels compile plc_torch.mdl` on its own is refused, because it would replace your ASCII source with the binary. To compile in place, name the input twice, as in the first example above.

A model's node numbers follow its supermodel, and a mesh whose material is normal-mapped gets tangents baked in, so the compiler needs to find both. If a supermodel can't be found the compile still succeeds and a warning says so. Without materials in reach, only a mesh's own `renderhint` decides about tangents.

Compile looks for the game's data on its own: `--game-dir`, then `$NWN_ROOT`, then the usual Steam and GOG folders for your system (a folder only counts if it holds `data/nwn_base.key`). `--verbose` shows which one was used, and if none is found a one-line note says that materials and supermodels from the game were not consulted. A copy of NWN in an unusual place, or in a second Steam library, needs `--game-dir` or `NWN_ROOT`. Because of this, the same model can compile differently on a machine with NWN installed and one without, when its tangents or node numbers depend on game data; the compile with the data in reach is the correct one.

**The compile cache.** With `--cache-dir`, a model is compiled again only when something its output depends on has changed: the model itself (its bytes and file name), this build of cleanmodels, the folders searched, or any resource the compile looked up there. Those are its supermodel and each one down the supermodel's chain, a body part's skeleton and `capart.2da`, and the `.mtr` of each mesh. A resource that was looked for and not found counts too, so adding a material or a supermodel where the compile would find it compiles the models that would use it. The output, its walkmesh and the warnings are stored; a model written from the cache reports the same warnings, the summary says how many came from it, and `--json`/`--json-lines` results carry `"cached": true`. Binary input is always compiled. Several builds can share one folder. It grows with every changed model: `cleanmodels cache prune --unused-for 30d DIR` removes what no compile has used for that long (`12h` and `7d` work too).

### decompile — binary to ASCII MDL

```bash
cleanmodels decompile plc_torch.mdl plc_torch.mdl
cleanmodels decompile -f mystery_file.bin output.mdl
```

| Flag | Short | Description |
|---|---|---|
| `--force` | `-f` | Treat input as binary even if auto-detection fails |
| `--keep-vertex-splits` | | Write one position per binary vertex. By default vertices the source shared are given one position again, found from the binary's stored face neighbours, so a compile of the ASCII links the same faces and casts the same shadows (nwn-mdl-spec MDL-MESH-025); and tangents the game generated with cloned vertices are left out when a compile generates the same again, so it keeps the vertex order (see DECOMPILE.md) |

A binary splits a vertex wherever its UVs differ. The decompiler joins those copies back into one position (faces keep their own UV indices) only along edges the binary's stored neighbours link, and only when the copies agree in everything the ASCII writes per position (normal, tangent, colour, skin weights, dangly constraint). Walkmeshes, animmeshes and meshes with UV sets 1-3 are left split. Not recovered: a link across a hard edge (normals differ), and faces the binary merged by value that its source never linked (a round trip links them, as before).

### variants — a robe's, cloak's or armour part's versions for other races and phenotypes

```bash
cleanmodels variants pmh0_robe200.mdl               # every body found, next to the source
cleanmodels variants pmh0_chest200.mdl              # the same for an armour part
cleanmodels variants --to pmd0,pmo0 --compile pmh0_robe200.mdl haks/robes/
cleanmodels variants --list-bodies --resource-dir my_races.hak pmh0_robe200.mdl   # which bodies, and their shapes
```

Robes, cloaks and armour parts are made once per body: `pmh0_chest200` is worn by male humans in phenotype 0, `pmd0_chest200` by male dwarves, and so on. `variants` makes those from one model, fitted to each body with the game's own data; everything it reads comes from the game install (`--game-dir`, found by itself on usual Steam and GOG installs) or `--resource-dir`. Names, node names and the supermodel take the new prefix; bitmaps are kept, as in Bioware's own versions.

- **Robes** take their bone positions from a stock robe of the target body (`pmd0_robe003`), stretch the cloth along each bone to the body's limb lengths (from the race skeletons), and widen or narrow it across each bone by three quarters of the difference in the stock body parts' width, all of it for a body half or twice as wide (a custom race). A skirt follows the thighs, not the boots. The robe's bone copies (`pelvis_g`, `torso_g`, ...) are reshaped to the body too: they are not drawn, but most cast the robe's shadow. A bone the target's robe lacks (a custom race's robe with no feet) comes from the target's skeleton. Bones of the robe's own that neither has (flaps, coat tails, skirt panels: Beamdog's robes 30 to 33), and the nodes of its other meshes (a cape hanging from shoulder pads, a backpack's pieces), keep their offsets from their parents scaled to the body: across and front to back by its chest, up and down by its hip height; what hangs from them is scaled the same. A robe with no skin (a backpack) is refitted by its bones. A robe on the source body's animations (`a_ba_coat`) gets the target body's set at that body's animation scale (`a_da_coat` at 0.66 for a dwarf), as Bioware's own race versions have; without the scale, a small body's robe floats over its head.
- **Cloaks** are refitted like robes, with a stock cloak of the target body as the bone template (`pmd0_cloak_001`); the cloth on the cloak's own bones takes the torso's width. A body with no cloak at all (a custom race) gets the source cloak's bones placed on its skeleton: under the neck, as wide as its chest, the hanging part as long as its neck-to-feet height (4.2 cm from Bioware's per vertex over the stock cloaks, against 2.7 cm with Bioware's own cloak of that body as the template). Name such a body with `--to`: without it, only bodies that already have cloaks get one.
- **Armour parts** (chest, pelvis, belt, neck, shoulders, biceps, forearms, hands, thighs, shins, feet) are stretched along the bone they hang from to the target skeleton's bone length and scaled across it to the target race's base body part for that slot (`pmd0_chest001`), about that part's centre. Feet, hands, shoulder pads and belts scale in all three directions. Skinned parts (Beamdog's HD parts) are refitted the same way in the space of each skeleton bone they are weighted to, and blended by their weights. For each slot and body, `variants` tries its fits on the versions of that slot that already exist for both bodies (Bioware's own race versions of the stock parts, a server's hand-made custom race parts) and keeps the closest: fitted to the base parts' outer bounds (the default, and what a body with no such versions gets), fitted to their centres of mass, or a scale and offset per axis learned from those versions. Each version is judged without its own pair. Against Bioware's race versions that gives 0.53 cm mean per vertex in phenotype 0 and 1.9 cm in phenotype 2 (0.84 and 2.3 cm before); against a server's hand-made custom race parts, brownies 0.3 to 2.4 cm, wemics 0.7 to 1.0 cm, half-ogres 1.5 to 6.9 cm (0.6 to 7.4 cm before). Pairs in your own folders and haks come first, so a version you fitted by hand shows `variants` how that body should look; each version says when its fit was learned, and from how many pairs.

Checked against Bioware's and Beamdog's own versions (the same meshes, refitted by them), mean distance per vertex over every race and gender: robes 003, 004, 006 and 030 3.9 cm (phenotypes 0 and 2), and against a server's hand-made custom race versions of the same robes 1.8 cm for brownies (110 robes) and 7.1 cm for half-ogres (108); the robes' bone copies 2.7 cm (4.9 cm before), and 2.0 to 2.2 cm for 56 hand-made brownie robes (10 to 11 cm before); cloaks 001 to 007 1.8 cm in phenotype 0 and 4.0 cm in phenotype 2; armour parts 1.0 cm in phenotype 0 and 2.4 cm in phenotype 2 (2 to 5 part numbers per slot); Beamdog's skinned HD parts 2.6 cm in phenotype 0 and 3.4 cm in phenotype 2. Bioware also restyled some by hand (shorter sleeves on dwarves); `variants` keeps the source's design. Make male versions from a male model and female from a female one: the meshes differ. Tested in game against Bioware's and Beamdog's own versions, side by side: robes, cloaks, classic and HD armour parts for human, dwarf, half-orc, elf and gnome, idle, casting, sitting and walking.

**Which bodies.** Without `--to`, `variants` makes a version for every body of the source's gender that has models of the same kind in the game install and the `--resource-dir` folders and haks: the six stock races, and any custom race whose parts you pass (named from `appearance.2da`); phenotypes 0 and 2 for armour parts; for robes and cloaks also the mounted phenotypes and any others that ship robes or cloaks (fighting styles), since each of those has its own copy. Bodies of the same shape (the same skeleton joints within 1 cm and the same base parts) are fitted once and the others get that fit, renamed: with the stock data a male robe goes to 35 other bodies, fitted 23 times. `--list-bodies` shows them. Skeletons and base parts are found the way the game finds them: a phenotype without a skeleton of its own uses the race's phenotype 0 skeleton, and a body part a phenotype lacks comes from its `phenotype.2da` `DefaultPhenoType`. A body whose robes have no legs (a centaur-like race) keeps the source's skirt where it was: give it its own design.

If a version needs a touch more room (a body showing through), or another silhouette (narrower shoulders, a tighter waist), make that one again with `--to` and `--width`, `--length` or `--shape`, and `--overwrite`.

Two things to know when you ship or test them:

- **Textures come from the part number, not the model.** The game colours a robe or armour part with the palette texture named after its number: `pmd0_chest200` first, then the human `pmh0_chest200` (all of Bioware's race versions share the human texture). A new part number needs a `pmh0_<slot><number>.plt`, whatever bitmap the model names. Cloaks take theirs from the `TEXTURE` column of `cloakmodel.2da` (`cloak_NNN`).
- **Beamdog's HD content shadows the stock names.** The game loads `bdhd_*.hak` from its `patch` folder above `override/` (but below module haks and `development/`), and it replaces the stock robes, cloaks and armour parts and their textures under the same names. A model in `override/` with a stock name is not shown, and a classic model with a stock number gets the HD texture, whose layout differs. Test from a hak or the module with your own numbers, as a released set does anyway.

| Flag | Description |
|---|---|
| `--to LIST` | Comma-separated bodies (`pmd0,pme2,pmh15`). Default: every body found of the source's gender with models of the source's kind, except the source's own body (see above); with no game install, the stock races in phenotypes 0 and 2 |
| `--dry-run` | Make nothing: list each version's file, whether it would be written, replace one or be skipped (it exists, no `--overwrite`), and how it would be fitted. With `--json`, `action` is `write`, `replace` or `skip`, and `reason` says why for a skip |
| `--list-bodies` | List the bodies found, with race, phenotype, part count, shape group and fallbacks (with `--json`, an array). Given a model, the bodies it would get versions for, and its own |
| `--compile` | Write compiled (binary) models instead of ASCII |
| `--width F` | Multiply the fit's width across every bone (`1.05`: 5% looser, `0.95`: tighter); 0.5 to 2, default 1. Feet, hands, shoulder pads and belts take it in all three directions |
| `--length F` | Multiply the fit's stretch along every bone; 0.5 to 2, default 1 |
| `--shape LIST` | Narrow or widen by body region after the fit: `shoulders=0.9,chest=1,waist=0.85,hips=1,hem=1.1` (factors 0.5 to 2). Each region's height and centre come from the body's joints; heights in between blend; vertices on the arms are left alone, so sleeves stay on them. For armour parts the regions are the torso's (no hem): shins and feet are left to `--width` and `--length` |
| `--preview-dir DIR` | Also write, per variant, two static preview models to DIR: `<name>.fit.mdl` (the variant where the game shows it on its body) and `<name>.body.mdl` (that body's base parts, without the variant's slot, or for a robe without the parts its row in `parts_robe.2da` hides). The variant is textured: its palette texture, found as the game finds it (see above), coloured with fixed colours and written there as a TGA. With `--json-lines` the source gets the same, on its own body. cleanmodels-qt's *Make Variants* shows these |

### Common flags

These flags work with all subcommands:

| Flag | Short | Description |
|---|---|---|
| `--json` | `-j` | Output results as JSON to stdout |
| `--json-lines` | | Stream NDJSON events (for GUI/tool integration) |
| `--verbose` | `-v` | Show all warnings and info |
| `--quiet` | `-q` | Suppress all output except errors |
| `--workers N` | `-w N` | Parallel workers for batch mode (default: CPU count) |
| `--recursive` | `-r` | Process directories recursively |
| `--overwrite` | | Replace an existing output file (never done by default) |

### report — submit a bug report

If you encounter a model that crashes or produces incorrect output, you can submit a report directly from the CLI. Reports are sent to a relay that creates a GitHub issue — no GitHub account required.

```bash
# Report a problematic model
cleanmodels report model.mdl

# Include details about what went wrong
cleanmodels report --error "missing faces after decompile" model.mdl

# Report multiple files with context
cleanmodels report --command "repair --fix-pivots" --notes "visual artifacts" tile1.mdl tile2.mdl
```

| Flag | Description |
|---|---|
| `--command` | The cleanmodels command that was run |
| `--error` | Error output or description of the problem (optional) |
| `--notes` | Additional notes or context |

The model files and text you send become a public GitHub issue; see [PRIVACY.md](PRIVACY.md) for what a report contains and how to have one removed.

Found something wrong, or a model that cleanmodels handles badly? Run `cleanmodels report` as above, or [open an issue](https://github.com/plenarius/cleanmodels/issues/new/choose). Include the output of `cleanmodels -v` and, if you can share it, the model file.

### Legacy mode

For backwards compatibility with [cleanmodels-qt](https://github.com/plenarius/cleanmodels-qt) and existing scripts, the old flat-flag interface still works:

```bash
cleanmodels --check --fix-pivots input/ output/
cleanmodels --decompile-only model.mdl output.mdl
```

CleanModels 3's own command line is accepted too, so tools that still generate it (NeverBlender's "detect options" for an external decompiler) keep working: `-d` decompiles only, `-i`/`--indir` and `-o`/`--outdir` are the input and output folders (default the current folder; the output folder is created), `-p`/`--pattern` picks the files (default `*.mdl`), and `-c` sets the classification. As in CleanModels 3, results replace files of the same name in the output folder.

```bash
cleanmodels -d -i models -o ascii -p "c_*.mdl"
```

## What it does

cleanmodels understands the full MDL format for Neverwinter Nights: Enhanced Edition, including all nine geometry node types (dummy, trimesh, danglymesh, skin, animmesh, emitter, light, reference, aabb) and their complete parameter sets.

**Validation** — 59 checks across structural integrity, geometry correctness (including skin bones and weights), parameter bounds, animation consistency, emitter configuration, and tile-specific rules.

**Repair** — Walkmesh pivot point reconstruction, AABB tree rebuilding, tilefade slice computation, degenerate face removal, animation length clamping, and more.

**Variants** — `variants` refits a robe, cloak or armour part (also Beamdog's skinned HD parts) made for one body to the other races and phenotypes, using the game's own skeletons, body parts and robes.

**Compile/Decompile** — Convert between ASCII and binary MDL formats. The compiler follows the engine's own mesh pipeline (normals, vertex merging, degenerate faces, face adjacency, tangents) and is checked against the NWN:EE game compiler on the engine-compiled models in the test suite. The same model compiles to the same bytes on every run and every platform. `COMPILE.md` describes how it works; known differences are listed in `RELEASE-v4.md`. The format it follows is written up, with evidence, in [nwn-mdl-spec](https://github.com/plenarius/nwn-mdl-spec).

## Specifications

The MDL parser and compiler trace to these references:

- [nwn-mdl-spec](https://github.com/plenarius/nwn-mdl-spec) — the NWN:EE MDL specification and conformance suite: what the engine was seen to do, with the evidence for each rule, machine-readable tables, and probe models with the game's own compiles. Rule IDs cited in this README and the code (`MDL-MESH-025`, `E68`) refer to it. Its probes and the game's compiles of them are in `tests/fixtures/engine/`, and the tests compile every probe and compare the result with the game's
- [nwn.wiki MDL Format](https://nwn.wiki/display/NWN1/MDL) — parameter-level documentation
- [xoreos-docs](https://github.com/xoreos/xoreos-docs) — Torlack's binary MDL specification and 010 Editor templates
- [neverwinter.nim](https://github.com/niv/neverwinter.nim) — Nim MDL implementation
- [nwnmdlcomp](https://github.com/nwneetools/nwnmdlcomp) — C++ MDL compiler reference

## License

MIT — see [LICENSE](LICENSE).
