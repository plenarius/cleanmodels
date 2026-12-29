# Clean pipeline

`cleanmodels check` and `cleanmodels repair` are the validation and auto-fix
half of the toolchain. `check` runs read-only diagnostics; `repair` runs the
same diagnostics with `fix=true` so the registered fixers can mutate the
model, plus a set of optional structural/tile/placeable transforms that live
outside the check registry. Together they're what we mean by "cleaning" a
model.

We try to be honest about what we cover, what we just warn about, and where
we differ from the legacy Prolog tool. Expect drift in edge cases — file an
issue with a minimal reproducing fixture if you hit one.

## CLI surface

```
cleanmodels check   [flags] <input>
cleanmodels repair  [flags] <input>
```

Both accept a single file or a directory (recursive with `--recursive`).
`check` runs every check in the registry with `fix=false`: it reports on the
model as written and changes nothing, so a later check sees what an earlier
check would fix. `repair --check` runs the same checks with `fix=true`, each
fix applied before the next check runs, and `repair` additionally applies
whichever optional transforms are enabled by flag. Pass `--dry-run` to repair
to see what would change without writing anything.

`check --fix` makes only the repairs that change nothing drawn, walked on or
animated: `faceless_trimesh`, `parent_order`, and rebuilding an AABB tree that is missing or
malformed. It tries every other repair on a copy and reports those that would
do something, with the `repair` command for them. A new fix is left to `repair`
until it is added to `safeFixes` in `pkg/checks/registry.go`.

In `--json` and `--json-lines` output, a finding's `"fixed"` is `true` only
when its fix was applied to the model. Without `--fix` (and with `--dry-run`)
it is always `false`, and the message says what the fix would do ("would be
renamed to ...") instead of what it did. Up to 4.17.5, plain `check` applied
the fixable checks in memory, reported them as `"fixed": true` with messages
in the past tense, and those fixes hid later findings; nothing was written.

Checks can be selected explicitly:

```
--include-check geometry.foo,parameters.bar
--exclude-check tiles.x
```

These take comma-separated check names; the empty set means "all".

`cleanmodels-qt` (the Qt frontend) exposes the same checks as a tree of
selectable items — same registry on both sides, no separate wiring.

## What runs in the registry

59 checks live in [pkg/checks/](pkg/checks/), grouped by file:

- **structural.go** (12 checks) — root/dummy invariants, parent links, name
uniqueness, name length, supermodel reference, classification, lines after
`donemodel`.
- **geometry.go** (10 checks) — vertex/face counts, degenerate faces,
multi-edges, normals, AABB tree shape, walkmesh material clamping.
- **parameters.go** (9 checks) — alpha/diffuse/specular ranges, tex slot
counts, materialname / texture resref length validation, render hint
validity.
- **skin.go** (7 checks) — skin weights that name bones the model does not
contain, vertices with more than four influences, vertices with no usable
bone (drawn at the origin in game), skinned body parts whose bones or attach
node are missing from the creature skeleton (these two read the skeleton and
its capart.2da from the same places compile does), skinned body parts whose
weights name nodes called after the part itself, such as its root or shadow
mesh (the game binds a part only to the creature skeleton), and a names-and-counts summary of each skin (its
node chain, bones and their tree positions, no coordinates) that can be
shared without sharing the model.
- **node_types.go** (7 checks) — node-type-specific field validation
(rotatetexture only on tiles, danglymesh-required fields, etc.).
- **emitters.go** (7 checks) — emitter percent ranges, blend/render/update
string validity, particle limits, lifetime sanity.
- **animations.go** (4 checks) — controller key time ordering, animation
length, transtime, animroot reference.
- **tiles.go** (3 checks) — tile classification implications: walkmesh
presence, day2night/night2day length floor, tilefade Z constraints.

Each check returns a list of `CheckResult` values; running with `fix=true`
asks each check to mutate the model in place when it can. Some checks are
diagnostic-only (e.g. parameter range warnings); those are noted in the
result message.

`cleanmodels check --list` prints every check with its category, whether it
can fix, and a one-line description. Severities to know about, after a check
of 94,719 Layonara models showed these rules reporting valid models:

| Check | Severity | What it reports |
|---|---|---|
| `base_dummy_wrong_type` | warning | The root node (parent `NULL`, named after the model) is not a dummy. The engine takes whichever node has parent `NULL` as the root (nwn-mdl-spec MDL-NODE-001) and the compiler handles a mesh root; parts with a mesh root (`pmh0_chest201`, `pmh0_head154`) draw correctly in game. It was fatal up to 4.17.5. `repair --wrap-root` puts a dummy above it. |
| `base_dummy_parent_null` | error | No node has parent `NULL`, so the model has no root. The root is found by its `NULL` parent, not by the model's name, so a mesh that shares the model's name under a dummy root is not reported (`duplicate_node_names` reports the shared name). The fix makes the node named after the model the root. |
| `parent_order` | error | A node, in the geometry or an animation, whose parent exists but is not in the tree when the node is read: it comes later in the file, has no `parent` line itself, or is under a root that a later one replaced. The game looks a parent up, in any letter case, among the nodes it has already read, and crashes when it finds none (nwn-mdl-spec E72, MDL-NODE-002, MDL-NODE-003). The fix moves the node behind a later parent; it is not made when a name is used twice and the move would change a parent, or in a cycle. ASCII models only: a binary names no parents. |
| `animation_missing_parents` | error | An animation node whose parent is not a node of the same animation; the game does not look in the geometry, and crashes in the same place. The fix takes the parent from the model's own geometry, when the node's name is used once in the geometry and once in the animation and that parent is once in the animation too. A child of the geometry's root goes under the animation's root, whatever its name. Otherwise it is only reported. ASCII models only. |
| `renderhint_consistency` | info | A mesh with a `renderhint` and no `materialname`, or the reverse. Both are valid: the mesh's own hint is used (MDL-MESH-040), and a mesh with none takes its material's (MDL-MESH-041). It has no fix; up to 4.17.5 it was a warning whose fix cleared both and stripped normal mapping. |
| `tangent_validation` | warning | Tangents of zero length (drawn as white streaks; the fix drops them so the compiler computes them), and, for binary input only, a normal-mapped mesh that stores no tangents. An ASCII model needs none: the compiler generates them for hints 2 and 3 (MDL-MESH-042). |
| `text_after_donemodel` | warning or info | Lines after the first `donemodel`. The game does not stop there: it reads to the end of the file, but outside a block it runs only the top-level keywords (MDL-ASCII-020), so an animation there is read and a node block or anything else is not. The parser reads them the same way. A warning when the game reads something there (an animation, another top-level keyword) or a node block is dropped, naming them; info when the lines are junk the game ignores entirely. Up to 4.17.5 the parser added such nodes to the geometry (two `tps01` doors got two stray nodes each from a pasted tail). |
| `duplicate_animations` | warning | Animations that share a name, compared case-insensitively. The game's compiler keeps every copy in file order, and the engine plays only the first (MDL-ASCII-062); the message names it. The fix keeps the first copy unchanged and drops the later ones. Up to 4.17.5 it was an error, and its fix merged the copies' keys and events into the first, which changed what plays. |
| `null_bitmaps` | warning | A trimesh or skin drawn with no bitmap; the fix sets `render 0`. Armour parts (`p<gender><race><phenotype>_<slot><number>`, such as `pfb0_legl081`) are skipped: the game textures them from the part's PLT whatever their bitmap (E30), so `render 0` would hide them. |

## What `repair` does on top of the checks

Repair-only operations live in `pkg/mdl/repair_*.go` and are guarded by
explicit flags. They are not run by `check` and are not part of the registry:

- **Geometric repairs** — `--strip-degenerate`, `--split-multi-edge`,
`--snap-vertices`, `--scale`, `--scale-x/-y/-z`.
- **Pivot/structure** — `--fix-pivots`, `--fix-aabb`, `--reparent-children`,
`--wrap-root`.
- **Tile-specific transforms** — `--tilefade-z`, `--retile-water`,
`--retile-ground`, `--rotate-water`, `--rotate-ground`, `--raise`,
`--lower`, `--chamfer`, `--water` + `--dynamic-water`,
`--foliage`, `--splotch`.
- **Placeable transforms** — `--placeable-transparency`,
`--standardize-texture0`, `--strip-ee-extras`.
- **Material/render overrides** — `--render-override`, `--shadow-override`,
`--force-white`, `--merge-by-bitmap`, `--cull-invisible`.
- **Walkmesh** — `--remap-walkmesh-material FROM:TO`.
- **Tilefade undo** — `--tilefade-undo`.
- **Animation length floor** — `--fix-animations`.

Each of these returns a list of human-readable messages summarising what was
done; they go straight into the JSON `repairs` array per file.

### Chamfer

`--chamfer add` walks every mesh node, projects vertices into world space via
the parent chain, finds open boundary edges sitting on `X = ±5` or
`Y = ±5` whose face normal points roughly upward, and synthesises two
"Rosenkrantz Chamfer" triangles per edge. The new triangles are tagged with
smoothing group `1048576` and material `21` so they can be deleted again
later; vertex coordinates are offset 3 cm outward and 3 cm down. The world →
local back-projection means chamfering on a non-tile-aligned mesh inside a
nested transform chain still snaps to the tile grid.

`--chamfer delete` is the inverse: every face whose smoothing group is
`1048576` and whose world-space geometry matches one of the chamfer patterns
in `is_chamfer/3` (axis-aligned or corner-aligned, off-axis vertex within
1–5 cm of the boundary) is removed. Vertices and tverts that no remaining
face references are then dropped, and per-vertex normals/colors/tangents/
weights/dangly constraints are compacted in lockstep.

Implementation lives in `pkg/mdl/repair_chamfer.go` and
`pkg/mdl/repair_chamfer_add.go`; the world-space transform composer is
`pkg/mdl/transforms.go`, half-edge enumeration is `pkg/mdl/halfedge.go`.

### Dynamic water

`--water` flags a node as a water plane (matched against the bitmap key list
plus the eight stock `shiny_water` bitmaps). `--dynamic-water` then chooses
how the flagged node should behave:

- `**yes`** — leave the existing animmesh intact (no-op).
- `**no`** — drop the `AnimMeshData` (sampleperiod, animverts, animtverts,
clip rect) so the node serialises as a plain trimesh. Flat, static water.
- `**wavy`** — tessellate the plane to a 2 m pitch, weld the resulting
duplicate vertices, ensure a `default` 10 s animation exists, and emit
six per-vertex keyframes (`v, v', v'', v''', v'''', v`) into `animverts`,
with `Z`-perturbations driven by the legacy `perturb/12` polynomial. UVs
are static across frames. The per-tile wave amplitudes come from a
seeded RNG keyed on `model_name + node_name` so two runs over the same
input produce byte-identical output.

For `wavy`, the pre-pass also bakes the node's local transform chain into
the vertex positions and reparents the node directly under the model root,
matching the legacy raise-to-tile + zero-orientation + zero-position
sequence. This is needed because the perturb function operates in tile-local
coordinates.

Implementation: `pkg/mdl/repair_water.go`. Tessellator and welder are
shared utilities (`pkg/mdl/tessellate.go`, `pkg/mdl/weld.go`).

## Testing strategy

- Unit tests for every individual repair: see `pkg/mdl/repair_*_test.go`.
These build small synthetic meshes with hand-crafted edge cases and
assert post-conditions on vertex / face counts, indices, controllers, and
AABB structure.
- Integration tests for the check registry: `pkg/checks/*_test.go` walk the
fixture sets in `tests/fixtures/`.
  - `tests/fixtures/clean/` (5 files): models that pass every registered
  check. Adding new checks should not require changing these fixtures.
  - `tests/fixtures/broken/` (7 files): models that intentionally trip a
  specific check; each fixture is paired with the exact check it should
  fire.
- Determinism tests for the new repairs that involve any randomness:
`TestApplyWavyWater_Deterministic` runs the wavy-water generator twice
on the same input and asserts byte-identical animvert output.
- The `compile` / `decompile` oracle suites (see `COMPILE.md`,
`DECOMPILE.md`) indirectly exercise some of the repair paths because
several repairs run before compile in the end-to-end test harness.

## Known divergences from the legacy Prolog tool

- **Welder**: the legacy welder buckets vertices by a hash of position +
weight + constraint + color, and refuses to merge two vertices when
their averaged face normals are nearly opposite (dot < −0.9, the
back-of-thin-sheet case). We do bit-exact position welding by default and
expose `WeldOptions.PreserveOpposite` for callers that want the normal
divergence guard. The wavy-water repair turns it off because water is a
flat plane; for general re-welding callers should set it.
- `**weld_tverts`** (legacy) and the Prolog `recompute_normals` step are
not yet ported — the welder doesn't touch the UV index space, and we
rely on `compiler_normals.go` to regenerate per-corner normals during
compile when smoothing groups are present.
- `**make_midpoint_tvert`** in the legacy tessellator dedupes against
existing TVerts; we don't, so a heavily tessellated water plane produces
more TVerts than the Prolog version. Visually identical, slightly
larger MDX block.
- **Chamfer patterns**: legacy `is_chamfer/3` enumerates 24 explicit
rotations (3 vertex permutations × 8 boundary cases). We collapse those
into two predicates (`isChamferAxisAligned`, `isChamferCornerAligned`)
iterated over 3 vertex permutations × 8 boundary signs. Coverage should
be identical; if you hit a chamfer that survives `--chamfer delete`,
please file an issue with the offending face.

## Known gaps

- The Prolog tool has a small "MDL ASCII repair" step that fixes
whitespace and parameter ordering on the way in. We rely on the parser
being permissive and the writer being canonical instead, so there's no
separate ASCII-cleaning pass.
- `--chamfer add` is conservative about face normal: we require the cross
product of `(V2-V1, V3-V1)` to point upward (`Z > 0.866`) and have
small horizontal component perpendicular to the boundary. Faces wound
the other way (CCW vs CW) won't qualify. The legacy code also requires
this, but it's worth knowing if you have a tile that uses non-standard
face winding.
- Multi-channel UV welding: we don't currently weld TVerts1/2/3. If you
use those channels and want them re-welded after a repair, file an
issue with a sample.

