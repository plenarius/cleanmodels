# Compile pipeline

`cleanmodels compile` turns an ASCII `.mdl` file into the binary, MDX-paired
form NWN:EE loads at runtime. The intent is to produce output that the engine
treats as interchangeable with what its own internal compiler would emit from
the same source — so a hak built from `cleanmodels`-compiled binaries doesn't
need the engine to recompile anything at load time.

We don't claim byte-for-byte equality with the game compiler. We do try to
match it semantically, and we have a test harness that diffs against
game-compiled binaries to catch drift.

## CLI surface

```
cleanmodels compile [flags] <input> [output]
```

Compile is intentionally narrow: it parses ASCII, runs the binary writer, and
writes the result. It doesn't repair or validate — for that, run
`cleanmodels check` or `cleanmodels repair` first (`check --fix` makes the safe
repairs, `repair --all` all of them). Pointing it at a directory batch-compiles
every `.mdl` inside.

The compile path is also reachable as part of an end-to-end ASCII → repair →
binary flow when `compile=true` is set after a `repair` invocation; see
`[cmd/cleanmodels/process.go](cmd/cleanmodels/process.go)`.

## File layout we produce

```
[ 0 .. 11 ]                 header_file: {0, core_len, mdx_len}
[12 .. 12+core_len-1]       core block:  model header + node tree + animations
[12+core_len .. EOF]        MDX block:   per-GPU-vertex streams (positions,
                                          UVs, normals, colors, index buffer,
                                          tangents, handedness, skin weights)
```

Pointers in the file come in two flavours:

- **Core-relative** `p` → file offset `12 + p`
- **MDX-relative** `p` → file offset `12 + core_len + p`

These conventions are inherited from the format itself (xoreos `NWN1MDL.bt`
binary template) and are reflected one-to-one in the compiler:
`pkg/mdl/compiler.go` writes everything via a `patchBuf` so we can reserve a
4-byte placeholder, write the data it should point to, and patch the offset
back into the right slot. Every read in `binary.go` mirrors a write here.

## Compilation order

1. **Pre-pass** — the geometry tree's children are sorted where the game
   sorts them (`reorderChildren`: a node with a child mesh whose
   transparencyhint is above 0 has its children sorted by libstdc++'s
   `std::sort`, non-meshes first, then meshes by hint; finding 42), and every
   node takes its part number: its position among the source's node blocks
   (`assignNodeIDs`, finding 41). With a supermodel (`assignNodeIDsFromSupermodel`,
   finding 43) a node at a path the supermodel has takes its number (a name
   the supermodel uses twice is told apart by its path), another child of a
   matched node -1, and the rest count_nodes + 1 + declaration index. Skin
   bones are addressed by position in the sorted tree (`treeIndex`).
2. **Geometry header** — `header_geometry` (112 bytes) + `header_model` (120
  bytes) + animation pointer array. Animation list pointers are written as
   placeholders and patched once each animation's core offset is known.
3. **Geometry node tree** — `writeNode` walks DFS; each node writes its
  own 112-byte `header_node`, type-specific sub-headers (mesh, skin, dangly,
   AABB, light, emitter, reference), then deferred face/MDX data, then its
   children.
4. **Animation blocks** — `writeAnimation` per animation, each with its own
  `header_animation` and an animation-node tree. The engine binds animation
   nodes to model nodes by part number, so each animation node takes the
   number the game's compiler gives it (`animNodeNumbers`, nwn-mdl-spec
   MDL-NODE-040): its path is walked down the geometry tree, and a match takes
   that geometry node's number; a node the geometry lacks gets -1 under a
   matched parent and otherwise its declaration index in the animation.
   An animation node takes its geometry node's type (MDL-NODE-041). A node
   the geometry lacks takes the type its own type word names, whatever keys
   it has, as the game's compiler does (nwn-mdl-spec MDL-NODE-044, engine
   fixture `zspec_animnogeo`): `trimesh` gets flags 0x21 and an empty mesh
   header, `light` 0x3 and `emitter` 0x5 with the header of one declared with
   no fields, `dummy` 0x1. It keeps the keys that type reads and drops the
   rest (an `alphakey` on a dummy). As a dummy, `tvd_udoor_09`'s
   `09_DWK_wg_closed` lost its alpha keys. The other mesh words (`skin`,
   `danglymesh`, `aabb`, `animmesh`) are not probed: they get the mesh flag
   and header, which keeps their mesh controllers; `reference` and `camera`
   stay dummies. The game writes the controllers in the order of their lines
   and leaves heap bytes in the empty mesh header and the emitter header; ours
   are in the fixed order and zeroed, which reads the same.
   The `animroot` cuts the tree as the game's compiler does (`pruneAnimTree`,
   nwn-mdl-spec MDL-NODE-045, engine fixture `zspec_animroot`): it is looked
   up among the animation's own nodes, depth first, by exact name (case
   counts; the geometry is not searched). On a match only the path from the
   root to that node and its subtree are written, while `count_nodes` keeps
   the ASCII's count; with no match (a missing name, another case, a node only
   the geometry has), or `NULL`, the whole tree is written. The animroot is
   stored as written. Up to 4.17.5 the whole tree was always written, so an
   animation with a matching animroot moved nodes the game's compile drops.
   Animations that share a name are all written, in file order (MDL-ASCII-062,
   `zspec_animdup`); the game plays the first.
5. **File header** — `{0, core_len, mdx_len}` is written last with the final
  buffer sizes, then `core` and `vol` are appended.

The trickiest part is ordering inside a mesh node. Type-specific sub-headers
(skin, dangly, AABB) must sit at fixed offsets the decompiler expects. To
avoid them being shifted by variable-length face data, the compiler defers
the face array write until after all sub-headers, and patches the faces
pointer back into the placeholder slot it left in the mesh header.

## Mesh compilation

`writeMeshHeaderInner` (`[compiler_mesh.go](pkg/mdl/compiler_mesh.go)`) does
the heavy lifting:

1. **Generate normals if missing** — `generateNormals` in
  `[compiler_normals.go](pkg/mdl/compiler_normals.go)` is a port of the
   game's `MdlNodeTriMesh::ProcessVerts`. For each face corner: a
   smoothing-group neighbour with a lower face index donates the normal it
   already received, unless it is nearly opposite (dot < -0.99); otherwise
   the corner starts from its own area-weighted face normal, adds the
   neighbours with a higher face index, and normalises. A zero sum falls
   back to the face's own unit normal. Smoothing group 0 never joins another
   face. The result depends on face order, as it does in the game.
   Normalisation is `gameNormalize`, a bit-exact float32 port of the game's
   `Vector::Normalize` (near-unit vectors are left alone, zero becomes
   `(1,0,0)`), which matters because a one-ulp difference splits vertices.
   We skip generation when the mesh already carries per-vertex normals.
2. **Build expanded mesh** — `buildExpandedMeshOpts` merges face corners
   into GPU vertices, like the game's `InternalGenVertices`. Two corners share
   a vertex when these match (`vertKey`, mirroring `NodeVertex::operator==`):
  - Position, UV0/UV1/UV2/UV3, normal and color, compared **by value**
   (`-0` equals `+0`, as with the game's float `==`).
  - The face's `mirrorlist` value (low byte), when the ASCII has one.
  - Skin meshes: the bone names and weights of the original vertex.
  - Danglymesh: the vertex constraint.
  - Tangents from the ASCII (`tangents`, when they cover every vertex and
   the mesh has normals): the tangent and the handedness as stored (−1 or
   +1). Corners that differ only there stay separate vertices, as in the
   game (nwn-mdl-spec MDL-MESH-010, probe `zspec_tanmerge`). Generated
   tangents come after the merge, so they are not in the key.
   Material index and smoothing group are **not** in the key. The game merges
   across both, and the EE-compiled oracle fixtures only match when we do
   too.
   Every mesh type merges against the whole vertex list (first equal vertex
   wins) except **AABB nodes**, where the game uses a different scheme and we
   follow it: a corner joins an existing vertex only through an earlier face
   that has at least two equal corners, the first such face wins, and a face
   with no such neighbour gets three new vertices.
   After merging, faces whose corners resolve to fewer than three distinct
   GPU vertices are dropped (see "Faces, AABB, skin, danglymesh"). Vertices
   those faces introduced stay in the arrays.
3. **Resolve tangents** — `resolveTangents` in
  `[compiler_tangents.go](pkg/mdl/compiler_tangents.go)` decides what to
   write into the tangent and handedness MDX streams. Three cases:
  - `mesh.Tangents` already populated (parsed from ASCII or recovered by
  the decompiler) and covers every GPU vertex → used as authored, with the
  sign of `W` as handedness.
  - The mesh is normal-mapped (`isNormalMapped`): a `NormalAndSpecMapped` or
  `NormalTangents` render hint, case-insensitive, on the mesh or in its
  material, and it has UVs + normals → generate via `generateTangents`, a
  port of the game's algorithm described below. This can **append cloned
  vertices**, so the vertex count is read after it runs.
  - Otherwise → leave both MDX pointers at `-1` ("not present"). The
  engine still works; it just regenerates them at load.
4. **Write the 512-byte mesh header** — fixed offsets, every field mirrored
  from the read in `binary.go readMeshHeader`. Pointers to
   positions / UVs / normals / colors / tangents / handedness are
   placeholders, patched after each block is written into MDX.
5. **Append vertex streams to MDX** — positions, then UVs (per stage),
  normals, RGBA colors (4 bytes each), the index buffer, tangents (Vec3),
  and handedness (one float per vertex). The decompiler reconstructs
   `Vec4{tangent.xyz, w}` from the tangent and handedness streams.

## Faces, AABB, skin, danglymesh

- **Faces** are written by `writeMeshFaceData` after all sub-headers are
emitted. Each face record carries the recomputed face normal and plane
distance, the material index, the three adjacency slots, and the three GPU
vertex indices. When tangent generation cloned a vertex, only the index list
uses the clone; the face record keeps the vertex from before, as the game's
do (nwn-mdl-spec MDL-MESH-043, probe zspec_tanmirror). Face normals and plane distances match the game's
`BuildNeighborLists` on every fixture node we compare.
- **Face adjacency** (`buildFaceAdjacency`) is a port of
`MdlNodeTriMesh::BuildNeighborLists`. Slot `k` holds the lowest-numbered
other face that shares the edge from corner `k` to corner `k+1`, matched on
source `verts` indices (not coordinates, not GPU vertices) in either
direction, or `0xFFFF`. The game runs it after degenerate faces were removed
but still reads the *source* face list by position, so on a mesh that lost
faces the numbers refer to source numbering and only the first n source faces
are searched. We reproduce that, and `TestCompiledFaceAdjacencyMatchesGame`
checks the bytes we write against the game's on 60 nodes.
- **Degenerate faces** are removed for every mesh except AABB walkmeshes.
After the vertex merge, a face with two corners on the same GPU vertex is
dropped, exactly like the game (`tdc01_g02_03` `object01`: 19 ASCII faces,
16 in the game binary and in ours). Face counts, the index buffer and the
face records all use the surviving faces. AABB nodes are skipped because
their authored tree indexes faces by position; see "Known gaps".
- **AABB walkmesh** trees are authored data. The game parses the tree from
the ASCII as written (`Parse(char const*, AABB*&)`) and never builds one;
across all 20 AABB nodes in the oracle fixtures the game's tree equals the
authored tree entry for entry. We read it the same way: the parser accepts
the game's inline form (`aabb minX minY minZ maxX maxY maxZ face` with the
rest of the preorder tree on the lines below, no count) as well as the older
`aabb N` form, and the writer emits the inline form. The only thing the game
adds is each internal node's `plane`, derived from its two children's box
centres (x if `|dx|` is strictly the largest, else y if `|dy| > |dz|`, else z;
negative when the right child is on the lower side; a tie is -z). We derive it
the same way, and `TestOracleAabbTreeMatchesGame` checks every walkmesh tree in
the oracle fixtures against the game's, plane included. A model with no tree,
or a tree that is not a complete preorder tree over the mesh's faces, gets one
built by `buildAABBTree` instead, a median split whose planes follow the same
rule (leaves 0, each inner node from its children): a compile of its decompile
reads the tree back and derives the same planes, so the two compiles match. `RebuildAABB` (in
`pkg/mdl/repair_walkmesh.go`) is a repair the user asks for and has no
game equivalent. Repairs that move a walkmesh's vertices (pivots, scale,
raise/lower, snap) move its tree's boxes with them.
- **Skin** writes per-bone weights into MDX after positions/UVs/normals.
Bones are addressed by tree position, and the bind lists (`qbone_ref_inv`,
`tbone_ref_inv`) have one entry per node of the tree the skin is bound to.
For a whole creature that is the model's own tree. A skinned **body part**
(`pmh0_neck001`, `pfe0_chest003`, ...) is bound in game to the creature
skeleton (`pmh0`), hung from the node `capart.2da` names for its part type
so the compiler finds that skeleton like a
supermodel (game install included) and numbers and binds against it. The
`capart.2da` is looked up in the same places, first found wins, so a custom
skeleton's own table is used; the stock table is only the fallback. Heads and
robes are the exception: the engine loads them as separate objects attached to
the creature (`AttachToObject`), so their skins bind to their own tree and they
compile like whole models. A weight on a bone that does not bind (not a node,
or for a body part not a node of the skeleton) is dropped before the strongest
four influences are kept, as the engine drops it when binding; the rest are not
renormalised. See
NWMAIN_FINDINGS.md findings 20-22. Without the skeleton it warns that the
part will render torn. `TestHDNeckBindMatchesEngine` matches the engine's
compile of the HD neck entry for entry.
- **Danglymesh** constraints are written after the mesh header so they sit at
the offset the decompiler expects.

## Tangent generation, in detail

`generateTangents` ports the game's `CalculateTangentSpaceBasis`. It runs
after the vertex merge, and the game only runs it for normal-mapped materials
when the file carries no tangents.

```
For each triangle (p0,p1,p2 positions; (u,v) texture coordinates):
  dv1 = v1 - v0;  dv2 = v2 - v0
  det = (u1 - u0) * dv2 - (u2 - u0) * dv1
  w   = +1 if det >= 0 else -1
  if det != 0:
    t = (dv2 * (p1 - p0) - dv1 * (p2 - p0)) / det       // not normalised
  else:
    t = (n0 + n1 + n2) / 3 with components rotated (y, z, x), w = +1

For each triangle corner, at vertex v:
  first triangle to reach v:    tangent[v] = t, handed[v] = w
  later triangle, same w:       tangent[v] += t
  later triangle, other w:      clone v (once per source vertex and w),
                                clone.tangent += t, re-point the corner
  animmesh nodes:               every triangle overwrites

For each vertex (clones included):
  t = normalize(t - n * dot(n, t))
```

The unnormalised `t` means larger triangles weigh more. A zero-determinant
triangle is not skipped; it gets a tangent from its normals. A clone copies
the UVs, normals, color and original-vertex index of its source, so skin
weights and dangly constraints follow it. A vertex no triangle touches keeps
handedness 0, as in the game.

We write the tangent as a vec3 stream and the handedness as one float per
vertex (`m_hHandednessToken`), exactly what the game stores; there is no
bitangent stream. `binary.go readMDXTangents` combines them back into
`Vec4{tangent.xyz, w}`.

## Reading the ASCII

`parser.go` reads numbers as the game does, with C's `sscanf` (finding 49):
`scanFloat` and `scanInt` take the number a token starts with (`1.5abc` is
1.5, `0x10` is 16, `1.#INF` is 1, `2.9` for an integer is 2) and report the
rest; the value itself is converted by Go's `strconv` (float32 correctly
rounded). An integer that is not a number is read as `TRUE` or `FALSE` (any
case) when it is one of those words. A vector line and a list entry are read
in order up to the first value that is not a number or has more after it; the
values not reached keep their default (0 in a list), as in the game. Refused,
reported, with the parameter keeping its default: text that isn't a number,
NaN and infinity, floats outside the float32 range, integers outside int32
(the game wraps them), numbers over 400 characters (`maxNumberLen`:
`strconv.ParseFloat` misreads some valid numbers past 800 digits), and a list
count with more after it (the game then reads the rows as binary data).
`ScanNumber` and `ScanInteger` expose this for the Python port's parity test;
the scanner was checked against glibc's `sscanf` on the test's 140,000 number
strings and 37,000 more (the only difference: glibc rounds the subnormal
`0x1.000001p-150` to 0).

A `parent` names a node the game's way (nwn-mdl-spec MDL-NODE-002): the
first node of that name in a depth-first walk of the tree built so far, not
the nearest one declared before, so of two nodes of one name a child joins
the one the walk reaches first (`resolveGeomTree`, `resolveAnimTree`). Of
several `parent NULL` nodes the last is the root and the earlier trees are
not written, though their nodes keep their numbers and count in the header
(MDL-NODE-003); the compiler names them in a warning. A second `verts`,
`tverts`, `tverts1`-`3`, `normals` or `colors` list in a node replaces the
first, and a second `faces` list is dropped (MDL-ASCII-054). A second key
list of one controller in an animation node replaces the first: the game
writes both as two controllers and applies the second last (MDL-CTRL-037),
and running one on from the other would make the times go backwards. Each
of these is reported.

A keyword a node's parser does not read is ignored, as the game ignores it,
with a warning naming the keyword it resembles (`setfillumcolor`, NWmax's
`ambient_only`; finding 48). `parent` is read only in lower case, as in the
game, so a node whose only parent line is `PARENT` is left out; the other
words the game matches case-sensitively (`node`, `endnode`, `endlist`, `event`,
`animlength`, `endmodelgeom`, `doneanim`, `donemodel`) are read in any case
with a warning.

## The compile cache

`compile --cache-dir` (`cmd/cleanmodels/cache.go`) stores each compile under a
key made of the cleanmodels version and a hash of its executable, the model's
bytes and file name, `--force`, and the supermodel and resource search paths.
With the key it stores the resources the compile looked up, as the compiler
reports them through `CompileOptions.Dependency` (`pkg/mdl/deps.go`): kind,
name, which search path, whether it was found and the SHA-256 of what was.
The supermodel chain is reported from `supermodelInfo.lookups`, so a
supermodel taken from the process's `supermodelCache` still reports the ones
below it. A stored compile is reused only when `ResolveDependency` finds every
one of them the same again, the way ccache's direct mode works: a lookup that
found nothing and would now find a file is a change like any other.

The dependencies are the compiler's own lookups, so there is no list to keep
in step: a new lookup in the compiler reports itself once it goes through
`c.record`. Decompiling binary input looks up skeletons outside the compiler,
so binary input is not cached.

A hit has to stay cheap next to a compile, so resolving its dependencies
doesn't list folders: `dirNames` (`pkg/mdl/resources.go`) lists each folder
searched once per process and reuses the listing while the folder's
modification time is unchanged, which costs a stat per folder and lookup.
A folder changed in the last few seconds is listed again on every lookup, as
a coarse file-system clock could leave its time unchanged through a second
change. The file found is still stat'ed each time for its size and time, so a
file rewritten in place is noticed too.

## Same output everywhere

The compiled bytes depend only on the model and the files found next to it or
in the game: never on map iteration order (`TestSupermodelDuplicateNamesDeterministic`)
or on the platform's float-to-integer conversion (`TestClampByteOutOfRange`;
values are clamped before converting). The Python port's parity test would
catch either: it needs Go's output to be one fixed answer.

## How we test it


| Layer                                              | Tests                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    | What they catch                                                            |
| -------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | -------------------------------------------------------------------------- |
| **Unit** — algorithms                              | `TestGenerateTangentsSimpleQuad`, `TestGenerateTangentsNoUVs`, `TestGenerateTangentsDegenerateUVs`, `TestGenerateTangentsZeroDeterminantUsesNormals`, `TestGenerateTangentsClonesVertexAtMirroredUVs`, `TestGenerateNormals*`, `TestBuildExpandedMesh*`, `TestBuildFaceAdjacency*`, `TestCompilerHeaderSizes`, `TestMeshHeaderSize`                                                                                                                                                                                                                                                                                                                                                                      | Header byte layouts, tangent direction on known geometry, NaN/inf handling |
| **Roundtrip** — compile → decompile preserves data | `TestRoundtripDummy`, `TestRoundtripTrimesh`, `TestRoundtripAnimation`, `TestRoundtripLight`, `TestRoundtripEmitter`, `TestRoundtripDanglymesh`, `TestRoundtripSkin`, `TestRoundtripReference`, `TestRoundtripAlphaZero`, `TestRoundtripAlphaDefault`, `TestRoundtripAnimationControllers`, `TestRoundtripEmitterControllerOrder`, `TestRoundtripNodeNameCase`, `TestRoundtripTangentsNormalSpecMapped`, `TestRoundtripNoTangentsWithoutUVs`, `TestRoundtripPreservesAuthoredTangents`, `TestRoundtripGeometryPreserved` | We can read back what we wrote without losing fields                       |
| **Batch** — compile a folder                       | `TestBatchCompilePlaceables`, `TestBatchCompileDecompiled`, `TestOracleCompileAll`                                                                                                                                                                                                                                                                                                                                                                                                                                       | Real-world ASCII files don't crash the compiler; output is decodable       |
| **Parity** — the Python port against Go            | `python/parity_parse.py`, `python/parity_compile.py` (CI's `python` job): every fixture and 20–40 mutations of each (dropped and duplicated lines, nudged and junk numbers, renamed parents, corrupted binaries), compiled bytes and warnings compared                                                                                                                                                                                                                                                                                                                                            | The port matches; also, Go itself giving different answers for one input |
| **Oracle** — diff against game-compiled binaries   | `TestOracleCompare`, `TestOracleVertexParity`, `TestOracleTangents`, `TestOracleFaceAdjacency`, `TestCompiledFaceAdjacencyMatchesGame`                                                                                                                                                                                                                                                                                                                                                                                                                                                      | Our output matches what NWN:EE itself produces                             |


The oracle suite is the strongest signal we have. It compares our binary
output against binaries the game compiler produced from the same ASCII
sources. The fixtures and methodology live in
`[tests/fixtures/oracle/README.md](tests/fixtures/oracle/README.md)`.

### Oracle coverage today

26 ASCII fixtures in `ascii/`, 19 of which have an engine-compiled binary in `game_binary/` (the rest are compile-only), plus 18 tangent pairs.
Coverage spans:

- Static placeables and UI assets (perfect-parity baselines)
- Tileset tiles with AABB walkmeshes
- Character body parts (head, neck, torso): plain trimeshes. The only skin
  with an engine-compiled binary in the fixtures is `c_marilith2`'s tail
  (384 vertices, weights compared); more skins were compared by hand, see
  NWMAIN_FINDINGS.md "Skin compared with the engine's compile"
- Dangly meshes (`squid`, `c_marilithe`, `plc_guillo2`, `c_marilith2`)
- Emitters (`zlc_o23`, `c_elemashm`, `PLC_D01`, `c_marilith2`)
- Lights (`plc_dd27`, `plc_nc03`)
- Animations (1 anim → 67 anims across the suite)
- Hak-sourced ASCII overrides (Layonara `wsf10` tiles, `tin01` stair tiles)

What `TestOracleVertexParity` enforces: per-mesh-node GPU vertex count
matches the game **exactly** unless the divergence is recorded in
`vertParityBaseline`. New fixtures default to strict equality, so a
regression in dedup behaviour fails loudly. Stale baseline entries also fail
the test, which keeps the baseline honest.

What `TestOracleTangents` enforces: mean `|dot(ourTangent, gameTangent)|`
across all matched face corners must clear **0.99**, and the bad-corner
ratio (`|dot| < 0.5`) must stay below **1%**. Because we port the game's
algorithm, the core-game fixtures match to 1.0000 and the worst fixture (a
hak tile whose ASCII is a different revision of the binary) is 0.9974.

What the adjacency tests enforce: for the fixtures whose binary was compiled
from exactly this ASCII by the EE compiler, the adjacency bytes we write equal
the game's on every node (60 nodes). Other fixtures are base-game assets built
by the legacy tool, whose adjacency was computed before faces were removed, or
ASCII/binary pairs from different revisions, so they cannot be compared.

## Known divergences (intentional, not bugs)

These show up as documented baseline entries in `vertParityBaseline` or as
notes in the fixture README:

- **Legacy-tool binaries.** `Red_M_Torso.mdl`, `pmh0_head001.mdl` and
`ctl_compass.mdl` are shipped base-game assets with more GPU vertices than we
emit. In every case the difference equals the number of exact-duplicate
vertices (identical position, UV, normal and color) in the game binary:
`torso_g` 62, `pmh0_head001g` 119, `ctl_compass` `box01` 104 and
`cmp_pointer` 4. The game's own merge cannot leave those behind, so these
binaries were not produced by the EE compile path and nothing in the engine
can be mirrored to match them. Both versions render identically. They are
the only entries left in `vertParityBaseline`.
- **Legacy adjacency.** In the same kind of binary (`PLC_D01`,
`abp_weaprack_1`, `c_marilith2`, `plc_guillo2`, `plc_nc03`, `tdc01_a01_03`)
the stored adjacency can hold numbers at or above the face count, because
the legacy tool computed it before faces were removed. We write what the EE
compiler would write.
- **Drifted fixtures.** A few `tin01_*` hak tiles pair an ASCII with a
different revision of the binary, so tangents on some corners differ in sign
or handedness: 0.65% of corners across the 18 `tangent_pairs` models, and the
worst model (`tin01_a02_03`) is 97.3% exact. The core-game tangent fixtures
are exact.

- **Skin vertices with more than four weights.** The game reads the first
four `bone weight` pairs of a row and nothing after them, and does not
renormalise (nwn-mdl-spec MDL-SKIN-002). cleanmodels keeps the four heaviest
and renormalises them to 1 (v4, `pickTopBoneInfluences`), so such a vertex
deforms differently from the game's compile of the same ASCII (Layonara's
robes `p*_robe238`-`240`).

## Known gaps

- **Short controller lines.** The game writes a controller with as many
  columns as the line had values (`position 1.5abc 2 3` gives one column);
  we write the full width, with the values not read at 0. The game applies
  a controller by its column count and leaves the rest of the field at its
  initial value, 0 for every such field (finding 50), so both place the node
  at (1.5, 0, 0).
- **Position and orientation controllers.** A non-root node with no
  `position` or `orientation` line gets both, with their identity values;
  the game writes neither (see `compiler_controllers.go`, issue #12).

- **MDL classification drift.** A few sources we received had ASCII
classifications that don't match the binary the game shipped (e.g.
`c_nightmare.mdl` ASCII `Tile`, binary `Character`). These are excluded
from the structural diff because no compiler choice can make them match.
- **Hak-only binaries with no surviving ASCII.** Some shipped haks include
pre-compiled binaries whose ASCII source was never re-emitted. We skip
these in the oracle suite (`hakBinaryOnlySkipList` in `oracle_test.go`)
because there's no apples-to-apples comparison to make.
- **Degenerate faces on AABB nodes (a decision, not a gap).** The game's
delete loop runs for AABB nodes too, but it does not touch the authored tree:
the `aabb` text is parsed straight into a tree object and nothing re-indexes
its leaf faces afterwards, so after a delete every later leaf points one face
too far. (Read in `MdlNodeAABB::InternalGenVertices` and `InternalParseField`;
see NWMAIN_FINDINGS.md finding 6.) We keep every face on AABB nodes so the
tree stays valid. This affects real models: 88 of 20,476 Layonara and 33 of
2,652 NWNCQ walkmesh models have such a face, so a walkmesh compiled here can
carry a face or two more than the engine's own load of the same ASCII.
- **The render hint field** is what the engine's `ExtractRenderHint` gives
(case-insensitive): `None` 1, `NormalAndSpecMapped` 2, `NormalTangents` 3,
anything else 0. Before v4.9.0, `None` and `NormalTangents` were written as 0.
- **Render hint inference needs the materials.** With no `renderhint` on the
mesh, the game takes the hint from the mesh's `.mtr` material. We do the same
(`isNormalMapped`), but only when `--resource-dir` or the game's own data can
reach that material. The game's data is found from `--game-dir`, then
`$NWN_ROOT`, then the usual Steam and GOG install folders; `--verbose` says which
was used and one note is printed when none is found. Without any, only an
explicit `renderhint` counts, and the engine regenerates tangents at load. An
install in an unusual place still needs `--game-dir` or `NWN_ROOT`, and the same
model can compile differently on a machine with NWN installed and one without.
- **A missing material is warned about.** A mesh whose `materialname` names a
material that no resource location has gets a warning (`mesh "x": material
y.mtr not found in ...`), saying what the mesh gets instead: tangents from its
own `renderhint`, the hint of its bitmap's `.mtr`, or no tangents. Without it, a
missing `.mtr` silently meant no tangents. A `bitmap` with no `.mtr` is not
warned about: most textures have none, and a missing one cannot be told from
that. Nothing is warned about when there are no resource locations at all
(library calls without `ResourceDirs`).
- **No open-ended fuzzing.** Parsing untrusted ASCII is bounded by alloc
tracking and a max-depth guard. The Python parity tests run the parser and
compiler on thousands of deterministic mutations of the fixtures (and, before a
release, of the game's models), which is how the run-to-run and platform
differences above were found, but there is no `go test -fuzz` harness.
- **Bone limit and triangle limit are check-only.** The compiler will write
binaries that exceed engine limits if asked; the `bone_limit` and
`triangle_limit` checks (`pkg/checks/geometry.go`) flag them but don't
refuse compilation.

## Python port

`python/cleanmodels` mirrors the ASCII parser (`parser.py`) and the compiler
(`compiler*.py` and what they call) for tools that can't ship the Go binary,
such as Neverblender. CI checks them byte for byte against the Go build of the
same commit (`python/parity_parse.py`, `python/parity_compile.py`): every
fixture and mutations of each, compiled bytes and warnings included. Changes
here need the same change there; see `python/README.md`.

## Useful entry points


| Concern                      | File / function                                                          |
| ---------------------------- | ------------------------------------------------------------------------ |
| Top-level orchestration      | `pkg/mdl/compiler.go` — `Compile`, `writeModel`                          |
| Mesh header + MDX writes     | `pkg/mdl/compiler_mesh.go` — `writeMeshHeaderInner`, `buildExpandedMesh` |
| Tangent generation           | `pkg/mdl/compiler_tangents.go` — `resolveTangents`, `generateTangents`   |
| Normal generation            | `pkg/mdl/compiler_normals.go` — `generateNormals`                        |
| Node tree + sub-headers      | `pkg/mdl/compiler_node.go`, `compiler_controllers.go`                    |
| Format constants and offsets | `pkg/mdl/binary.go` (read side defines the layout we mirror)             |
| Oracle fixtures and workflow | `tests/fixtures/oracle/README.md`                                        |


