# Changelog

Changes for each version are on the
[releases page](https://github.com/plenarius/cleanmodels/releases). This file
lists what a release changes for scripts and tools that call
cleanmodels.

## Unreleased

- Two new checks find ASCII models that crash the game while it reads them.
  Both are errors, so `check` exits 1 on such a model.
  `animation_missing_parents`: an animation node whose parent is not in the
  same animation. `repair --check` takes the parent from the model's geometry
  where that is certain. `parent_order`: a node, in the geometry or an
  animation, that comes before its parent. `check --fix` moves it behind.
- The `missing_parents` repair attaches a node to the root whatever the root is
  called. It used the model's name, so in a model whose root has another name
  the parent was still missing.

## v4.19.0

- `check --fix` makes only the repairs that change nothing drawn, walked on or
  animated: it rebuilds a walkmesh tree that is missing or malformed and sets
  `render 0` on a mesh with no faces. It used to make every repair, including
  moving walkmesh pivots and splitting meshes for tilefade. What it leaves
  alone it reports in one line, with the `repair` command that does it
  (`left_undone` in JSON). `repair --all --check` makes every repair, as
  before. Exit codes are unchanged.
- `check --list` has a `safe` field: the check's fix is one `check --fix` makes.
- Nodes under no root, or under an earlier root than the last, are written
  back instead of being left out of the ASCII without a word.
