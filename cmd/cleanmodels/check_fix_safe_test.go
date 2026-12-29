package main

import (
	"bytes"
	"encoding/json"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"testing"

	"github.com/plenarius/cleanmodels/pkg/checks"
	"github.com/plenarius/cleanmodels/pkg/mdl"
)

// fixModel wraps geometry nodes and animations into a model.
func fixModel(name, class, nodes, anims string) string {
	return "newmodel " + name + "\nsetsupermodel " + name + " NULL\nclassification " + class +
		"\nbeginmodelgeom " + name + "\nnode dummy " + name + "\n parent NULL\nendnode\n" + nodes +
		"endmodelgeom " + name + "\n" + anims + "donemodel " + name + "\n"
}

func fixAnim(model, name, body, nodes string) string {
	return "newanim " + name + " " + model + "\n" + body + "node dummy " + model + "\n parent NULL\nendnode\n" + nodes +
		"doneanim " + name + " " + model + "\n"
}

const (
	oneFace  = " verts 3\n  0 0 1\n  1 0 1\n  0 1 1\n tverts 3\n  0 0 0\n  1 0 0\n  0 1 0\n"
	face0    = " faces 1\n  0 1 2 1 0 1 2 0\n"
	drawn    = " bitmap tex\n"
	walkmesh = " verts 4\n  -4 -4 0\n  4 -4 0\n  4 4 0\n  -4 4 0\n faces 2\n  0 1 2 1 0 0 0 1\n  0 2 3 1 0 0 0 1\n"
	goodTree = " aabb -4 -4 0 4 4 0 -1\n  -4 -4 0 4 4 0 0\n  -4 -4 0 4 4 0 1\n"
)

func fixMesh(name, parent, body string) string {
	return "node trimesh " + name + "\n parent " + parent + "\n" + body + "endnode\n"
}

func fixEmitter(body string) string {
	base := " update Fountain\n render Normal\n blend Normal\n texture fxpa\n sizestart 1\n"
	return "node emitter em\n parent m\n" + base + body + "endnode\n"
}

// runCheckFix runs check --fix on text and returns the exit code, the output
// file's path and bytes, and the result as JSON and as text.
func runCheckFix(t *testing.T, name, text string, args ...string) (code int, out string, written []byte, res Result, human string) {
	t.Helper()
	dir := t.TempDir()
	in := filepath.Join(dir, name+".mdl")
	if err := os.WriteFile(in, []byte(text), 0o644); err != nil {
		t.Fatal(err)
	}
	out = filepath.Join(dir, "out", name+".mdl")
	if err := os.Mkdir(filepath.Dir(out), 0o755); err != nil {
		t.Fatal(err)
	}
	args = append([]string{"--fix", "--color", "never"}, args...)
	stdout, stderr := captureStdio(t, func() { code = cmdCheck(append(append([]string{}, args...), "--json", in, out)) })
	if err := json.Unmarshal([]byte(stdout), &res); err != nil {
		t.Fatalf("%v\n%s\n%s", err, stdout, stderr)
	}
	written, err := os.ReadFile(out)
	if err != nil {
		t.Fatalf("no output: %v\n%s", err, stdout)
	}
	human, _ = captureStdio(t, func() { cmdCheck(append(append([]string{}, args...), "--overwrite", in, out)) })
	return code, out, written, res, human
}

func parseText(t *testing.T, text []byte) *mdl.Model {
	t.Helper()
	r, err := mdl.Parse(bytes.NewReader(text))
	if err != nil {
		t.Fatal(err)
	}
	return r.Model
}

func rewritten(t *testing.T, text string) []byte {
	t.Helper()
	return modelText(parseText(t, []byte(text)))
}

// Each safe repair is made, and changes nothing else: geometry, pivots,
// animations and the walkmesh's faces are what they were.
func TestCheckFixSafeRepairs(t *testing.T) {
	anim := fixAnim("m", "wave", " length 1\n transtime 0.25\n animroot m\n",
		"node trimesh a\n parent m\n positionkey 2\n  0 0 0 0\n  1 0 0 1\n orientationkey 1\n  0 0 0 1 0.5\nendnode\n")
	moved := " position 1 2 3\n orientation 0 0 1 0.5\n"
	tree := func(entries string) string {
		return fixModel("m", "TILE", "node aabb wok\n parent m\n position 0 0 0\n"+walkmesh+entries+"endnode\n"+fixMesh("a", "m", drawn+moved+oneFace+face0), anim)
	}
	broken := func(m *mdl.Model) bool { return mdl.AABBTreeBroken(m.FindNode("wok")) }
	drawnFaceless := func(m *mdl.Model) bool { return m.FindNode("a").Mesh.Render == 1 }
	for _, tc := range []struct {
		name, text string
		broken     func(*mdl.Model) bool
	}{
		{"no walkmesh tree", tree(""), broken},
		{"walkmesh tree cut short", tree(" aabb -4 -4 0 4 4 0 -1\n  -4 -4 0 4 4 0 0\n"), broken},
		{"walkmesh tree names a missing face", tree(" aabb -4 -4 0 4 4 0 -1\n  -4 -4 0 4 4 0 0\n  -4 -4 0 4 4 0 7\n"), broken},
		{"mesh without faces", fixModel("m", "CHARACTER", fixMesh("a", "m", drawn+moved+oneFace), anim), drawnFaceless},
	} {
		t.Run(tc.name, func(t *testing.T) {
			_, _, written, res, _ := runCheckFix(t, "m", tc.text)
			before, after := parseText(t, []byte(tc.text)), parseText(t, written)
			if !tc.broken(before) || tc.broken(after) {
				t.Errorf("broken before %v, after %v; want true, false", tc.broken(before), tc.broken(after))
			}
			if countFixes(res) != 1 {
				t.Errorf("%d fixes, want 1: %+v", countFixes(res), res)
			}
			for _, m := range []*mdl.Model{before, after} {
				for _, n := range m.Nodes {
					if n.Aabb != nil {
						n.Aabb.Entries = nil
					}
					if n.Mesh != nil && len(n.Mesh.Faces) == 0 {
						n.Mesh.Render = 0
					}
				}
			}
			if !reflect.DeepEqual(modelText(before), modelText(after)) {
				t.Errorf("more than the repair changed:\n%s\n---\n%s", modelText(before), modelText(after))
			}
		})
	}
}

// A node before its parent is moved behind it, and nothing else changes: the
// compiled model is the same.
func TestCheckFixMovesNodesBehindTheirParent(t *testing.T) {
	text := fixModel("m", "CHARACTER", "node dummy a\n parent m\nendnode\nnode dummy b\n parent a\nendnode\n",
		fixAnim("m", "wave", " length 1\n transtime 0\n animroot m\n",
			"node dummy b\n parent a\n positionkey 1\n  0 0 0 1\nendnode\nnode dummy a\n parent m\nendnode\n"))
	code, _, written, res, _ := runCheckFix(t, "m", text)
	if countFixes(res) != 1 || res.LeftUndone != nil {
		t.Errorf("%d fixes, want 1: %+v", countFixes(res), res)
	}
	if code != exitErrors {
		t.Errorf("exit %d, want %d: an error was found", code, exitErrors)
	}
	before, after := parseText(t, []byte(text)), parseText(t, written)
	if f := mdl.AnimParentFaults(after.Animations[0].Nodes); len(f) != 0 {
		t.Errorf("faults left: %v", f)
	}
	var a, b bytes.Buffer
	if err := mdl.Compile(before, &a); err != nil {
		t.Fatal(err)
	}
	if err := mdl.Compile(after, &b); err != nil {
		t.Fatal(err)
	}
	if !bytes.Equal(a.Bytes(), b.Bytes()) {
		t.Error("the compiled model changed")
	}
}

// A sound tree is left as authored: the game keeps it too.
func TestCheckFixKeepsASoundWalkmeshTree(t *testing.T) {
	text := fixModel("m", "TILE", "node aabb wok\n parent m\n"+walkmesh+goodTree+"endnode\n", "")
	_, _, written, res, _ := runCheckFix(t, "m", text)
	if countFixes(res) != 0 || res.LeftUndone != nil || !bytes.Equal(written, rewritten(t, text)) {
		t.Errorf("sound walkmesh changed or reported: %+v", res)
	}
}

// changingCases has a model for every repair that check --fix must leave
// alone, by its repair flag or its check's name.
var changingCases = map[string]string{
	"--fix-pivots": fixModel("m", "TILE", "node aabb wok\n parent m\n position 0 0 -3\n verts 4\n  -4 -4 4\n  4 -4 4\n  4 4 4\n  -4 4 4\n"+
		" faces 2\n  0 1 2 1 0 0 0 1\n  0 2 3 1 0 0 0 1\n aabb -4 -4 4 4 4 4 -1\n  -4 -4 4 4 4 4 0\n  -4 -4 4 4 4 4 1\nendnode\n", ""),
	"--fix-aabb": fixModel("m", "TILE", "node aabb wok\n parent m\n"+walkmesh+
		" aabb -4 -4 0 4 4 0 -1\n  -4 -4 0 4 4 0 0\n  -1 -1 0 1 1 0 1\nendnode\n", ""),
	"--fix-tilefade":     fixModel("m", "TILE", fixMesh("a", "m", drawn+" verts 3\n  0 0 0\n  1 0 0\n  0 1 9\n tverts 3\n  0 0 0\n  1 0 0\n  0 1 0\n"+face0), ""),
	"--strip-degenerate": fixModel("m", "CHARACTER", fixMesh("a", "m", drawn+" shadow 0\n"+oneFace+" faces 2\n  0 1 2 1 0 1 2 0\n  0 0 1 1 0 0 1 0\n"), ""),
	"--fix-animations":   fixModel("m", "TILE", "", fixAnim("m", "day2night", " length 0\n transtime 0\n animroot m\n", "")),
	"--fix-tangents": fixModel("m", "CHARACTER", fixMesh("a", "m", drawn+" renderhint NormalAndSpecMapped\n"+oneFace+
		" normals 3\n  0 0 1\n  0 0 1\n  0 0 1\n tangents 3\n  1 0 0 1\n  0 0 0 1\n  1 0 0 1\n"+face0), ""),
	"--fix-robe-turns": fixModel("pmh0_robe200", "CHARACTER",
		"node dummy torso_g\n parent pmh0_robe200\nendnode\n"+fixMesh("cape", "torso_g", drawn+" orientation 0 0 1 1.5\n"+oneFace+face0), ""),
	"--reparent-children": fixModel("m", "CHARACTER", "node light l\n parent m\n position 0 0 5\n radius 5\nendnode\n"+fixMesh("a", "l", drawn+oneFace+face0), ""),
	"--wrap-root": "newmodel m\nsetsupermodel m NULL\nclassification CHARACTER\nbeginmodelgeom m\n" +
		fixMesh("m", "NULL", drawn+oneFace+face0) + "endmodelgeom m\ndonemodel m\n",
	"--split-multiedge": fixModel("m", "CHARACTER", fixMesh("a", "m", drawn+" shadow 1\n verts 5\n  0 0 0\n  1 0 0\n  0 1 0\n  0 -1 0\n  0 0 1\n"+
		" faces 3\n  0 1 2 1 0 0 0 0\n  1 0 3 1 0 0 0 0\n  0 1 4 1 0 0 0 0\n"), ""),

	"animation_root":           fixModel("m", "TILE", fixMesh("a", "m", drawn+oneFace+face0), fixAnim("m", "wave", " length 1\n transtime 0\n animroot a\n", "node trimesh a\n parent m\nendnode\n")),
	"animation_transtime":      fixModel("m", "CHARACTER", "", fixAnim("m", "wave", " length 1\n transtime -0.5\n animroot m\n", "")),
	"emitter_update_valid":     fixModel("m", "EFFECT", fixEmitter(" update Fountian\n"), ""),
	"emitter_render_valid":     fixModel("m", "EFFECT", fixEmitter(" render Billboard\n"), ""),
	"emitter_blend_valid":      fixModel("m", "EFFECT", fixEmitter(" blend Additive\n"), ""),
	"emitter_size_consistency": fixModel("m", "EFFECT", fixEmitter(" sizestart -1\n"), ""),
	"emitter_missing_texture":  fixModel("m", "EFFECT", "node emitter em\n parent m\n update Fountain\n render Normal\n blend Normal\nendnode\n", ""),
	"vertex_face_consistency":  fixModel("m", "CHARACTER", fixMesh("a", "m", drawn+oneFace+" faces 1\n  0 1 9 1 0 1 2 0\n"), ""),
	"tvert_consistency":        fixModel("m", "CHARACTER", fixMesh("a", "m", drawn+oneFace+" faces 1\n  0 1 2 1 0 1 9 0\n"), ""),
	"tvert_range":              fixModel("m", "CHARACTER", fixMesh("a", "m", drawn+" verts 3\n  0 0 1\n  1 0 1\n  0 1 1\n tverts 3\n  1e30 0 0\n  1 0 0\n  0 1 0\n"+face0), ""),
	"unnormalized_weights":     fixModel("m", "CHARACTER", "node dummy bone\n parent m\nendnode\nnode skin s\n parent m\n"+drawn+oneFace+face0+" weights 3\n  bone 0.5\n  bone 1\n  bone 1\nendnode\n", ""),
	"constraint_count":         fixModel("m", "CHARACTER", "node danglymesh d\n parent m\n"+drawn+oneFace+face0+" displacement 1\n period 1\n tightness 1\n constraints 2\n  255\n  255\nendnode\n", ""),
	"null_bitmaps":             fixModel("m", "CHARACTER", fixMesh("a", "m", oneFace+face0), ""),
	"vertex_color_count":       fixModel("m", "CHARACTER", fixMesh("a", "m", drawn+oneFace+" colors 2\n  1 0 0\n  0 1 0\n"+face0), ""),
	"duplicate_node_names":     fixModel("m", "CHARACTER", "node dummy a\n parent m\nendnode\nnode dummy a\n parent m\n position 0 0 1\nendnode\n", ""),
	"missing_parents":          fixModel("m", "CHARACTER", "node dummy a\n parent nowhere\n position 0 0 1\nendnode\n", ""),
	"animation_missing_parents": fixModel("m", "CHARACTER", "node dummy a\n parent m\nendnode\n",
		fixAnim("m", "wave", " length 1\n transtime 0\n animroot m\n", "node dummy a\n parent other\nendnode\n")),
	"base_dummy_parent_null": "newmodel m\nsetsupermodel m NULL\nclassification CHARACTER\nbeginmodelgeom m\nnode dummy a\n parent m\nendnode\n" +
		"node dummy m\n parent a\nendnode\nendmodelgeom m\ndonemodel m\n",
	"duplicate_animations": fixModel("m", "CHARACTER", "", fixAnim("m", "wave", " length 1\n transtime 0\n animroot m\n", "")+
		fixAnim("m", "Wave", " length 2\n transtime 0\n animroot m\n", "")),
	"node_name_length": fixModel("m", "CHARACTER", "node dummy a_name_longer_than_the_31_characters\n parent m\nendnode\n", ""),
}

// Every repair that changes the model is left alone and reported with a
// command that makes it.
func TestCheckFixLeavesChangingRepairs(t *testing.T) {
	for name, text := range changingCases {
		t.Run(strings.TrimLeft(name, "-"), func(t *testing.T) {
			stem := "m"
			if strings.Contains(text, "pmh0_robe200") {
				stem = "pmh0_robe200"
			}
			code, out, written, res, human := runCheckFix(t, stem, text)
			if !bytes.Equal(written, rewritten(t, text)) {
				t.Errorf("--fix changed the model:\n%s\n---\n%s", rewritten(t, text), written)
			}
			u := res.LeftUndone
			if u == nil {
				t.Fatalf("nothing reported as left undone: %+v", res)
			}
			args := strings.Fields(u.Command)
			names := args
			if i := slices.Index(args, "--include-checks"); i >= 0 {
				names = append(names, strings.Split(args[i+1], ",")...)
			}
			if !slices.Contains(names, name) || len(u.Repairs) != 1 {
				t.Errorf("reported %q (%q), want only %s", u.Command, u.Repairs, name)
			}
			line := 0
			for _, l := range strings.Split(human, "\n") {
				if strings.Contains(l, u.Command) {
					line++
				}
			}
			if line != 1 {
				t.Errorf("the command is in %d lines of the text output, want 1:\n%s", line, human)
			}
			// What was left undone does not change the exit code.
			want := exitOK
			if countCheckErrors(res.Checks) > 0 {
				want = exitErrors
			}
			if code != want {
				t.Errorf("exit %d, want %d", code, want)
			}

			// The reported command, as given, makes the repair.
			if args[0] != "cleanmodels" || args[1] != "repair" || args[len(args)-1] != out {
				t.Fatalf("command %q", u.Command)
			}
			captureStdio(t, func() { cmdRepair(args[2:]) })
			repaired, err := os.ReadFile(out)
			if err != nil || bytes.Equal(repaired, written) {
				t.Errorf("%q changed nothing (%v)", u.Command, err)
			}
			_, _, _, again, _ := runCheckFix(t, stem, string(repaired))
			if again.LeftUndone != nil && strings.Contains(again.LeftUndone.Command, name) {
				t.Errorf("still to do after %q: %q", u.Command, again.LeftUndone.Command)
			}
		})
	}
}

// Every fixable check and every changing repair has a case above, so a new
// one can't slip into --fix unsorted.
func TestCheckFixCoversEveryRepair(t *testing.T) {
	byFlag := map[string]string{"robe_torso_turn": "--fix-robe-turns", "tangent_validation": "--fix-tangents"}
	safe := 0
	for _, c := range checks.ListAll() {
		name := c.Name
		if f, ok := byFlag[name]; ok {
			name = f
		}
		_, changing := changingCases[name]
		if c.Safe {
			safe++
		}
		if c.Fixable && c.Safe == changing {
			t.Errorf("%s: safe %v, but has a changing case: %v", c.Name, c.Safe, changing)
		}
	}
	if safe != 2 {
		t.Errorf("%d safe checks; add the new one to TestCheckFixSafeRepairs", safe)
	}
	for _, r := range changingRepairs {
		if _, ok := changingCases[r.flag]; !ok {
			t.Errorf("%s has no case", r.flag)
		}
	}
}

// --exclude-checks and --include-checks also decide what is reported.
func TestCheckFixUndoneFollowsTheCheckFilters(t *testing.T) {
	text := changingCases["duplicate_node_names"]
	for _, arg := range []string{"--exclude-checks=duplicate_node_names", "--include-checks=null_bitmaps"} {
		if _, _, _, res, _ := runCheckFix(t, "m", text, arg); res.LeftUndone != nil {
			t.Errorf("%s: %+v", arg, res.LeftUndone)
		}
	}
}

// A batch says it once, for all its models, and in JSON-lines per model.
func TestCheckFixBatchLeftUndone(t *testing.T) {
	dir := t.TempDir()
	in, out := filepath.Join(dir, "in"), filepath.Join(dir, "out")
	if err := os.Mkdir(in, 0o755); err != nil {
		t.Fatal(err)
	}
	for file, c := range map[string]string{"a.mdl": "--strip-degenerate", "b.mdl": "duplicate_node_names", "c.mdl": "duplicate_node_names"} {
		if err := os.WriteFile(filepath.Join(in, file), []byte(changingCases[c]), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	stdout, _ := captureStdio(t, func() { cmdCheck([]string{"--fix", "--color", "never", in, out}) })
	want := "cleanmodels repair --strip-degenerate --check --include-checks duplicate_node_names " + quoteArg(out) + " " + quoteArg(out)
	if strings.Count(stdout, "[LEFT]") != 1 || !strings.Contains(stdout, "3 models") || !strings.Contains(stdout, want) {
		t.Errorf("want one line with %q:\n%s", want, stdout)
	}
	stdout, _ = captureStdio(t, func() { cmdCheck([]string{"--fix", "--json-lines", "--overwrite", in, out}) })
	if strings.Count(stdout, `"left_undone"`) != 3 {
		t.Errorf("json-lines:\n%s", stdout)
	}
	stdout, _ = captureStdio(t, func() { cmdCheck([]string{"--json-lines", in}) })
	if strings.Contains(stdout, "left_undone") {
		t.Errorf("plain check reports left_undone:\n%s", stdout)
	}
}
