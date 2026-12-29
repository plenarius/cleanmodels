package checks

import (
	"strings"
	"testing"

	"github.com/plenarius/cleanmodels/pkg/mdl"
)

// treeOf writes "name parent" pairs as dummy nodes; "name" alone has no
// parent line.
func treeOf(nodes ...string) string {
	var b strings.Builder
	for _, n := range nodes {
		name, parent, ok := strings.Cut(n, " ")
		b.WriteString("node dummy " + name + "\n")
		if ok {
			b.WriteString(" parent " + parent + "\n")
		}
		b.WriteString("endnode\n")
	}
	return b.String()
}

func treeModel(t *testing.T, geom, anim []string) *mdl.Model {
	t.Helper()
	return parseASCII(t, "newmodel m\nsetsupermodel m NULL\nclassification CHARACTER\nbeginmodelgeom m\n"+treeOf(geom...)+
		"endmodelgeom m\nnewanim wave m\n length 1\n transtime 0\n animroot m\n"+treeOf(anim...)+"doneanim wave m\ndonemodel m\n")
}

func animTree(m *mdl.Model) string {
	var out []string
	for _, n := range m.Animations[0].Nodes {
		out = append(out, strings.TrimSpace(n.Name+" "+n.Parent))
	}
	return strings.Join(out, ", ")
}

func geomTree(m *mdl.Model) string {
	var out []string
	for _, n := range m.Nodes {
		out = append(out, strings.TrimSpace(n.Name+" "+n.Parent))
	}
	return strings.Join(out, ", ")
}

// found lists the nodes a check reports, "+" after those it fixed.
func found(res []mdl.CheckResult) string {
	var out []string
	for _, r := range res {
		s := r.Node
		if r.Fixed {
			s += "+"
		}
		if r.Severity != mdl.SevError {
			s += "!"
		}
		out = append(out, s)
	}
	return strings.Join(out, " ")
}

var geomABC = []string{"m NULL", "a m", "b a", "c b"}

func TestAnimationMissingParents(t *testing.T) {
	for _, tc := range []struct {
		name       string
		geom, anim []string
		want, tree string // tree "" = unchanged
	}{
		{"sound", geomABC, []string{"m NULL", "a m", "b a"}, "", ""},
		{"any letter case", geomABC, []string{"M null", "A m", "b a"}, "", ""},
		{"no parent line is no lookup", geomABC, []string{"m NULL", "a"}, "", ""},
		{"parent only in the geometry", geomABC, []string{"m NULL", "b a"}, "b", ""},
		{"parent is another skeleton's root", geomABC, []string{"m NULL", "a other", "b a"}, "a+", "m NULL, a m, b a"},
		{"animation root of another name", geomABC, []string{"skel NULL", "a m", "b a"}, "a+", "skel NULL, a skel, b a"},
		{"wrong name, parent there", geomABC, []string{"m NULL", "a m", "b typo", "c b"}, "b+", "m NULL, a m, b a, c b"},
		{"geometry's letter case", []string{"m NULL", "Arm m", "b arm"}, []string{"m NULL", "ARM m", "B typo"}, "B+", "m NULL, ARM m, B Arm"},
		{"right parent comes later", geomABC, []string{"m NULL", "b typo", "a m"}, "b+", "m NULL, a m, b a"},
		{"node not in the geometry", geomABC, []string{"m NULL", "x typo"}, "x", ""},
		{"own name as parent", geomABC, []string{"m NULL", "a a"}, "a+", "m NULL, a m"},
		{"two in the geometry", []string{"m NULL", "a m", "b m", "h a", "h b"}, []string{"m NULL", "a m", "b m", "h typo"}, "h", ""},
		{"two in the animation", geomABC, []string{"m NULL", "a m", "b a", "b typo"}, "b", ""},
		{"parent twice in the animation", geomABC, []string{"m NULL", "a m", "a m", "b typo"}, "b", ""},
		{"two roots", geomABC, []string{"m NULL", "a NULL", "b typo"}, "b", ""},
		{"no root", geomABC, []string{"a other", "b a"}, "a", ""},
		{"parent hangs under the node", geomABC, []string{"m NULL", "b typo", "a b"}, "b", ""},
		{"one certain, one not", geomABC, []string{"m NULL", "a typo", "x typo"}, "a+ x", "m NULL, a m, x typo"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			m := treeModel(t, tc.geom, tc.anim)
			if got, want := found(checkAnimationMissingParents(m, "m.mdl", false)), strings.ReplaceAll(tc.want, "+", ""); got != want {
				t.Errorf("check reports %q, want %q", got, want)
			}
			if got := animTree(m); got != strings.Join(tc.anim, ", ") {
				t.Errorf("check without fix changed the animation: %s", got)
			}
			if got := found(checkAnimationMissingParents(m, "m.mdl", true)); got != tc.want {
				t.Errorf("fix reports %q, want %q", got, tc.want)
			}
			want := tc.tree
			if want == "" {
				want = strings.Join(tc.anim, ", ")
			}
			if got := animTree(m); got != want {
				t.Errorf("fixed to %q, want %q", got, want)
			}
			if again := found(checkAnimationMissingParents(m, "m.mdl", true)); strings.Contains(again, "+") {
				t.Errorf("fixed again: %s", again)
			}
		})
	}
}

// The same lookup reads both trees.
func TestParentOrder(t *testing.T) {
	for _, tc := range []struct {
		name       string
		nodes      []string
		want, tree string
	}{
		{"sound", geomABC, "", ""},
		{"before its parent", []string{"m NULL", "b a", "a m"}, "b+", "m NULL, a m, b a"},
		{"before the root", []string{"a m", "m NULL"}, "a+", "m NULL, a m"},
		{"its children go with it", []string{"m NULL", "b a", "c b", "d m", "a m", "e a"}, "b+", "m NULL, d m, a m, b a, c b, e a"},
		{"cycle", []string{"m NULL", "a b", "b a"}, "a", ""},
		{"name used twice", []string{"m NULL", "b a", "a m", "a m"}, "b", ""},
		{"parent has no parent line", []string{"m NULL", "a", "b a"}, "b", ""},
		{"parent under an earlier root", []string{"m NULL", "a m", "r NULL", "b a"}, "b", ""},
		{"parent nowhere is another check's", []string{"m NULL", "a typo", "b a"}, "", ""},
	} {
		for _, where := range []string{"geometry", "animation"} {
			t.Run(tc.name+" in the "+where, func(t *testing.T) {
				geom, anim, tree := tc.nodes, geomABC, geomTree
				if where == "animation" {
					geom, anim, tree = geomABC, tc.nodes, animTree
				}
				m := treeModel(t, geom, anim)
				if got, want := found(checkParentOrder(m, "m.mdl", false)), strings.ReplaceAll(tc.want, "+", ""); got != want {
					t.Errorf("check reports %q, want %q", got, want)
				}
				if got := found(checkParentOrder(m, "m.mdl", true)); got != tc.want {
					t.Errorf("fix reports %q, want %q", got, tc.want)
				}
				want := tc.tree
				if want == "" {
					want = strings.Join(tc.nodes, ", ")
				}
				if got := tree(m); got != want {
					t.Errorf("fixed to %q, want %q", got, want)
				}
			})
		}
	}
}

// A binary model stores its tree and names no parents.
func TestParentChecksSkipBinaryModels(t *testing.T) {
	m := treeModel(t, []string{"m NULL", "b a", "a m"}, []string{"m NULL", "a typo"})
	m.FileType = "binary"
	if got := found(append(checkParentOrder(m, "m.mdl", true), checkAnimationMissingParents(m, "m.mdl", true)...)); got != "" {
		t.Errorf("reported %q", got)
	}
}

// The root is the node with parent NULL, whatever it is called. The repair
// used to name the model instead, which left the parent missing.
func TestMissingParentsAttachesToTheRoot(t *testing.T) {
	for _, tc := range []struct {
		name       string
		geom       []string
		want, tree string
	}{
		{"root named after the model", []string{"m NULL", "a typo"}, "a+", "m NULL, a m"},
		{"root of another name", []string{"base NULL", "a typo", "b a"}, "a+", "base NULL, a base, b a"},
		{"the last root is the one", []string{"m NULL", "base NULL", "a typo"}, "a+", "m NULL, base NULL, a base"},
		{"no root yet: base_dummy_parent_null makes one", []string{"m typo", "a m"}, "m+", "m m, a m"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			m := treeModel(t, tc.geom, geomABC)
			if got := found(checkMissingParents(m, "m.mdl", true)); got != tc.want {
				t.Errorf("fix reports %q, want %q", got, tc.want)
			}
			if got := geomTree(m); got != tc.tree {
				t.Errorf("fixed to %q, want %q", got, tc.tree)
			}
			if again := found(checkMissingParents(m, "m.mdl", false)); again != "" {
				t.Errorf("still missing after the fix: %s", again)
			}
		})
	}
}
