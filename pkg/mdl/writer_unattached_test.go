package mdl

import (
	"bytes"
	"strings"
	"testing"
)

// Nodes the game would leave out (no such parent, an earlier root, a cycle)
// are still written, in the order they were declared.
func TestWriteKeepsNodesOutsideTheTree(t *testing.T) {
	node := func(name, parent string) string {
		return "node dummy " + name + "\n parent " + parent + "\nendnode\n"
	}
	for name, nodes := range map[string]string{
		"missing parent": node("m", "NULL") + node("a", "nowhere") + node("b", "a") + node("c", "m"),
		"earlier root":   node("old", "NULL") + node("a", "old") + node("m", "NULL") + node("c", "m"),
		"cycle":          node("m", "NULL") + node("a", "b") + node("b", "a"),
		"no root":        node("m", "a") + node("a", "nowhere") + node("b", "nowhere"),
	} {
		src := "newmodel m\nsetsupermodel m NULL\nbeginmodelgeom m\n" + nodes + "endmodelgeom m\ndonemodel m\n"
		m := mustParseASCII(t, src)
		var b bytes.Buffer
		if err := Write(m, &b); err != nil {
			t.Fatal(err)
		}
		var got strings.Builder
		for _, n := range mustParseASCII(t, b.String()).Nodes {
			got.WriteString(node(n.Name, n.Parent))
		}
		if got.String() != nodes {
			t.Errorf("%s: wrote\n%s\nwant\n%s", name, got.String(), nodes)
		}
	}
}
