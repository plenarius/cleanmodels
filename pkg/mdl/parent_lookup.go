package mdl

import "strings"

// ParentFault says why the game finds no parent for a node. It looks a parent
// up when it reads the `parent` line, among the nodes already in the tree and
// in any letter case, and uses the result without a check: a node with a fault
// crashes the game while it reads the ASCII, in the geometry and in an
// animation alike (nwn-mdl-spec E72, MDL-NODE-002, MDL-NODE-003).
type ParentFault int

const (
	// ParentMissing: no other node has the parent's name.
	ParentMissing ParentFault = iota + 1
	// ParentLater: the node of that name comes after this one.
	ParentLater
	// ParentUnattached: the node of that name was read, but is not in the
	// tree: it has no parent line, or a later root replaced its tree.
	ParentUnattached
)

// GeomParentFaults returns the geometry nodes whose parent the game does not
// find. A node under one of them is not listed: it goes with its parent.
func GeomParentFaults(nodes []*Node) map[*Node]ParentFault {
	return parentFaults(presentNodes(nodes), geomNames)
}

// AnimParentFaults is GeomParentFaults for one animation's nodes, which the
// game looks up among themselves only. The keys point into nodes.
func AnimParentFaults(nodes []AnimNode) map[*AnimNode]ParentFault {
	return parentFaults(animPointers(nodes), animNames)
}

// OrderGeomParentsFirst moves nodes read before their parent to just after it,
// so the game finds it. Every node keeps its parent and its place among its
// siblings. It changes nothing and returns false when that can't be done for
// all of them: a name used twice, or a cycle.
func OrderGeomParentsFirst(model *Model) bool {
	nodes := presentNodes(model.Nodes)
	order := parentsFirst(nodes, geomNames)
	if order == nil || anyLater(GeomParentFaults(order)) {
		return false
	}
	before, _ := resolveGeomTree(nodes)
	after, _ := resolveGeomTree(order)
	for _, n := range nodes {
		if before[n] != after[n] {
			return false
		}
	}
	model.Nodes = order
	return true
}

// OrderAnimParentsFirst is OrderGeomParentsFirst for one animation.
func OrderAnimParentsFirst(anim *Animation) bool {
	nodes := animPointers(anim.Nodes)
	order := parentsFirst(nodes, animNames)
	if order == nil {
		return false
	}
	sorted := make([]AnimNode, len(order))
	from := make(map[*AnimNode]*AnimNode, len(order)) // the copy -> the node it copies
	for i, n := range order {
		sorted[i] = *n
		from[&sorted[i]] = n
	}
	if anyLater(AnimParentFaults(sorted)) {
		return false
	}
	before, _ := resolveAnimTree(anim.Nodes)
	after, _ := resolveAnimTree(sorted)
	for i := range sorted {
		if before[from[&sorted[i]]] != from[after[&sorted[i]]] {
			return false
		}
	}
	anim.Nodes = sorted
	return true
}

// AttachAnimNodes gives a node whose parent is not in the animation
// (ParentMissing) the parent the model's own geometry gives it, where that is
// certain: the node's name is used once in the geometry and once in the
// animation, and its geometry parent is once in the animation too. A child of
// the geometry's root goes under the animation's root, whatever that is
// called, since the game matches the two roots (MDL-NODE-040). A node whose
// new parent comes later is moved behind it. It returns the old parent of each
// node it attached, by the node's name; the other nodes are left as they are.
func AttachAnimNodes(model *Model, anim *Animation) map[string]string {
	faults := AnimParentFaults(anim.Nodes)
	geomParent, _ := resolveGeomTree(model.Nodes)
	parent := make(map[int]string)
	for i := range anim.Nodes {
		if faults[&anim.Nodes[i]] == ParentMissing {
			if p, ok := certainAnimParent(model, geomParent, anim.Nodes, anim.Nodes[i].Name); ok {
				parent[i] = p
			}
		}
	}
	for len(parent) > 0 {
		trial := Animation{Nodes: append([]AnimNode(nil), anim.Nodes...)}
		for i, p := range parent {
			trial.Nodes[i].Parent = p
		}
		// The game must now find each of them, up to the root. One it does
		// not find (its new parent hangs under it, or in no tree) is dropped,
		// and the rest tried again.
		OrderAnimParentsFirst(&trial)
		inTree := animNodesInTree(trial.Nodes)
		tried := len(parent)
		for i := range parent {
			if !inTree[foldKey(anim.Nodes[i].Name)] {
				delete(parent, i)
			}
		}
		if len(parent) < tried {
			continue
		}
		old := make(map[string]string, len(parent))
		for i := range parent {
			old[anim.Nodes[i].Name] = anim.Nodes[i].Parent
		}
		anim.Nodes = trial.Nodes
		return old
	}
	return nil
}

// certainAnimParent is the parent the geometry gives the animation node name.
func certainAnimParent(model *Model, geomParent map[*Node]*Node, anim []AnimNode, name string) (string, bool) {
	var node *Node
	for _, n := range model.Nodes {
		if n != nil && strings.EqualFold(n.Name, name) {
			if node != nil {
				return "", false
			}
			node = n
		}
	}
	parent := geomParent[node]
	if parent == nil {
		return "", false
	}
	var root *AnimNode
	named, own := 0, 0
	for i := range anim {
		switch n := &anim[i]; {
		case strings.EqualFold(n.Name, name):
			own++
		case strings.EqualFold(n.Parent, "NULL"):
			if root != nil {
				return "", false
			}
			root = n
			if strings.EqualFold(n.Name, parent.Name) {
				named++
			}
		case strings.EqualFold(n.Name, parent.Name):
			named++
		}
	}
	if own != 1 || root == nil {
		return "", false
	}
	if parent == model.RootNode() {
		// Another node with the geometry root's name would make it a guess.
		if named == 0 || named == 1 && strings.EqualFold(root.Name, parent.Name) {
			return root.Name, true
		}
		return "", false
	}
	return parent.Name, named == 1
}

// animNodesInTree is the names of the nodes the game has in the tree once it
// has read nodes.
func animNodesInTree(nodes []AnimNode) map[string]bool {
	in := make(map[string]bool, len(nodes))
	t := newTreeLookup(animNames.name, len(nodes))
	for i := range nodes {
		n := &nodes[i]
		if n.Parent == "" {
			continue
		}
		if isRootParent(n.Parent) {
			t.setRoot(n)
		} else if p, ok := t.find(n.Parent); ok {
			t.add(p, n)
		} else {
			continue
		}
		in[foldKey(n.Name)] = true
	}
	return in
}

// lookupNames reads the two names the lookup needs from a node of either tree.
type lookupNames[T comparable] struct {
	name, parent func(T) string
}

var (
	geomNames = lookupNames[*Node]{func(n *Node) string { return n.Name }, func(n *Node) string { return n.Parent }}
	animNames = lookupNames[*AnimNode]{func(n *AnimNode) string { return n.Name }, func(n *AnimNode) string { return n.Parent }}
)

func presentNodes(nodes []*Node) []*Node {
	out := make([]*Node, 0, len(nodes))
	for _, n := range nodes {
		if n != nil {
			out = append(out, n)
		}
	}
	return out
}

func animPointers(nodes []AnimNode) []*AnimNode {
	out := make([]*AnimNode, len(nodes))
	for i := range nodes {
		out[i] = &nodes[i]
	}
	return out
}

func parentFaults[T comparable](nodes []T, names lookupNames[T]) map[T]ParentFault {
	faults := map[T]ParentFault{}
	t := newTreeLookup(names.name, len(nodes))
	read := map[string]bool{}   // the names of the nodes read so far
	faulty := map[string]bool{} // those of them with a fault, or under one
	var later map[string]int    // name -> its last place in nodes; built on the first fault
	for i, n := range nodes {
		key, parent := foldKey(names.name(n)), names.parent(n)
		pkey := foldKey(parent)
		switch p, ok := t.find(parent); {
		case parent == "":
			// In no tree, but nothing is looked up.
		case isRootParent(parent):
			t.setRoot(n)
		case ok:
			t.add(p, n)
		case faulty[pkey]:
			faulty[key] = true
		default:
			if later == nil {
				later = make(map[string]int, len(nodes))
				for j, m := range nodes {
					later[foldKey(names.name(m))] = j
				}
			}
			switch {
			case read[pkey]:
				faults[n] = ParentUnattached
			case later[pkey] > i:
				faults[n] = ParentLater
			default:
				faults[n] = ParentMissing
			}
			faulty[key] = true
		}
		read[key] = true
	}
	return faults
}

func anyLater[T comparable](faults map[T]ParentFault) bool {
	for _, f := range faults {
		if f == ParentLater {
			return true
		}
	}
	return false
}

// parentsFirst returns nodes with each one that comes before the only node of
// its parent's name moved to just after it, or nil when a cycle leaves some
// out.
func parentsFirst[T comparable](nodes []T, names lookupNames[T]) []T {
	count := map[string]int{}
	for _, n := range nodes {
		count[foldKey(names.name(n))]++
	}
	placed := map[string]bool{}
	waiting := map[string][]T{} // parent's name -> nodes read before it
	out := make([]T, 0, len(nodes))
	var place func(n T)
	place = func(n T) {
		out = append(out, n)
		key := foldKey(names.name(n))
		placed[key] = true
		held := waiting[key]
		delete(waiting, key)
		for _, h := range held {
			place(h)
		}
	}
	for _, n := range nodes {
		p := foldKey(names.parent(n))
		if isRootParent(names.parent(n)) || count[p] != 1 || placed[p] {
			place(n)
		} else {
			waiting[p] = append(waiting[p], n)
		}
	}
	if len(out) != len(nodes) {
		return nil
	}
	return out
}
