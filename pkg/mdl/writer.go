// ASCII MDL writer.
//
// Produces NWN ASCII .mdl files from Model structs. Parameter ordering follows
// output_models.pl to ensure output is compilable by NWN:EE's compilemodel.
//
// Key rules:
//   - Node tree is written depth-first, matching the game's expected ordering
//   - Parameter ordering within nodes must match what the compiler expects
//   - Floating point values use %g format (matching Prolog's format/2)
//   - Colors from binary are stored as 0-1 floats; output as 0-1
//   - CamelCase preserved for emitter string enums per output_models.pl camel/2
//
// Ref: output_models.pl (full file)
package mdl

import (
	"fmt"
	"io"
	"strconv"
	"strings"
)

// WriteFile writes a model to an ASCII MDL file on disk.
func WriteFile(model *Model, path string) error {
	return atomicWriteFile(path, func(w io.Writer) error { return Write(model, w) })
}

// Write writes a model to an ASCII MDL writer.
func Write(model *Model, w io.Writer) error {
	wr := &writer{w: w, useTexture0: model.UseTexture0}

	wr.printf("# Rewritten by cleanmodels\n")
	if model.FileDependancy != "" {
		wr.printf("filedependancy %s\n", model.FileDependancy)
	}
	wr.line("#MAXMODEL ASCII")

	wr.printf("newmodel %s\n", model.Name)
	wr.writeModelHeader(model)

	wr.line("#MAXGEOM ASCII")
	wr.printf("beginmodelgeom %s\n", model.Name)
	wr.writeNodeTree(model)
	wr.printf("endmodelgeom %s\n", model.Name)

	for i := range model.Animations {
		wr.line("")
		wr.writeAnimation(model, &model.Animations[i])
	}

	wr.printf("donemodel %s\n", model.Name)

	return wr.err
}

// WalkmeshNode returns the first aabb node of a model, the walkmesh a tile's
// .wok holds, or nil.
func (m *Model) WalkmeshNode() *Node {
	for _, n := range m.Nodes {
		if n != nil && n.Aabb != nil {
			return n
		}
	}
	return nil
}

// WriteWalkmesh writes the ASCII walkmesh (.wok) of a model: its aabb node
// between beginwalkmeshgeom and endwalkmeshgeom. It writes nothing and returns
// false for a model with no aabb node.
// Ref: output_models.pl output_file/1 (the .wok clause)
func WriteWalkmesh(model *Model, w io.Writer) (bool, error) {
	n := model.WalkmeshNode()
	if n == nil {
		return false, nil
	}
	// The server centres a tile walkmesh (+5, +5) only when it has a
	// position line, so the walkmesh keeps one even at zero.
	wr := &writer{w: w, useTexture0: model.UseTexture0, alwaysPosition: true}
	wr.printf("# Rewritten by cleanmodels\n")
	wr.line("#MAXWALKMESH  ASCII")
	wr.printf("beginwalkmeshgeom %s\n", model.Name)
	wr.writeNode(n)
	wr.printf("endwalkmeshgeom %s\n", model.Name)
	return true, wr.err
}

type writer struct {
	w           io.Writer
	err         error
	useTexture0 bool
	// alwaysPosition writes a zero position too (walkmeshes).
	alwaysPosition bool
	// scratch is a reusable buffer for hot-path line building. Hot loops
	// (vert/normal/face/key lists) format directly into scratch and emit
	// each line with a single Write, avoiding fmt.Sprintf allocations.
	scratch []byte
}

func (w *writer) printf(format string, args ...interface{}) {
	if w.err != nil {
		return
	}
	_, w.err = fmt.Fprintf(w.w, format, args...)
}

func (w *writer) line(s string) {
	w.printf("%s\n", s)
}

func (w *writer) indent(level int, format string, args ...interface{}) {
	if w.err != nil {
		return
	}
	prefix := strings.Repeat("  ", level)
	w.printf("%s", prefix)
	w.printf(format, args...)
	w.printf("\n")
}

// emit writes w.scratch and resets its length. Caller is expected to
// have built a complete line (including trailing newline) in scratch.
func (w *writer) emit() {
	if w.err != nil {
		w.scratch = w.scratch[:0]
		return
	}
	if len(w.scratch) > 0 {
		_, w.err = w.w.Write(w.scratch)
	}
	w.scratch = w.scratch[:0]
}

// writeVec3Line emits "<indent>X Y Z\n" with no allocation per call.
func (w *writer) writeVec3Line(level int, v Vec3) {
	w.scratch = appendIndent(w.scratch[:0], level)
	w.scratch = appendVec3(w.scratch, v)
	w.scratch = append(w.scratch, '\n')
	w.emit()
}

// writeVec4Line emits "<indent>X Y Z W\n".
func (w *writer) writeVec4Line(level int, v Vec4) {
	w.scratch = appendIndent(w.scratch[:0], level)
	w.scratch = appendFloat(w.scratch, v.X)
	w.scratch = append(w.scratch, ' ')
	w.scratch = appendFloat(w.scratch, v.Y)
	w.scratch = append(w.scratch, ' ')
	w.scratch = appendFloat(w.scratch, v.Z)
	w.scratch = append(w.scratch, ' ')
	w.scratch = appendFloat(w.scratch, v.W)
	w.scratch = append(w.scratch, '\n')
	w.emit()
}

// writeFaceLine emits "<indent>v0 v1 v2 sg uv0 uv1 uv2 mat\n".
func (w *writer) writeFaceLine(level int, f Face) {
	b := appendIndent(w.scratch[:0], level)
	b = strconv.AppendInt(b, int64(f.Verts[0]), 10)
	b = append(b, ' ')
	b = strconv.AppendInt(b, int64(f.Verts[1]), 10)
	b = append(b, ' ')
	b = strconv.AppendInt(b, int64(f.Verts[2]), 10)
	b = append(b, ' ')
	// Signed, as the game's sscanf("%d") reads it back (nwn-mdl-spec
	// MDL-ASCII-041, MDL-ASCII-052): group 32 is the sign bit. Written as an
	// unsigned 64-bit number, a negative group (-2147483647) became
	// 18446744071562067969, which no reader gives back: glibc reads -1.
	b = strconv.AppendInt(b, int64(f.SmoothGroup), 10)
	b = append(b, ' ')
	b = strconv.AppendInt(b, int64(f.UVs[0]), 10)
	b = append(b, ' ')
	b = strconv.AppendInt(b, int64(f.UVs[1]), 10)
	b = append(b, ' ')
	b = strconv.AppendInt(b, int64(f.UVs[2]), 10)
	b = append(b, ' ')
	b = strconv.AppendInt(b, int64(f.Material), 10)
	b = append(b, '\n')
	w.scratch = b
	w.emit()
}

// writeInt3Line emits "<indent>a b c\n".
func (w *writer) writeInt3Line(level int, v [3]int32) {
	b := appendIndent(w.scratch[:0], level)
	b = strconv.AppendInt(b, int64(v[0]), 10)
	b = append(b, ' ')
	b = strconv.AppendInt(b, int64(v[1]), 10)
	b = append(b, ' ')
	b = strconv.AppendInt(b, int64(v[2]), 10)
	b = append(b, '\n')
	w.scratch = b
	w.emit()
}

// writeFloatVec3Line emits "<indent>T X Y Z\n" — used for position keys.
func (w *writer) writeFloatVec3Line(level int, t float32, v Vec3) {
	b := appendIndent(w.scratch[:0], level)
	b = appendFloat(b, t)
	b = append(b, ' ')
	b = appendVec3(b, v)
	b = append(b, '\n')
	w.scratch = b
	w.emit()
}

// writeFloatVec4Line emits "<indent>T X Y Z W\n" — used for orientation keys.
func (w *writer) writeFloatVec4Line(level int, t float32, v Vec4) {
	b := appendIndent(w.scratch[:0], level)
	b = appendFloat(b, t)
	b = append(b, ' ')
	b = appendFloat(b, v.X)
	b = append(b, ' ')
	b = appendFloat(b, v.Y)
	b = append(b, ' ')
	b = appendFloat(b, v.Z)
	b = append(b, ' ')
	b = appendFloat(b, v.W)
	b = append(b, '\n')
	w.scratch = b
	w.emit()
}

// writeFloatFloatLine emits "<indent>T V\n" — used for float key lists.
func (w *writer) writeFloatFloatLine(level int, t, v float32) {
	b := appendIndent(w.scratch[:0], level)
	b = appendFloat(b, t)
	b = append(b, ' ')
	b = appendFloat(b, v)
	b = append(b, '\n')
	w.scratch = b
	w.emit()
}

// writeAabbEntryLine emits "<indent>minX minY minZ maxX maxY maxZ leaf\n".
// Used for AABB walkmesh entries — typically thousands per tile.
func (w *writer) writeAabbEntryLine(level int, lead string, e AabbEntry) {
	b := appendIndent(w.scratch[:0], level)
	b = append(b, lead...)
	b = appendVec3(b, e.BoundMin)
	b = append(b, ' ')
	b = appendVec3(b, e.BoundMax)
	b = append(b, ' ')
	b = strconv.AppendInt(b, int64(e.LeafFace), 10)
	b = append(b, '\n')
	w.scratch = b
	w.emit()
}

func (w *writer) writeModelHeader(m *Model) {
	if m.Classification != "" {
		w.indent(4, "classification %s", m.Classification)
	}
	w.indent(4, "setsupermodel %s %s", m.Name, m.SuperModel)
	if m.IgnoreFog != 0 {
		w.indent(4, "ignorefog %d", m.IgnoreFog)
	}
	w.indent(4, "setanimationscale %s", fmtFloat(m.AnimationScale))
}

const maxNodeDepth = 10000

func (w *writer) writeNodeTree(m *Model) {
	root := m.RootNode()
	if root == nil && len(m.Nodes) > 0 {
		root = m.Nodes[0]
	}
	if root == nil {
		return
	}
	if declaredInNumberOrder(m.Nodes, root) {
		for _, n := range m.Nodes {
			w.writeNode(n)
		}
		return
	}
	// Parent → children (case-folded parent key) for O(1) child lookup per
	// node. Where a name is used twice, each node's children are those the
	// compiler gives it: a parent is the first node of its name in the tree
	// built so far (resolveGeomTree, nwn-mdl-spec MDL-NODE-002). Written depth
	// first, a child can come after another node of its parent's name that
	// the lookup reaches first; then the nodes are written as declared, the
	// order the lookup gave them their parents in.
	var kids func(n *Node) []*Node
	if hasDuplicateNames(m.Nodes) {
		parentOf, byNode := resolveGeomTree(m.Nodes)
		if !depthFirstKeepsParents(root, byNode, parentOf) {
			for _, n := range m.Nodes {
				w.writeNode(n)
			}
			return
		}
		kids = func(n *Node) []*Node { return byNode[n] }
	} else {
		children := make(map[string][]*Node)
		for _, n := range m.Nodes {
			if n == nil {
				continue
			}
			key := strings.ToLower(n.Parent)
			children[key] = append(children[key], n)
		}
		kids = func(n *Node) []*Node { return children[strings.ToLower(n.Name)] }
	}
	order := treeOrder(root, kids)
	// Nodes in no tree (a parent no node is named, a cycle) or under an
	// earlier root are not in that walk. The game drops them, but the author
	// may not have meant that: nothing is lost here, and the model is written
	// as declared, so the same root stays the last.
	declared := 0
	for _, n := range m.Nodes {
		if n != nil {
			declared++
		}
	}
	if len(order) < declared {
		order = m.Nodes
	}
	for _, n := range order {
		if n != nil {
			w.writeNode(n)
		}
	}
}

// depthFirstKeepsParents reports whether the tree under root, written depth
// first, gives every node back its parent in parentOf when it is read the
// game's way (resolveGeomTree).
func depthFirstKeepsParents(root *Node, children map[*Node][]*Node, parentOf map[*Node]*Node) bool {
	order := depthFirst(root, children)
	got, _ := resolveGeomTree(order)
	for _, n := range order {
		if got[n] != parentOf[n] {
			return false
		}
	}
	return true
}

// hasDuplicateNames reports whether two nodes share a name (case-folded).
func hasDuplicateNames(nodes []*Node) bool {
	seen := make(map[string]bool, len(nodes))
	for _, n := range nodes {
		if n == nil {
			continue
		}
		key := strings.ToLower(n.Name)
		if seen[key] {
			return true
		}
		seen[key] = true
	}
	return false
}

// declaredInNumberOrder reports whether nodes, as listed, are a declaration
// order the writer keeps instead of walking the tree: the part numbers are
// 0..n-1 in list order, the root comes first, and every other node's parent
// is listed before it. The decompiler lists a model in that order when it is
// how the original was declared (binary_order.go), having checked that the
// game's parent lookup gives back the stored tree from it (MDL-NODE-002);
// the game's compiler numbers nodes in declaration order, so writing them
// depth first would renumber them. A list in tree order writes the same
// either way.
func declaredInNumberOrder(nodes []*Node, root *Node) bool {
	if len(nodes) < 2 || nodes[0] != root {
		return false
	}
	seen := make(map[string]bool, len(nodes))
	for i, n := range nodes {
		if n == nil || n.PartNumber != int32(i) {
			return false
		}
		if i > 0 && !seen[strings.ToLower(n.Parent)] {
			return false
		}
		seen[strings.ToLower(n.Name)] = true
	}
	return true
}

// treeOrder lists the nodes under root depth first, each once, children in
// the order kids gives them.
func treeOrder(root *Node, kids func(*Node) []*Node) []*Node {
	var out []*Node
	visited := make(map[*Node]bool)
	var walk func(n *Node, depth int)
	walk = func(n *Node, depth int) {
		if visited[n] || depth > maxNodeDepth {
			return
		}
		visited[n] = true
		out = append(out, n)
		for _, child := range kids(n) {
			if child != n && strings.EqualFold(child.Parent, n.Name) {
				walk(child, depth+1)
			}
		}
	}
	walk(root, 0)
	return out
}

// writeNode writes a single node's data in the parameter ordering expected
// by the NWN:EE compiler.
// Ref: output_models.pl output_node/4
func (w *writer) writeNode(n *Node) {
	w.indent(2, "node %s %s", n.NodeType(), n.Name)

	if n.Parent != "" {
		w.indent(4, "parent %s", n.Parent)
	} else {
		w.indent(4, "parent NULL")
	}

	if n.PartNumber != 0 {
		w.indent(4, "#part-number %d", n.PartNumber)
	}

	// Common node properties (only write non-default values)
	if w.alwaysPosition || n.Position.X != 0 || n.Position.Y != 0 || n.Position.Z != 0 {
		w.indent(4, "position %s", fmtVec3(n.Position))
	}
	// Only 0 0 0 0 is left out: the game reads a zero axis as +X, so
	// "orientation 0 0 0 1" is a rotation of 1 radian (axisAngleToQuat).
	if n.Orientation.X != 0 || n.Orientation.Y != 0 || n.Orientation.Z != 0 || n.Orientation.W != 0 {
		w.indent(4, "orientation %s %s %s %s", fmtFloat(n.Orientation.X), fmtFloat(n.Orientation.Y), fmtFloat(n.Orientation.Z), fmtFloat(n.Orientation.W))
	}
	if n.Scale != 1.0 || n.isDeclared("scale") {
		w.indent(4, "scale %s", fmtFloat(n.Scale))
	}
	if n.InheritColor != 0 {
		w.indent(4, "inheritcolor %d", n.InheritColor)
	}
	if n.WireColor.X != 0 || n.WireColor.Y != 0 || n.WireColor.Z != 0 {
		w.indent(4, "wirecolor %s", fmtVec3(n.WireColor))
	}

	// Type-specific properties
	if n.Mesh != nil {
		w.writeMeshData(n, n.Mesh)
	}
	if n.AnimMesh != nil {
		w.writeAnimMeshData(n.AnimMesh)
	}
	if n.Dangly != nil {
		w.writeDanglyData(n.Dangly)
	}
	if n.Skin != nil {
		w.writeSkinData(n.Skin)
	}
	if n.Aabb != nil {
		w.writeAabbData(n.Aabb)
	}
	if n.Light != nil {
		w.writeLightData(n, n.Light)
	}
	if n.Emitter != nil {
		w.writeEmitterData(n, n.Emitter)
	}
	if n.Reference != nil {
		w.writeReferenceData(n.Reference)
	}

	w.indent(2, "endnode")
}

func (w *writer) writeMeshData(n *Node, m *MeshData) {
	// Material properties
	w.indent(4, "ambient %s", fmtVec3(m.Ambient))
	w.indent(4, "diffuse %s", fmtVec3(m.Diffuse))
	w.indent(4, "specular %s", fmtVec3(m.Specular))
	w.indent(4, "shininess %s", fmtFloat(m.Shininess))

	if m.Bitmap != "" {
		if w.useTexture0 {
			w.indent(4, "texture0 %s", m.Bitmap)
		} else {
			w.indent(4, "bitmap %s", m.Bitmap)
		}
	}
	if m.Texture1 != "" {
		w.indent(4, "texture1 %s", m.Texture1)
	}
	if m.Texture2 != "" {
		w.indent(4, "texture2 %s", m.Texture2)
	}
	if m.MaterialName != "" {
		w.indent(4, "materialname %s", m.MaterialName)
	}
	if m.RenderHint != "" {
		w.indent(4, "renderhint %s", m.RenderHint)
	}

	w.indent(4, "render %d", m.Render)
	w.indent(4, "shadow %d", m.Shadow)
	w.indent(4, "beaming %d", m.Beaming)
	w.indent(4, "transparencyhint %d", m.TransparencyHint)

	if m.Alpha != 1.0 || n.isDeclared("alpha") {
		w.indent(4, "alpha %s", fmtFloat(m.Alpha))
	}
	if m.SelfIllumColor.X != 0 || m.SelfIllumColor.Y != 0 || m.SelfIllumColor.Z != 0 || n.isDeclared("selfillumcolor") {
		w.indent(4, "selfillumcolor %s", fmtVec3(m.SelfIllumColor))
	}
	if m.TileFade != 0 {
		w.indent(4, "tilefade %d", m.TileFade)
	}
	w.indent(4, "rotatetexture %d", m.RotateTexture)

	// Multimaterial
	if len(m.Multimaterial) > 0 {
		w.indent(4, "multimaterial %d", len(m.Multimaterial))
		for _, mat := range m.Multimaterial {
			w.indent(6, "%s", mat)
		}
	}

	// Vertex data
	if len(m.Verts) > 0 {
		w.indent(4, "verts %d", len(m.Verts))
		for _, v := range m.Verts {
			w.writeVec3Line(6, v)
		}
	}

	w.writeFaces(4, m.Faces)

	if len(m.MirrorList) > 0 {
		w.indent(4, "mirrorlist %d", len(m.MirrorList))
		for _, v := range m.MirrorList {
			w.indent(6, "%d", v)
		}
	}

	// TVerts
	w.writeVec3List("tverts", m.TVerts)
	w.writeVec3List("tverts1", m.TVerts1)
	w.writeVec3List("tverts2", m.TVerts2)
	w.writeVec3List("tverts3", m.TVerts3)

	// Tex indices
	w.writeInt3List("texindices0", m.TexIndices0)
	w.writeInt3List("texindices1", m.TexIndices1)
	w.writeInt3List("texindices2", m.TexIndices2)
	w.writeInt3List("texindices3", m.TexIndices3)

	// Colors
	if len(m.Colors) > 0 {
		w.indent(4, "colors %d", len(m.Colors))
		for _, c := range m.Colors {
			w.writeVec3Line(6, c)
		}
	}

	// Normals
	w.writeVec3List("normals", m.Normals)

	// Tangents
	if len(m.Tangents) > 0 {
		w.indent(4, "tangents %d", len(m.Tangents))
		for _, t := range m.Tangents {
			w.writeVec4Line(6, t)
		}
	}
}

func (w *writer) writeSkinData(s *SkinData) {
	if len(s.Weights) > 0 {
		w.indent(4, "weights %d", len(s.Weights))
		for _, wt := range s.Weights {
			parts := make([]string, 0, len(wt.Bones)*2)
			for i, bone := range wt.Bones {
				parts = append(parts, bone, fmtFloat(wt.Weights[i]))
			}
			if len(parts) == 0 {
				w.indent(6, "_ 0")
			} else {
				w.indent(6, "%s", strings.Join(parts, " "))
			}
		}
	}
}

func (w *writer) writeDanglyData(d *DanglyData) {
	w.indent(4, "displacement %s", fmtFloat(d.Displacement))
	w.indent(4, "tightness %s", fmtFloat(d.Tightness))
	w.indent(4, "period %s", fmtFloat(d.Period))
	if d.DisplType != 0 {
		w.indent(4, "displtype %d", d.DisplType)
	}
	if len(d.Constraints) > 0 {
		w.indent(4, "constraints %d", len(d.Constraints))
		for _, c := range d.Constraints {
			w.indent(6, "%s", fmtFloat(c))
		}
	}
}

func (w *writer) writeAnimMeshData(am *AnimMeshData) {
	w.indent(4, "sampleperiod %s", fmtFloat(am.SamplePeriod))
	if am.ClipU != 0 || am.ClipV != 0 || am.ClipW != 0 || am.ClipH != 0 {
		w.indent(4, "clipu %s", fmtFloat(am.ClipU))
		w.indent(4, "clipv %s", fmtFloat(am.ClipV))
		w.indent(4, "clipw %s", fmtFloat(am.ClipW))
		w.indent(4, "cliph %s", fmtFloat(am.ClipH))
	}
	if len(am.AnimVerts) > 0 {
		w.writeVec3List("animverts", am.AnimVerts)
	}
	if len(am.AnimTVerts) > 0 {
		w.writeVec3List("animtverts", am.AnimTVerts)
	}
}

func (w *writer) writeAabbData(a *AabbData) {
	if len(a.Entries) > 0 {
		// The game's own form: the root entry follows the keyword on its
		// line and the rest of the preorder tree on the lines below, no count.
		w.writeAabbEntryLine(4, "aabb ", a.Entries[0])
		for _, e := range a.Entries[1:] {
			w.writeAabbEntryLine(6, "", e)
		}
	}
}

func (w *writer) writeLightData(n *Node, l *LightData) {
	// Declared properties are written even at their default value, so the
	// compiler emits their controllers; see declared.go.
	if l.Color.X != 0 || l.Color.Y != 0 || l.Color.Z != 0 || n.isDeclared("color") {
		w.indent(4, "color %s", fmtVec3(l.Color))
	}
	if l.Radius != 0 || n.isDeclared("radius") {
		w.indent(4, "radius %s", fmtFloat(l.Radius))
	}
	if l.Multiplier != 0 || n.isDeclared("multiplier") {
		w.indent(4, "multiplier %s", fmtFloat(l.Multiplier))
	}
	if l.ShadowRadius != 0 || n.isDeclared("shadowradius") {
		w.indent(4, "shadowradius %s", fmtFloat(l.ShadowRadius))
	}
	if l.VerticalDisplacement != 0 || n.isDeclared("verticaldisplacement") {
		w.indent(4, "verticaldisplacement %s", fmtFloat(l.VerticalDisplacement))
	}
	w.indent(4, "ambientonly %d", l.AmbientOnly)
	w.indent(4, "nDynamicType %d", l.NDynamicType)
	w.indent(4, "affectdynamic %d", l.AffectDynamic)
	w.indent(4, "shadow %d", l.Shadow)
	w.indent(4, "lightpriority %d", l.LightPriority)
	w.indent(4, "fadinglight %d", l.FadingLight)
	if l.NegativeLight != 0 {
		w.indent(4, "negativelight %d", l.NegativeLight)
	}
	if l.GenerateFlare != 0 {
		w.indent(4, "generateflare %d", l.GenerateFlare)
	}
	if l.FlareRadius != 0 {
		w.indent(4, "flareradius %s", fmtFloat(l.FlareRadius))
	}
	if l.LensFlares != 0 {
		w.indent(4, "lensflares %d", l.LensFlares)
	}

	if len(l.TextureNames) > 0 {
		w.indent(4, "texturenames %d", len(l.TextureNames))
		for _, t := range l.TextureNames {
			w.indent(6, "%s", t)
		}
	}
	if len(l.FlareSizes) > 0 {
		w.indent(4, "flaresizes %d", len(l.FlareSizes))
		for _, s := range l.FlareSizes {
			w.indent(6, "%s", fmtFloat(s))
		}
	}
	if len(l.FlarePositions) > 0 {
		w.indent(4, "flarepositions %d", len(l.FlarePositions))
		for _, p := range l.FlarePositions {
			w.indent(6, "%s", fmtFloat(p))
		}
	}
	if len(l.FlareColorShifts) > 0 {
		w.indent(4, "flarecolorshifts %d", len(l.FlareColorShifts))
		for _, c := range l.FlareColorShifts {
			w.indent(6, "%s", fmtVec3(c))
		}
	}
}

func (w *writer) writeEmitterData(n *Node, e *EmitterData) {
	w.indent(4, "deadspace %s", fmtFloat(e.DeadSpace))
	w.indent(4, "blastRadius %s", fmtFloat(e.BlastRadius))
	w.indent(4, "blastLength %s", fmtFloat(e.BlastLength))
	w.indent(4, "xgrid %d", e.XGrid)
	w.indent(4, "ygrid %d", e.YGrid)
	w.indent(4, "spawntype %d", e.SpawnType)
	w.indent(4, "update %s", camelCase(e.Update))
	w.indent(4, "render %s", camelCase(e.Render))
	w.indent(4, "blend %s", camelCase(e.Blend))
	if e.Texture != "" {
		w.indent(4, "texture %s", e.Texture)
	}
	if e.ChunkName != "" {
		w.indent(4, "chunkName %s", e.ChunkName)
	}
	w.indent(4, "twosidedtex %d", e.TwoSidedTex)
	w.indent(4, "loop %d", e.Loop)
	w.indent(4, "renderorder %d", e.RenderOrder)

	// Flags
	w.indent(4, "p2p %d", e.P2P)
	w.indent(4, "p2p_sel %d", e.P2PSel)
	w.indent(4, "affectedByWind %d", e.AffectedByWind)
	w.indent(4, "m_isTinted %d", e.IsTinted)
	w.indent(4, "bounce %d", e.Bounce)
	w.indent(4, "random %d", e.Random)
	w.indent(4, "inherit %d", e.Inherit)
	w.indent(4, "inheritvel %d", e.InheritVel)
	w.indent(4, "inherit_local %d", e.InheritLocal)
	w.indent(4, "splat %d", e.Splat)
	w.indent(4, "inherit_part %d", e.InheritPart)

	// Controller values. Properties the engine compiles to controllers are
	// written only when non-zero or declared in the source (declared.go);
	// the rest are always written.
	cf := func(label string, v float32) {
		key := strings.ToLower(label)
		if emitterDeclaredNames[key] && v == 0 && !n.isDeclared(key) {
			return
		}
		w.indent(4, "%s %s", label, fmtFloat(v))
	}
	cv := func(label string, v Vec3) {
		key := strings.ToLower(label)
		if emitterDeclaredNames[key] && v == (Vec3{}) && !n.isDeclared(key) {
			return
		}
		w.indent(4, "%s %s", label, fmtVec3(v))
	}
	cf("alphaStart", e.AlphaStart)
	cf("alphaMid", e.AlphaMid)
	cf("alphaEnd", e.AlphaEnd)
	cv("colorStart", e.ColorStart)
	cv("colorMid", e.ColorMid)
	cv("colorEnd", e.ColorEnd)
	cf("sizeStart", e.SizeStart)
	cf("sizeMid", e.SizeMid)
	cf("sizeEnd", e.SizeEnd)
	cf("sizeStart_y", e.SizeStartY)
	cf("sizeMid_y", e.SizeMidY)
	cf("sizeEnd_y", e.SizeEndY)
	cf("birthrate", e.BirthRate)
	cf("lifeExp", e.LifeExp)
	cf("mass", e.Mass)
	cf("spread", e.Spread)
	cf("particleRot", e.ParticleRot)
	cf("velocity", e.Velocity)
	cf("randvel", e.RandVel)
	cf("bounce_co", e.BounceCo)
	cf("blurlength", e.BlurLength)
	cf("fps", e.FPS)
	cf("frameStart", e.FrameStart)
	cf("frameEnd", e.FrameEnd)
	cf("grav", e.Grav)
	cf("drag", e.Drag)
	cf("threshold", e.Threshold)
	cf("combinetime", e.CombineTime)
	cf("percentStart", e.PercentStart)
	cf("percentMid", e.PercentMid)
	cf("percentEnd", e.PercentEnd)
	cf("lightningDelay", e.LightningDelay)
	cf("lightningRadius", e.LightningRadius)
	cf("lightningScale", e.LightningScale)
	if e.LightningSubDiv != 0 {
		cf("lightningSubDiv", e.LightningSubDiv)
	}
	cf("p2p_bezier2", e.P2PBezier2)
	cf("p2p_bezier3", e.P2PBezier3)
	cf("xsize", e.XSize)
	cf("ysize", e.YSize)
	if n.isDeclared("detonate") {
		w.indent(4, "detonate")
	}
}

func (w *writer) writeReferenceData(r *ReferenceData) {
	w.indent(4, "refModel %s", r.RefModel)
	w.indent(4, "reattachable %d", r.Reattachable)
}

// writeAnimation writes a single animation block.
// Ref: output_models.pl output_anim/3
func (w *writer) writeAnimation(m *Model, anim *Animation) {
	w.line("#MAXANIM ASCII")
	w.printf("newanim %s %s\n", anim.Name, m.Name)

	w.indent(4, "length %s", fmtFloat(anim.Length))
	w.indent(4, "transtime %s", fmtFloat(anim.TransTime))

	for _, evt := range anim.Events {
		w.indent(4, "event %s %s", fmtFloat(evt.Time), evt.Name)
	}

	if anim.Root != "" {
		w.indent(4, "animroot %s", anim.Root)
	}

	for i := range anim.Nodes {
		w.writeAnimNode(m, &anim.Nodes[i])
	}

	w.printf("doneanim %s %s\n", anim.Name, m.Name)
}

func (w *writer) writeAnimNode(m *Model, an *AnimNode) {
	// The node type is the geometry node's; a node the geometry lacks keeps
	// its own (AnimNode.Type), so that mesh controller keys stay readable.
	nodeType := "dummy"
	if n := m.FindNode(an.Name); n != nil {
		nodeType = n.NodeType()
	} else if an.Type != "" {
		nodeType = an.Type
	}

	w.indent(4, "node %s %s", nodeType, an.Name)
	w.indent(6, "parent %s", an.Parent)

	// Mesh data for animmesh animation nodes
	if an.Mesh != nil {
		mesh := an.Mesh
		w.writeVec3ListAt(6, "verts", mesh.Verts)
		w.writeFaces(6, mesh.Faces)
		w.writeVec3ListAt(6, "tverts", mesh.TVerts)
		w.writeVec3ListAt(6, "normals", mesh.Normals)
	}

	// AnimMesh parameters (sampleperiod, clip*, animverts, animtverts)
	if an.AnimMesh != nil {
		am := an.AnimMesh
		if am.ClipU != 0 || am.ClipV != 0 || am.ClipW != 0 || am.ClipH != 0 {
			w.indent(6, "clipu %s", fmtFloat(am.ClipU))
			w.indent(6, "clipv %s", fmtFloat(am.ClipV))
			w.indent(6, "clipw %s", fmtFloat(am.ClipW))
			w.indent(6, "cliph %s", fmtFloat(am.ClipH))
		}
		if am.SamplePeriod != 0 {
			w.indent(6, "sampleperiod %s", fmtFloat(am.SamplePeriod))
		}
		w.writeVec3ListAt(6, "animverts", am.AnimVerts)
		w.writeVec3ListAt(6, "animtverts", am.AnimTVerts)
	}

	w.writePositionKeys(an.PositionKeys, an.PositionBezier)
	w.writeOrientationKeys(an.OrientationKeys)
	for _, e := range animControllerFloatList {
		if e.Name == "detonate" {
			w.writeDetonateKeys(an.DetonateKeys)
			continue
		}
		w.writeFloatKeyList(e.Name, *e.Getter(an), an.isBezier(e.Name))
	}
	for _, e := range animControllerColorList {
		w.writeColorKeyList(e.Name, *e.Getter(an), an.isBezier(e.Name))
	}

	w.indent(4, "endnode")
}

func (w *writer) writePositionKeys(keys []PositionKey, bezier bool) {
	if len(keys) == 0 {
		return
	}
	if bezier {
		w.indent(6, "positionbezierkey %d", len(keys))
		for _, k := range keys {
			b := appendIndent(w.scratch[:0], 3)
			b = appendFloat(b, k.Time)
			for _, v := range [3]Vec3{k.Value, k.TanIn, k.TanOut} {
				b = append(b, ' ')
				b = appendVec3(b, v)
			}
			b = append(b, '\n')
			w.scratch = b
			w.emit()
		}
		w.indent(6, "endlist")
		return
	}
	w.indent(6, "positionkey %d", len(keys))
	for _, k := range keys {
		w.writeFloatVec3Line(3, k.Time, k.Value)
	}
	w.indent(6, "endlist")
}

func (w *writer) writeOrientationKeys(keys []OrientationKey) {
	if len(keys) == 0 {
		return
	}
	w.indent(6, "orientationkey %d", len(keys))
	for _, k := range keys {
		w.writeFloatVec4Line(3, k.Time, k.Value)
	}
	w.indent(6, "endlist")
}

// writeDetonateKeys emits detonatekey in NWN-spec time-only format (NumCols=-1).
func (w *writer) writeDetonateKeys(keys []FloatKey) {
	if len(keys) == 0 {
		return
	}
	w.indent(6, "detonatekey %d", len(keys))
	for _, k := range keys {
		w.indent(3, "%s", fmtFloat(k.Time))
	}
	w.indent(6, "endlist")
}

// writeFloatKeyList writes <name>key, or <name>bezierkey with each value's two
// handles.
func (w *writer) writeFloatKeyList(name string, keys []FloatKey, bezier bool) {
	if len(keys) == 0 {
		return
	}
	if bezier {
		w.indent(6, "%sbezierkey %d", name, len(keys))
		for _, k := range keys {
			b := appendIndent(w.scratch[:0], 3)
			b = appendFloat(b, k.Time)
			for _, v := range [3]float32{k.Value, k.TanIn, k.TanOut} {
				b = append(b, ' ')
				b = appendFloat(b, v)
			}
			b = append(b, '\n')
			w.scratch = b
			w.emit()
		}
		w.indent(6, "endlist")
		return
	}
	w.indent(6, "%skey %d", name, len(keys))
	for _, k := range keys {
		w.writeFloatFloatLine(3, k.Time, k.Value)
	}
	w.indent(6, "endlist")
}

// writeColorKeyList writes <name>key, or <name>bezierkey with each colour's
// two handles.
func (w *writer) writeColorKeyList(name string, keys []ColorKey, bezier bool) {
	if len(keys) == 0 {
		return
	}
	if bezier {
		w.indent(6, "%sbezierkey %d", name, len(keys))
		for _, k := range keys {
			b := appendIndent(w.scratch[:0], 3)
			b = appendFloat(b, k.Time)
			for _, v := range [3]Vec3{k.Value, k.TanIn, k.TanOut} {
				b = append(b, ' ')
				b = appendVec3(b, v)
			}
			b = append(b, '\n')
			w.scratch = b
			w.emit()
		}
		w.indent(6, "endlist")
		return
	}
	w.indent(6, "%skey %d", name, len(keys))
	for _, k := range keys {
		w.writeFloatVec3Line(3, k.Time, k.Value)
	}
	w.indent(6, "endlist")
}

func (w *writer) writeFaces(indent int, faces []Face) {
	if len(faces) == 0 {
		return
	}
	w.indent(indent, "faces %d", len(faces))
	inner := indent + 2
	for _, f := range faces {
		w.writeFaceLine(inner, f)
	}
}

func (w *writer) writeVec3List(name string, vecs []Vec3) {
	w.writeVec3ListAt(4, name, vecs)
}

func (w *writer) writeVec3ListAt(indent int, name string, vecs []Vec3) {
	if len(vecs) == 0 {
		return
	}
	w.indent(indent, "%s %d", name, len(vecs))
	inner := indent + 2
	for _, v := range vecs {
		w.writeVec3Line(inner, v)
	}
}

func (w *writer) writeInt3List(name string, vals [][3]int32) {
	if len(vals) == 0 {
		return
	}
	w.indent(4, "%s %d", name, len(vals))
	for _, v := range vals {
		w.writeInt3Line(6, v)
	}
}
