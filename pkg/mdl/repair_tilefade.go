// Tile-fade repair: slice trimesh/skin geometry at a world Z plane so upper
// portions can use tilefade=1 independently of the base mesh (tilefade=0).
//
// Ref: plenarius/cleanmodels/tilefade.pl — predicate t_slice_trimesh/6 and
// related helpers for edge/plane intersection, per-face classification, and
// splitting nodes by tilefade group.
package mdl

import (
	"fmt"
	"math"
	"reflect"
	"sort"
	"strings"
)

const tilefadeZEpsilon = float32(1e-4)

// SliceTileFade processes a TILE model's mesh nodes, splitting geometry at the
// given Z height to separate tile-fadeable portions from non-fadeable ones.
// Only operates on TILE classification models.
// Ref: tilefade.pl t_slice_trimesh/6
func SliceTileFade(model *Model, sliceZ float32) []string {
	var msgs []string
	if model == nil {
		return append(msgs, "slice tilefade: nil model")
	}
	if !strings.EqualFold(model.Classification, "TILE") {
		return msgs
	}

	idx := nodeIndex(model)
	for i := 0; i < len(model.Nodes); i++ {
		n := model.Nodes[i]
		if n == nil || n.Mesh == nil {
			continue
		}
		if n.AnimMesh != nil || n.Dangly != nil || n.Aabb != nil || n.Emitter != nil || n.Light != nil || n.Reference != nil {
			continue
		}
		// trimesh or skin (both carry MeshData on Mesh)

		if !meshCrossesTileFadeZ(idx, n, n.Mesh, sliceZ) {
			continue
		}

		above, below, skAbove, skBelow, err := splitMeshAtWorldZ(idx, n, n.Mesh, sliceZ)
		if err != nil {
			msgs = append(msgs, fmt.Sprintf("slice tilefade: node %q — %v", n.Name, err))
			continue
		}

		baseName := n.Name
		name0 := uniqueMeshNodeName(model, baseName+"__tf0")
		name1 := uniqueMeshNodeName(model, baseName+"__tf1")

		nodeBelow := cloneNodeForTileFadeSplit(n, name0, below, skBelow, 0)
		nodeAbove := cloneNodeForTileFadeSplit(n, name1, above, skAbove, 1)

		reparentNodes(model, baseName, name0)
		copied := splitAnimationNodes(model, baseName, name0, name1)

		model.Nodes[i] = nodeBelow
		model.Nodes = append(model.Nodes[:i+1], append([]*Node{nodeAbove}, model.Nodes[i+1:]...)...)

		msgs = append(msgs, fmt.Sprintf(
			"slice tilefade: node %q split at z=%g into %q (tilefade=0, %d faces) and %q (tilefade=1, %d faces)",
			baseName, sliceZ, name0, len(below.Faces), name1, len(above.Faces),
		))
		if copied > 0 {
			msgs = append(msgs, fmt.Sprintf(
				"slice tilefade: animation nodes for %q copied to %q and %q in %d animation(s), so both halves keep animating",
				baseName, name0, name1, copied,
			))
		}
		// reparentNodes + cloned nodes invalidate idx for any remaining
		// children whose Parent now points at the freshly-renamed node.
		idx = nodeIndex(model)
		i++ // skip the inserted node we just processed
	}

	return msgs
}

// UndoTileFade reverses a previous tilefade slice operation. Nodes with
// TileFade==2 are deleted entirely; all other non-zero TileFade values
// are reset to 0.
func UndoTileFade(model *Model) []string {
	var msgs []string
	if model == nil {
		return msgs
	}
	kept := make([]*Node, 0, len(model.Nodes))
	for _, n := range model.Nodes {
		if n == nil {
			kept = append(kept, n)
			continue
		}
		if n.Mesh != nil && n.Mesh.TileFade == 2 {
			msgs = append(msgs, fmt.Sprintf("tilefade-undo: deleted node %q (TileFade=2)", n.Name))
			continue
		}
		if n.Mesh != nil && n.Mesh.TileFade != 0 {
			msgs = append(msgs, fmt.Sprintf("tilefade-undo: reset TileFade on node %q from %d to 0", n.Name, n.Mesh.TileFade))
			n.Mesh.TileFade = 0
		}
		kept = append(kept, n)
	}
	model.Nodes = kept
	return msgs
}

// splitAnimationNodes gives both halves of a split node the animation nodes the
// original had. Animations name nodes, not geometry: once "object02" is replaced by
// "object02__tf0" and "object02__tf1" a node still called "object02" in an animation
// points at nothing, and its keys (alpha, position, ...) stop animating the mesh.
// Both halves were one mesh with one transform, so each gets a copy of the same keys
// (copies, not shared slices, so editing one cannot change the other). Returns how
// many animations had such a node.
func splitAnimationNodes(m *Model, baseName, name0, name1 string) int {
	n := 0
	for ai := range m.Animations {
		anim := &m.Animations[ai]
		for ni := range anim.Nodes {
			if !strings.EqualFold(anim.Nodes[ni].Name, baseName) {
				continue
			}
			first := cloneAnimNode(anim.Nodes[ni], name0)
			second := cloneAnimNode(anim.Nodes[ni], name1)
			anim.Nodes[ni] = first
			anim.Nodes = append(anim.Nodes[:ni+1], append([]AnimNode{second}, anim.Nodes[ni+1:]...)...)
			n++
			break
		}
	}
	return n
}

// cloneAnimNode copies an animation node under a new name. AnimNode holds dozens of
// key slices (one per controller) that are added to over time, so they are copied by
// walking the struct instead of listing them.
func cloneAnimNode(src AnimNode, name string) AnimNode {
	dst := src
	deepCopyValue(reflect.ValueOf(&dst).Elem())
	dst.Name = name
	return dst
}

// deepCopyValue replaces every slice, map and pointer reachable from v with a
// copy. A map's values are copied as they are (the model's maps hold bools).
func deepCopyValue(v reflect.Value) {
	if !holdsReferences(v.Type()) {
		return
	}
	switch v.Kind() {
	case reflect.Struct:
		for i := 0; i < v.NumField(); i++ {
			if v.Field(i).CanSet() {
				deepCopyValue(v.Field(i))
			}
		}
	case reflect.Slice:
		if v.IsNil() {
			return
		}
		c := reflect.MakeSlice(v.Type(), v.Len(), v.Len())
		reflect.Copy(c, v)
		v.Set(c)
		if !holdsReferences(v.Type().Elem()) {
			return
		}
		for i := 0; i < v.Len(); i++ {
			deepCopyValue(v.Index(i))
		}
	case reflect.Map:
		if v.IsNil() {
			return
		}
		c := reflect.MakeMapWithSize(v.Type(), v.Len())
		for it := v.MapRange(); it.Next(); {
			c.SetMapIndex(it.Key(), it.Value())
		}
		v.Set(c)
	case reflect.Ptr:
		if v.IsNil() {
			return
		}
		c := reflect.New(v.Elem().Type())
		c.Elem().Set(v.Elem())
		deepCopyValue(c.Elem())
		v.Set(c)
	}
}

// holdsReferences reports whether copying a value of type t would still share
// memory with the original. It spares deepCopyValue a walk over every vertex.
func holdsReferences(t reflect.Type) bool {
	switch t.Kind() {
	case reflect.Slice, reflect.Map, reflect.Ptr:
		return true
	case reflect.Array:
		return holdsReferences(t.Elem())
	case reflect.Struct:
		for i := 0; i < t.NumField(); i++ {
			if holdsReferences(t.Field(i).Type) {
				return true
			}
		}
	}
	return false
}

// Clone returns a copy of m that shares nothing with it, so a repair can be
// tried without changing the model.
func (m *Model) Clone() *Model {
	if m == nil {
		return nil
	}
	c := *m
	c.storedParent = nil // decompile-time only, keyed by the original's nodes
	deepCopyValue(reflect.ValueOf(&c).Elem())
	return &c
}

func uniqueMeshNodeName(m *Model, base string) string {
	if m.FindNode(base) == nil {
		return base
	}
	for k := 2; k < 10000; k++ {
		cand := fmt.Sprintf("%s_%d", base, k)
		if m.FindNode(cand) == nil {
			return cand
		}
	}
	return base + "_n"
}

func reparentNodes(m *Model, oldParent, newParent string) {
	for _, x := range m.Nodes {
		if x != nil && strings.EqualFold(x.Parent, oldParent) {
			x.Parent = newParent
		}
	}
	for ai := range m.Animations {
		for ni := range m.Animations[ai].Nodes {
			an := &m.Animations[ai].Nodes[ni]
			if strings.EqualFold(an.Parent, oldParent) {
				an.Parent = newParent
			}
		}
	}
}

func cloneNodeForTileFadeSplit(src *Node, newName string, mesh *MeshData, skin *SkinData, tileFade int32) *Node {
	if mesh != nil {
		mesh.TileFade = tileFade
	}
	dst := &Node{
		Name:         newName,
		Parent:       src.Parent,
		PartNumber:   src.PartNumber,
		Position:     src.Position,
		Orientation:  src.Orientation,
		Scale:        src.Scale,
		InheritColor: src.InheritColor,
		WireColor:    src.WireColor,
		Mesh:         mesh,
		Skin:         skin,
	}
	return dst
}

// meshCrossesTileFadeZ reports whether mesh straddles the world-space Z
// plane sliceZ. idx must be the model's node index (built once per model);
// callers that pass nil get a fresh-built index per call, which is fine for
// one-shot diagnostics but wasteful inside per-face loops.
func meshCrossesTileFadeZ(idx map[*Node]*Node, n *Node, mesh *MeshData, sliceZ float32) bool {
	for fi := range mesh.Faces {
		f := &mesh.Faces[fi]
		z0 := LocalToWorld(idx, n, meshVert(mesh, f.Verts[0])).Z
		z1 := LocalToWorld(idx, n, meshVert(mesh, f.Verts[1])).Z
		z2 := LocalToWorld(idx, n, meshVert(mesh, f.Verts[2])).Z
		a0 := zAboveSlice(z0, sliceZ)
		a1 := zAboveSlice(z1, sliceZ)
		a2 := zAboveSlice(z2, sliceZ)
		if a0 != a1 || a1 != a2 || a0 != a2 {
			return true
		}
	}
	return false
}

func meshVert(mesh *MeshData, idx int32) Vec3 {
	if idx < 0 || int(idx) >= len(mesh.Verts) {
		return Vec3{}
	}
	return mesh.Verts[idx]
}

func zAboveSlice(worldZ, sliceZ float32) bool {
	return worldZ > sliceZ+tilefadeZEpsilon
}

// --- bundled vertex (per-corner data while clipping) ---

type tileFadeVert struct {
	Pos    Vec3
	Norm   Vec3
	UV     Vec3
	UV1    Vec3
	UV2    Vec3
	UV3    Vec3
	Color  Vec3
	Tan    Vec4
	Weight VertexWeight
}

func readTileFadeVert(mesh *MeshData, skin *SkinData, vi, uvi int32) tileFadeVert {
	v := tileFadeVert{
		Norm: Vec3{0, 0, 1},
		UV:   Vec3{},
		Tan:  Vec4{0, 0, 1, 1},
	}
	if vi >= 0 && int(vi) < len(mesh.Verts) {
		v.Pos = mesh.Verts[vi]
	}
	if vi >= 0 && int(vi) < len(mesh.Normals) {
		v.Norm = mesh.Normals[vi]
	}
	if uvi >= 0 && int(uvi) < len(mesh.TVerts) {
		v.UV = mesh.TVerts[uvi]
	}
	if uvi >= 0 && int(uvi) < len(mesh.TVerts1) {
		v.UV1 = mesh.TVerts1[uvi]
	}
	if uvi >= 0 && int(uvi) < len(mesh.TVerts2) {
		v.UV2 = mesh.TVerts2[uvi]
	}
	if uvi >= 0 && int(uvi) < len(mesh.TVerts3) {
		v.UV3 = mesh.TVerts3[uvi]
	}
	if vi >= 0 && int(vi) < len(mesh.Colors) {
		v.Color = mesh.Colors[vi]
	}
	if vi >= 0 && int(vi) < len(mesh.Tangents) {
		v.Tan = mesh.Tangents[vi]
	}
	if skin != nil && vi >= 0 && int(vi) < len(skin.Weights) {
		v.Weight = CloneVertexWeight(skin.Weights[vi])
	}
	return v
}

func worldZOf(idx map[*Node]*Node, n *Node, v tileFadeVert) float32 {
	return LocalToWorld(idx, n, v.Pos).Z
}

// edgeSlice builds a new vertex on the edge v0—v1 where world Z == sliceZ.
// Ref: tilefade.pl — plane/edge intersection then attribute interpolation.
func edgeSlice(idx map[*Node]*Node, n *Node, v0, v1 tileFadeVert, sliceZ float32) (tileFadeVert, bool) {
	w0 := LocalToWorld(idx, n, v0.Pos)
	w1 := LocalToWorld(idx, n, v1.Pos)
	dz := w1.Z - w0.Z
	if math.Abs(float64(dz)) < float64(tilefadeZEpsilon) {
		return tileFadeVert{}, false
	}
	t := (sliceZ - w0.Z) / dz
	if t <= tilefadeZEpsilon || t >= 1.0-tilefadeZEpsilon {
		return tileFadeVert{}, false
	}
	pw := vecLerp3(w0, w1, t)
	out := tileFadeVert{
		Pos: WorldToLocal(idx, n, pw),
		Norm: WorldNormalToLocal(idx, n, vecNormalize(vecLerp3(
			LocalNormalToWorld(idx, n, v0.Norm),
			LocalNormalToWorld(idx, n, v1.Norm),
			t,
		))),
		UV:     vecLerp3(v0.UV, v1.UV, t),
		UV1:    vecLerp3(v0.UV1, v1.UV1, t),
		UV2:    vecLerp3(v0.UV2, v1.UV2, t),
		UV3:    vecLerp3(v0.UV3, v1.UV3, t),
		Color:  vecLerp3(v0.Color, v1.Color, t),
		Tan:    vecLerp4(v0.Tan, v1.Tan, t),
		Weight: lerpVertexWeight(v0.Weight, v1.Weight, t),
	}
	return out, true
}

func lerpVertexWeight(a, b VertexWeight, t float32) VertexWeight {
	if len(a.Bones) == 0 && len(b.Bones) == 0 {
		return VertexWeight{}
	}
	// Merge bone influences (small N, typical for game skinning).
	acc := map[string]float32{}
	for i := range a.Bones {
		if i < len(a.Weights) {
			acc[strings.ToLower(a.Bones[i])] += float32(a.Weights[i] * (1 - t))
		}
	}
	for i := range b.Bones {
		if i < len(b.Weights) {
			acc[strings.ToLower(b.Bones[i])] += float32(b.Weights[i] * t)
		}
	}
	bones := make([]string, 0, len(acc))
	for bone, w := range acc {
		if w > 1e-6 {
			bones = append(bones, bone)
		}
	}
	sort.Strings(bones)
	out := VertexWeight{}
	for _, bone := range bones {
		out.Bones = append(out.Bones, bone)
		out.Weights = append(out.Weights, acc[bone])
	}
	renormalizeWeights(&out)
	return out
}

func renormalizeWeights(w *VertexWeight) {
	var sum float32
	for i := range w.Weights {
		sum += w.Weights[i]
	}
	if sum <= 0 {
		return
	}
	for i := range w.Weights {
		w.Weights[i] /= sum
	}
}

type meshBuilder struct {
	mesh *MeshData
}

func newMeshBuilderLike(template *MeshData) *meshBuilder {
	m := &MeshData{
		Diffuse:          template.Diffuse,
		Ambient:          template.Ambient,
		Specular:         template.Specular,
		Shininess:        template.Shininess,
		Bitmap:           template.Bitmap,
		Texture1:         template.Texture1,
		Texture2:         template.Texture2,
		MaterialName:     template.MaterialName,
		RenderHint:       template.RenderHint,
		Shadow:           template.Shadow,
		Beaming:          template.Beaming,
		Render:           template.Render,
		TransparencyHint: template.TransparencyHint,
		Alpha:            template.Alpha,
		SelfIllumColor:   template.SelfIllumColor,
		RotateTexture:    template.RotateTexture,
		Multimaterial:    append([]string(nil), template.Multimaterial...),
	}
	return &meshBuilder{mesh: m}
}

func (b *meshBuilder) appendSkinWeight(skin *SkinData, w VertexWeight) {
	if skin == nil {
		return
	}
	skin.Weights = append(skin.Weights, w)
}

func (b *meshBuilder) addVertWithSkin(tv tileFadeVert, template *MeshData, skin *SkinData) (vidx, uvidx int32) {
	vidx = int32(len(b.mesh.Verts))
	uvidx = vidx
	b.mesh.Verts = append(b.mesh.Verts, tv.Pos)
	if len(template.Normals) > 0 {
		b.mesh.Normals = append(b.mesh.Normals, tv.Norm)
	}
	if len(template.TVerts) > 0 {
		b.mesh.TVerts = append(b.mesh.TVerts, tv.UV)
	}
	if len(template.TVerts1) > 0 {
		b.mesh.TVerts1 = append(b.mesh.TVerts1, tv.UV1)
	}
	if len(template.TVerts2) > 0 {
		b.mesh.TVerts2 = append(b.mesh.TVerts2, tv.UV2)
	}
	if len(template.TVerts3) > 0 {
		b.mesh.TVerts3 = append(b.mesh.TVerts3, tv.UV3)
	}
	if len(template.Colors) > 0 {
		b.mesh.Colors = append(b.mesh.Colors, tv.Color)
	}
	if len(template.Tangents) > 0 {
		b.mesh.Tangents = append(b.mesh.Tangents, tv.Tan)
	}
	if skin != nil {
		b.appendSkinWeight(skin, tv.Weight)
	}
	return vidx, uvidx
}

func (b *meshBuilder) triangleNormal(v0, v1, v2 int32) Vec3 {
	return triangleNormalFromIndices(b.mesh.Verts, v0, v1, v2)
}

func triangleNormalFromIndices(verts []Vec3, v0, v1, v2 int32) Vec3 {
	if verts == nil || int(v0) >= len(verts) || int(v1) >= len(verts) || int(v2) >= len(verts) {
		return Vec3{0, 0, 1}
	}
	a := verts[v0]
	b := verts[v1]
	c := verts[v2]
	return vecNormalize(vecCross(vecSub(b, a), vecSub(c, a)))
}

func (b *meshBuilder) emitTri(v0, v1, v2 int32, uv0, uv1, uv2 int32, src *Face, useTex0, useTex1, useTex2, useTex3 bool, tex0, tex1, tex2, tex3 [3]int32) {
	n := b.triangleNormal(v0, v1, v2)
	f := Face{
		Verts:       [3]int32{v0, v1, v2},
		SmoothGroup: src.SmoothGroup,
		UVs:         [3]int32{uv0, uv1, uv2},
		Material:    src.Material,
		Normal:      n,
		PlaneD:      0,
	}
	b.mesh.Faces = append(b.mesh.Faces, f)
	if useTex0 {
		b.mesh.TexIndices0 = append(b.mesh.TexIndices0, tex0)
	}
	if useTex1 {
		b.mesh.TexIndices1 = append(b.mesh.TexIndices1, tex1)
	}
	if useTex2 {
		b.mesh.TexIndices2 = append(b.mesh.TexIndices2, tex2)
	}
	if useTex3 {
		b.mesh.TexIndices3 = append(b.mesh.TexIndices3, tex3)
	}
}

// orientTriangleForPlaneCut reorders corners so va is the lone vertex on one
// side of the slice plane; vb and vc follow CCW order along the opposite edge.
func orientTriangleForPlaneCut(a0, a1, a2 bool, v0, v1, v2 tileFadeVert) (va, vb, vc tileFadeVert, loneAbove, loneBelow bool) {
	switch {
	case a0 && !a1 && !a2:
		return v0, v1, v2, true, false
	case !a0 && a1 && !a2:
		return v1, v2, v0, true, false
	case !a0 && !a1 && a2:
		return v2, v0, v1, true, false
	case !a0 && a1 && a2:
		return v0, v1, v2, false, true
	case a0 && !a1 && a2:
		return v1, v2, v0, false, true
	case a0 && a1 && !a2:
		return v2, v0, v1, false, true
	default:
		return v0, v1, v2, false, false
	}
}

func splitMeshAtWorldZ(idx map[*Node]*Node, n *Node, template *MeshData, sliceZ float32) (above, below *MeshData, skinAbove, skinBelow *SkinData, err error) {
	skin := n.Skin
	ab := newMeshBuilderLike(template)
	bl := newMeshBuilderLike(template)
	var skAbove, skBelow *SkinData
	if skin != nil {
		skAbove = &SkinData{}
		skBelow = &SkinData{}
	}

	bAbove := &meshBuilderWithSkin{meshBuilder: ab, skin: skAbove}
	bBelow := &meshBuilderWithSkin{meshBuilder: bl, skin: skBelow}

	for fi := range template.Faces {
		f := &template.Faces[fi]
		useTI0 := fi < len(template.TexIndices0)
		useTI1 := fi < len(template.TexIndices1)
		useTI2 := fi < len(template.TexIndices2)
		useTI3 := fi < len(template.TexIndices3)
		var tex0, tex1, tex2, tex3 [3]int32
		if useTI0 {
			tex0 = template.TexIndices0[fi]
		}
		if useTI1 {
			tex1 = template.TexIndices1[fi]
		}
		if useTI2 {
			tex2 = template.TexIndices2[fi]
		}
		if useTI3 {
			tex3 = template.TexIndices3[fi]
		}

		v0 := readTileFadeVert(template, skin, f.Verts[0], f.UVs[0])
		v1 := readTileFadeVert(template, skin, f.Verts[1], f.UVs[1])
		v2 := readTileFadeVert(template, skin, f.Verts[2], f.UVs[2])

		z0 := worldZOf(idx, n, v0)
		z1 := worldZOf(idx, n, v1)
		z2 := worldZOf(idx, n, v2)
		a0 := zAboveSlice(z0, sliceZ)
		a1 := zAboveSlice(z1, sliceZ)
		a2 := zAboveSlice(z2, sliceZ)

		if a0 == a1 && a1 == a2 {
			if a0 {
				bAbove.emitFace(template, f, v0, v1, v2, useTI0, useTI1, useTI2, useTI3, tex0, tex1, tex2, tex3)
			} else {
				bBelow.emitFace(template, f, v0, v1, v2, useTI0, useTI1, useTI2, useTI3, tex0, tex1, tex2, tex3)
			}
			continue
		}

		va, vb, vc, loneAbove, loneBelow := orientTriangleForPlaneCut(a0, a1, a2, v0, v1, v2)
		if !loneAbove && !loneBelow {
			return nil, nil, nil, nil, fmt.Errorf("face %d: unexpected plane/triangle configuration", fi)
		}
		if loneAbove {
			if err = splitOneAbove(idx, n, template, sliceZ, bAbove, bBelow, f, va, vb, vc, useTI0, useTI1, useTI2, useTI3, tex0, tex1, tex2, tex3); err != nil {
				return nil, nil, nil, nil, err
			}
		} else {
			if err = splitOneAbove(idx, n, template, sliceZ, bBelow, bAbove, f, va, vb, vc, useTI0, useTI1, useTI2, useTI3, tex0, tex1, tex2, tex3); err != nil {
				return nil, nil, nil, nil, err
			}
		}
	}

	return bAbove.mesh, bBelow.mesh, skAbove, skBelow, nil
}

type meshBuilderWithSkin struct {
	*meshBuilder
	skin *SkinData
}

func (b *meshBuilderWithSkin) emitFace(template *MeshData, src *Face, v0, v1, v2 tileFadeVert, useTI0, useTI1, useTI2, useTI3 bool, tex0, tex1, tex2, tex3 [3]int32) {
	i0, u0 := b.addVertWithSkin(v0, template, b.skin)
	i1, u1 := b.addVertWithSkin(v1, template, b.skin)
	i2, u2 := b.addVertWithSkin(v2, template, b.skin)
	b.emitTri(i0, i1, i2, u0, u1, u2, src, useTI0, useTI1, useTI2, useTI3, tex0, tex1, tex2, tex3)
}

// splitOneAbove clips a triangle whose apex va lies strictly on one side of
// the world-space Z=sliceZ plane and base corners vb, vc lie on the other.
// The first mesh builder receives the small corner triangle; the second
// receives the two fan triangles on the opposite side.
// Ref: tilefade.pl — two-triangle fan + corner triangle at the slice.
func splitOneAbove(idx map[*Node]*Node, n *Node, template *MeshData, sliceZ float32, triA, triB *meshBuilderWithSkin, src *Face, va, vb, vc tileFadeVert, useTI0, useTI1, useTI2, useTI3 bool, tex0, tex1, tex2, tex3 [3]int32) error {
	iab, okAB := edgeSlice(idx, n, va, vb, sliceZ)
	iac, okAC := edgeSlice(idx, n, va, vc, sliceZ)
	if !okAB || !okAC {
		return fmt.Errorf("degenerate slice intersection (parallel edge)")
	}
	ia, ua := triA.addVertWithSkin(va, template, triA.skin)
	ib, ub := triA.addVertWithSkin(iab, template, triA.skin)
	ic, uc := triA.addVertWithSkin(iac, template, triA.skin)
	triA.emitTri(ia, ib, ic, ua, ub, uc, src, useTI0, useTI1, useTI2, useTI3, tex0, tex1, tex2, tex3)

	b0, t0 := triB.addVertWithSkin(vb, template, triB.skin)
	b1, t1 := triB.addVertWithSkin(vc, template, triB.skin)
	b2, t2 := triB.addVertWithSkin(iac, template, triB.skin)
	b3, t3 := triB.addVertWithSkin(iab, template, triB.skin)
	triB.emitTri(b0, b1, b2, t0, t1, t2, src, useTI0, useTI1, useTI2, useTI3, tex0, tex1, tex2, tex3)
	triB.emitTri(b0, b2, b3, t0, t2, t3, src, useTI0, useTI1, useTI2, useTI3, tex0, tex1, tex2, tex3)
	return nil
}

// --- small vector helpers ---
