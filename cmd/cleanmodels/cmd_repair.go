package main

import (
	"errors"
	"flag"
	"fmt"
	"os"
	"strings"
)

// What repair does with no pivot or tilefade option. check --fix tries the
// repairs it leaves undone with the same, since it names the bare flags.
var defaultPivot = pivotOpts{allowSplit: true, belowZ0: "disallow", moveBad: "no", smoothing: "use", minFaces: 4, splitFirst: "concave"}

const defaultTilefadeZ = 5.0

func cmdRepair(args []string) int {
	fs := flag.NewFlagSet("cleanmodels repair", flag.ContinueOnError)
	fs.SetOutput(os.Stderr)

	// Core repairs
	fixAll := fs.Bool("all", false, "enable all repairs")
	fixPivots := fs.Bool("fix-pivots", false, "repair walkmesh pivot points")
	fixAABB := fs.Bool("fix-aabb", false, "rebuild AABB trees from walkmesh geometry")
	fixTilefade := fs.Bool("fix-tilefade", false, "slice tile geometry for tilefade")
	tilefadeZ := fs.Float64("tilefade-z", defaultTilefadeZ, "Z height for tilefade slicing")
	stripDegen := fs.Bool("strip-degenerate", false, "remove zero-area faces")
	fixAnims := fs.Bool("fix-animations", false, "clamp negative/too-short animation lengths")
	fixTangents := fs.Bool("fix-tangents", false, "drop a mesh's tangents when any has zero length (drawn as white streaks), so they are computed from the geometry")
	fixRobeTurns := fs.Bool("fix-robe-turns", false, "put the orientation of a robe's nodes under torso_g, which the game does not draw on a worn robe, into their geometry")
	reparentChildren := fs.Bool("reparent-children", false, "reparent children of AABB/light nodes")
	wrapRoot := fs.Bool("wrap-root", false, "wrap non-dummy root nodes in a dummy parent")
	splitMultiEdge := fs.Bool("split-multiedge", false, "split faces at multiple edges")
	openMultiEdges := fs.Bool("open-multiedges", false, "binary models: set the stored face neighbours across edges shared by 3+ faces to none, so their shadows don't tear; writes the binary with nothing else changed (not with other repairs; for ASCII use --split-multiedge)")
	check := fs.Bool("check", false, "run the checks after the repairs and make their fixes (--include-checks picks which)")

	// Pivot sub-options
	pivotAllowSplit := fs.Bool("pivot-allow-split", defaultPivot.allowSplit, "allow mesh splitting when pivot search fails")
	pivotBelowZ0 := fs.String("pivot-below-z0", defaultPivot.belowZ0, "Z>=0 constraint: disallow, allow, slice")
	pivotMoveBad := fs.String("pivot-move-bad", defaultPivot.moveBad, "fallback placement: no, top, middle, bottom")
	pivotSmoothing := fs.String("pivot-smoothing", defaultPivot.smoothing, "smoothing group handling: use, protect, ignore")
	pivotMinFaces := fs.Int("pivot-min-faces", defaultPivot.minFaces, "minimum faces per split side")
	pivotSplitFirst := fs.String("pivot-split-first", defaultPivot.splitFirst, "split priority: convex, concave")

	// Transforms
	scaleFactor := fs.Float64("scale", 0, "scale all vertex positions")
	scaleX := fs.Float64("scale-x", 0, "scale X axis")
	scaleY := fs.Float64("scale-y", 0, "scale Y axis")
	scaleZ := fs.Float64("scale-z", 0, "scale Z axis")
	classification := fs.String("classification", "", "override classification (CHARACTER, DOOR, EFFECT, ITEM, TILE)")
	snapMode := fs.String("snap", "", "vertex snapping: binary, decimal, fine")
	renderOverride := fs.String("render", "", "force render flag: all, none")
	shadowOverride := fs.String("shadow", "", "force shadow flag: all, none")
	forceWhite := fs.Bool("force-white", false, "set ambient/diffuse to 1,1,1")
	mergeByBitmap := fs.Bool("merge-by-bitmap", false, "merge sibling trimeshes with same bitmap")
	cullInvisible := fs.Bool("cull-invisible", false, "convert invisible meshes to dummy")

	// Tile operations
	water := fs.Bool("water", false, "enable water processing")
	waterKey := fs.String("water-key", "", "water bitmap substring key")
	dynamicWater := fs.String("dynamic-water", "", "water animation mode: yes, no, wavy")
	waveHeight := fs.Float64("wave-height", 0, "wave animation height")
	rotateWater := fs.String("rotate-water", "", "set rotatetexture on water nodes: 0 or 1")
	retileWater := fs.String("retile-water", "", "retile water UVs: 1, 2, 3")
	foliage := fs.String("foliage", "", "foliage mode: tilefade, animate, de-animate, ignore")
	foliageKey := fs.String("foliage-key", "", "foliage bitmap substring key")
	splotch := fs.String("splotch", "", "splotch mode: animate")
	splotchKey := fs.String("splotch-key", "", "splotch bitmap substring key")
	rotateGround := fs.String("rotate-ground", "", "set rotatetexture on ground: 0 or 1")
	groundKey := fs.String("ground-key", "", "ground bitmap substring key")
	chamfer := fs.String("chamfer", "", "chamfer mode: add, delete")
	retileGround := fs.String("retile-ground", "", "retile ground UVs: 1, 2, 3")
	raiseLower := fs.String("raise-lower", "", "raise or lower tile: raise, lower")
	raiseAmount := fs.Float64("raise-amount", 0, "raise/lower amount")
	tilefadeUndo := fs.Bool("tilefade-undo", false, "undo tilefade slicing")

	// Mesh extras
	tvertSnap := fs.String("tvert-snap", "", "UV snap grid: 256, 512, 1024")
	placeableTransparency := fs.Bool("placeable-transparency", false, "enable placeable transparency processing")
	transparencyKey := fs.String("transparency-key", "", "transparency bitmap substring key")
	remapWalkmeshMaterial := fs.String("remap-walkmesh-material", "", "AABB material remap: FROM:TO")
	standardizeTexture0 := fs.Bool("standardize-texture0", false, "emit texture0 instead of bitmap in output")
	stripEEExtras := fs.Bool("strip-ee-extras", false, "remove wirecolor, specular, shininess from output")

	dryRun := fs.Bool("dry-run", false, "report what would be fixed without writing output")
	includeStr := fs.String("include-checks", "", "comma-separated check names to run")
	excludeStr := fs.String("exclude-checks", "", "comma-separated check names to skip")

	fs.BoolVar(fixAll, "a", false, "alias for --all")
	fs.BoolVar(dryRun, "n", false, "alias for --dry-run")

	var cf commonFlags
	cf.register(fs)
	keepLost := registerKeepLost(fs)

	fs.Usage = func() {
		fmt.Fprintf(os.Stderr, "Usage: cleanmodels repair [flags] <input>... [output]\n\n")
		fmt.Fprintf(os.Stderr, "Apply repairs and transformations to MDL models.\n\nGive several inputs (files or directories) and the last argument is the output directory.\nAn existing output file is not overwritten unless --overwrite is given.\n\n")
		fmt.Fprintf(os.Stderr, "Flags:\n")
		fs.PrintDefaults()
	}

	if err := parseArgs(fs, args); err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return exitOK
		}
		return exitUsage
	}
	if err := cf.validate(); err != nil {
		fmt.Fprintf(os.Stderr, "cleanmodels: %v\n", err)
		return exitUsage
	}
	pos := fs.Args()
	if len(pos) < 1 {
		fs.Usage()
		return exitUsage
	}

	inputs, outputPath, splitErr := splitInputs(pos, true)
	if splitErr != nil {
		fmt.Fprintf(os.Stderr, "cleanmodels: %v\n", splitErr)
		return exitUsage
	}

	opts := procOpts{
		check:    *check,
		checkFix: true,
		dryRun:   *dryRun,
		include:  parseNameSet(*includeStr),
		exclude:  parseNameSet(*excludeStr),
		repairOpts: repairOpts{
			scale:          float32(*scaleFactor),
			scaleX:         float32(*scaleX),
			scaleY:         float32(*scaleY),
			scaleZ:         float32(*scaleZ),
			classification: strings.ToUpper(*classification),
			snapMode:       *snapMode,
			renderOverride: *renderOverride,
			shadowOverride: *shadowOverride,
			forceWhite:     *forceWhite,
			mergeByBitmap:  *mergeByBitmap,
			cullInvisible:  *cullInvisible,
			pivot: pivotOpts{
				allowSplit: *pivotAllowSplit,
				belowZ0:    *pivotBelowZ0,
				moveBad:    *pivotMoveBad,
				smoothing:  *pivotSmoothing,
				minFaces:   *pivotMinFaces,
				splitFirst: *pivotSplitFirst,
			},
			tvertSnap:             *tvertSnap,
			placeableTransparency: *placeableTransparency,
			transparencyKey:       *transparencyKey,
			remapWalkmeshMaterial: *remapWalkmeshMaterial,
			tilefadeUndo:          *tilefadeUndo,
			standardizeTexture0:   *standardizeTexture0,
			stripEEExtras:         *stripEEExtras,
		},
		tileOpts: tileOpts{
			tilefadeZ:    float32(*tilefadeZ),
			water:        *water,
			waterKey:     *waterKey,
			dynamicWater: *dynamicWater,
			waveHeight:   *waveHeight,
			rotateWater:  *rotateWater,
			retileWater:  *retileWater,
			foliage:      *foliage,
			foliageKey:   *foliageKey,
			splotch:      *splotch,
			splotchKey:   *splotchKey,
			rotateGround: *rotateGround,
			groundKey:    *groundKey,
			chamfer:      *chamfer,
			retileGround: *retileGround,
			raiseLower:   *raiseLower,
			raiseAmount:  *raiseAmount,
		},
	}
	cf.apply(&opts)
	opts.force = *keepLost

	if *fixAll {
		setAllRepairs(&opts)
	} else {
		opts.fixPivots = *fixPivots
		opts.fixAABB = *fixAABB
		opts.fixTilefade = *fixTilefade
		opts.stripDegenerate = *stripDegen
		opts.fixAnimations = *fixAnims
		opts.fixTangents = *fixTangents
		opts.fixRobeTurns = *fixRobeTurns
		opts.reparentChildren = *reparentChildren
		opts.wrapRoot = *wrapRoot
		opts.splitMultiEdge = *splitMultiEdge
	}

	if *openMultiEdges {
		if opts.wantsRepairs() {
			fmt.Fprintf(os.Stderr, "cleanmodels: --open-multiedges patches the binary as it is and can't be combined with other repairs; run them separately\n")
			return exitUsage
		}
		opts.openMultiEdges = true
	}

	code := dispatchInputs(inputs, outputPath, opts)
	if outputPath == "" && !opts.dryRun && !opts.quiet && code != exitUsage {
		fmt.Fprint(os.Stderr, noOutputNote)
	}
	return code
}
