package main

import (
	"bytes"
	"fmt"
	"slices"
	"sort"
	"strings"

	"github.com/plenarius/cleanmodels/pkg/checks"
	"github.com/plenarius/cleanmodels/pkg/mdl"
)

// leftUndone is what check --fix found and did not repair, because the repair
// changes the model, and the command that makes those repairs.
type leftUndone struct {
	Repairs []string `json:"repairs"` // in words, or the name of the check that fixes it
	Command string   `json:"command"`

	flags, checks []string
}

func (u *leftUndone) String() string {
	return fmt.Sprintf("left alone, because the repair changes the model: %s; to make it: %s", strings.Join(u.Repairs, ", "), u.Command)
}

// changingRepairs are the repairs with a flag of their own that change the
// model. --fix-aabb rebuilds every tree, so it is tested by itself
// (findLeftUndone).
var changingRepairs = []struct {
	flag, what string
	set        func(*repairOpts)
}{
	{"--fix-pivots", "move the walkmesh pivot", func(o *repairOpts) { o.fixPivots = true }},
	{"--fix-tilefade", "split meshes for tilefade", func(o *repairOpts) { o.fixTilefade = true }},
	{"--strip-degenerate", "remove zero-area faces", func(o *repairOpts) { o.stripDegenerate = true }},
	{"--fix-animations", "change animation lengths", func(o *repairOpts) { o.fixAnimations = true }},
	{"--fix-tangents", "replace zero-length tangents", func(o *repairOpts) { o.fixTangents = true }},
	{"--fix-robe-turns", "turn robe geometry", func(o *repairOpts) { o.fixRobeTurns = true }},
	{"--reparent-children", "move children of walkmesh and light nodes", func(o *repairOpts) { o.reparentChildren = true }},
	{"--wrap-root", "wrap the root in a dummy", func(o *repairOpts) { o.wrapRoot = true }},
	{"--split-multiedge", "split edges shared by 3+ faces", func(o *repairOpts) { o.splitMultiEdge = true }},
	{fixAABBFlag, "rebuild a walkmesh tree that misses faces", nil},
}

const fixAABBFlag = "--fix-aabb"

// findLeftUndone tries every changing repair on a copy of the model, as the
// repair command would make it, and returns those that do something, or nil.
func findLeftUndone(model *mdl.Model, path, outputPath string, o procOpts) *leftUndone {
	u := &leftUndone{}
	all := procOpts{repairOpts: repairOpts{pivot: defaultPivot}, tileOpts: tileOpts{tilefadeZ: defaultTilefadeZ}}
	alone := all
	asWritten := modelText(model)
	for _, r := range changingRepairs {
		if r.set == nil {
			continue
		}
		try := alone
		r.set(&try.repairOpts)
		var res Result
		trial := model.Clone()
		applyRepairs(trial, try, &res)
		// Some repairs also report what they could not do.
		if len(res.Repairs) == 0 || bytes.Equal(asWritten, modelText(trial)) {
			continue
		}
		u.flags = append(u.flags, r.flag)
		r.set(&all.repairOpts)
	}
	for _, n := range model.Nodes {
		if mdl.AABBTreeMisses(n) > 0 {
			u.flags = append(u.flags, fixAABBFlag)
			all.fixAABB = true
			break
		}
	}

	// The checks' fixes, after those repairs, as repair --check runs them: a
	// repair above can leave a check nothing to fix.
	trial := model.Clone()
	applyRepairs(trial, all, &Result{})
	changing := map[string]bool{}
	fixable := map[string]bool{}
	for _, c := range checks.ListAll() {
		if c.Fixable && (len(o.include) == 0 || o.include[c.Name]) {
			fixable[c.Name] = true
			changing[c.Name] = !c.Safe
		}
	}
	if len(fixable) > 0 {
		done := map[string]bool{}
		for _, c := range runChecks(trial, path, o.unsafely(), fixable, o.exclude, true) {
			if c.Fixed && changing[c.Check] && !done[c.Check] {
				done[c.Check] = true
				u.checks = append(u.checks, c.Check)
			}
		}
	}
	if len(u.flags)+len(u.checks) == 0 {
		return nil
	}
	if o.dryRun {
		outputPath = ""
	}
	return u.finish([]string{path}, outputPath, false)
}

// unsafely is o without check --fix's restriction to the safe fixes.
func (o procOpts) unsafely() procOpts {
	o.safeFix = false
	return o
}

func modelText(m *mdl.Model) []byte {
	var b bytes.Buffer
	if err := mdl.Write(m, &b); err != nil {
		return nil
	}
	return b.Bytes()
}

// finish fills in the list and the command. With an output, the command
// repairs that in place, so the safe fixes just made are kept.
func (u *leftUndone) finish(inputs []string, output string, recursive bool) *leftUndone {
	for _, r := range changingRepairs {
		if slices.Contains(u.flags, r.flag) {
			u.Repairs = append(u.Repairs, r.what)
		}
	}
	u.Repairs = append(u.Repairs, u.checks...)
	args := append([]string{"cleanmodels", "repair"}, u.flags...)
	if len(u.checks) > 0 {
		args = append(args, "--check", "--include-checks", strings.Join(u.checks, ","))
	}
	if recursive {
		args = append(args, "--recursive")
	}
	if output != "" {
		args = append(args, quoteArg(output), quoteArg(output))
	} else {
		for _, in := range inputs {
			args = append(args, quoteArg(in))
		}
		args = append(args, "OUTPUT")
	}
	u.Command = strings.Join(args, " ")
	return u
}

// quoteArg quotes a path for the shell when it needs it.
func quoteArg(s string) string {
	if strings.ContainsAny(s, " \t&()'$;*?[]") {
		return `"` + s + `"`
	}
	return s
}

// undoneTotal gathers a batch's undone repairs into one line.
type undoneTotal struct {
	models        int
	flags, checks map[string]bool
}

func (t *undoneTotal) add(u *leftUndone) {
	if u == nil {
		return
	}
	if t.models++; t.models == 1 {
		t.flags, t.checks = map[string]bool{}, map[string]bool{}
	}
	for _, f := range u.flags {
		t.flags[f] = true
	}
	for _, c := range u.checks {
		t.checks[c] = true
	}
}

// line is the batch's line, or "" when nothing was left undone.
func (t *undoneTotal) line(inputs []string, output string, o procOpts) string {
	if t.models == 0 {
		return ""
	}
	if o.dryRun {
		output = ""
	}
	u := &leftUndone{flags: sortedNames(t.flags), checks: sortedNames(t.checks)}
	if len(inputs) > 3 {
		inputs = []string{"INPUT..."}
	}
	return fmt.Sprintf("%d %s: %s", t.models, pluralize(t.models, "model", "models"), u.finish(inputs, output, o.recursive))
}

func sortedNames(m map[string]bool) []string {
	out := make([]string, 0, len(m))
	for k := range m {
		out = append(out, k)
	}
	sort.Strings(out)
	return out
}
