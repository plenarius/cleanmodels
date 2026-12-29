package main

import (
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"os"

	"github.com/plenarius/cleanmodels/pkg/checks"
)

func cmdCheck(args []string) int {
	fs := flag.NewFlagSet("cleanmodels check", flag.ContinueOnError)
	fs.SetOutput(os.Stderr)

	fix := fs.Bool("fix", false, "make only the repairs that change nothing drawn, walked on or animated: rebuild a broken walkmesh tree, set render 0 on a mesh with no faces, move a node behind its parent. Others are reported with the repair command that makes them")
	includeStr := fs.String("include-checks", "", "comma-separated check names to run (exclusive)")
	excludeStr := fs.String("exclude-checks", "", "comma-separated check names to skip")
	dryRun := fs.Bool("dry-run", false, "report what would be fixed without writing output")
	listChecks := fs.Bool("list", false, "list all available checks as JSON and exit")

	fs.BoolVar(fix, "f", false, "alias for --fix")
	fs.BoolVar(dryRun, "n", false, "alias for --dry-run")

	var cf commonFlags
	cf.register(fs)
	keepLost := registerKeepLost(fs)

	fs.Usage = func() {
		fmt.Fprintf(os.Stderr, "Usage: cleanmodels check [flags] <input>...\n       cleanmodels check --fix [flags] <input> [output]\n\n")
		fmt.Fprintf(os.Stderr, "Run validation checks on MDL models. Any number of files and directories can be given;\ncheck never writes a file unless --fix is used, and then the last argument is the output.\n\n")
		fmt.Fprintf(os.Stderr, "Exit status: 0 no errors found, 1 a model has an error finding or could not be processed,\n2 wrong usage. A repair that --fix leaves undone does not change it.\n\n")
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

	if *listChecks {
		enc := json.NewEncoder(os.Stdout)
		enc.SetIndent("", "  ")
		if err := enc.Encode(checks.ListAll()); err != nil {
			fmt.Fprintf(os.Stderr, "cleanmodels: %v\n", err)
			return exitErrors
		}
		return exitOK
	}

	pos := fs.Args()
	if len(pos) < 1 {
		fs.Usage()
		return exitUsage
	}

	inputs, outputPath, splitErr := splitInputs(pos, *fix)
	if splitErr != nil {
		fmt.Fprintf(os.Stderr, "cleanmodels: %v\n", splitErr)
		return exitUsage
	}

	opts := procOpts{
		check:    true,
		checkFix: *fix,
		safeFix:  *fix,
		dryRun:   *dryRun,
		include:  parseNameSet(*includeStr),
		exclude:  parseNameSet(*excludeStr),
	}
	cf.apply(&opts)
	opts.force = *keepLost

	return dispatchInputs(inputs, outputPath, opts)
}
