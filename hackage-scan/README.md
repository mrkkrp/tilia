# The Hackage scan

* [The packages](#the-packages)
* [Running it](#running-it)
* [The record](#the-record)
* [How each formatter runs](#how-each-formatter-runs)
* [The categories](#the-categories)
* [Judging two runs](#judging-two-runs)
* [Reproductions](#reproductions)

The harness in this directory allows us to run a formatter over the modules
of 5,000 Hackage packages and inspect what happened to every module. A run
of Tilia can thus be compared against an existing checked-in record so that
no change can go unnoticed. This is the same principle as with the Hackage
corpus in the test suite, but at a different scale. The same packages can be
given to another revision of Tilia, to Fourmolu, or to Ormolu, and the
results are judged by an oracle.

## The packages

`packages` lists the packages, with exact versions, and the state of
Hackage's index they are taken at. They are a seeded random sample of the
packages whose latest release at that state was at most five years old,
leaving out packages that need `pkg-config` or a `Configure` build and
taking at most two of each generated family (`amazonka-`, `gogol-`,
`stratosphere-`).

## Running it

`scan.py` does everything, in the development shell:

```console
$ hackage-scan/scan.py fetch
$ hackage-scan/scan.py run
tilia-4eb5dbfa: 5000 of 5000
tilia-4eb5dbfa, the default settings: 79695 formatted, 436 declined, 48 error, 0 broken, 8 not-idempotent
tilia-4eb5dbfa, the alternative settings: 79689 formatted, 432 declined, 50 error, 1 broken, 15 not-idempotent
$ hackage-scan/scan.py compare tilia-4eb5dbfa
```

`fetch` gets the index at the index state and the packages with `cabal get`.
Everything a scan keeps is in `~/.cache/tilia/hackage-scan`, or in the
directory `--dir` names, which must be outside this repository: about 4 GB
for the index and the packages, and 6 GB for each run of Tilia.

`run` formats the packages with Tilia built from the working tree, and
names the run after the revision, as `tilia-4eb5dbfa` above, with
`-changed` where the working tree differs from it in what is built. The
other commands take a run by that name. Instead of the working tree, it
takes a revision of Tilia, a `tilia` binary, `fourmolu-VERSION` or
`ormolu-VERSION`, building what it needs:

```console
$ hackage-scan/scan.py run origin/master
$ hackage-scan/scan.py run ~/.local/bin/tilia --name installed
$ hackage-scan/scan.py run fourmolu-0.21.1.0
$ hackage-scan/scan.py run 6f0593ef --only containers-0.8.1 stock-0.1.0.2
$ hackage-scan/scan.py --jobs 8 run
```

`--name` names the run, `--only` gives it some of the packages, and
`--jobs`, before the command, says how many it formats at a time. An
interrupted run carries on where it stopped, and one given another formatter
under the same name starts over. A run of Tilia over every package takes
about 32 minutes with 16 jobs on 24 cores.

Tilia formats every package twice: with the default settings, and with the
alternative settings, Tilia's `alternativeSettings` in a `tilia.toml` of the
package's, which differ from the defaults in every one but the column limit.
Fourmolu and Ormolu run with their own defaults.

The formatters run with nothing on `PATH` but the base compiler and Cabal,
the flake's `scan-environment`, with a home of their own and a cache of each
run's own. What Tilia decides depends on the packages `ghc-pkg` sees, and
the development shell sees far more of them than a user's machine does.
Tilia reads the whole of the index, unlike Cabal, which honours the index
state, so `fetch` cuts the index at the index state.

## The record

`record` keeps what Tilia did with each module with the default settings:
its category and a digest of what it wrote, and `record'` the same with the
alternative settings. `compare RUN` compares a run with them and lists, for
each settings, each module whose category changed, each it wrote differently
and each that only one of the two has, and exits with 1 if there is any.
`compare RUN BASE` compares a run with another instead.

`--diff` prints how each of those modules was written by both, and `--page`
writes a page of them under each settings, with their inputs, to
`dist-newstyle/hackage-scan-comparison.html` or where it says. The page is
the one `compare-corpus.py` writes for the corpora, made by
`corpus-diff-viewer/view.py`, and opens in a browser as it is. Where the
base is the record, both run the recorded revision over the packages
involved.

`record RUN` overwrites both records with a run of a commit over every
package. Review the change to them like any other. Their time depends on the
machine and on what else it was doing, so it says no more than roughly how
long the run took.

## How each formatter runs

Each package is copied with a `cabal.project` of `packages: .` and
`allow-newer: all`, and every `.hs`, `.hs-boot` and `.hsig` file in it gets
two empty lines appended. A formatter ends what it writes with exactly one
newline, so the files that lose the padding are the ones it wrote, and the
rest go back as they were.

- Tilia runs `tilia inplace --check-ast --check-idempotence all` in the
  package, and then `tilia check --check-ast --check-idempotence all` over
  the result. Each has 2,400 seconds; a run past that fails as a whole.
  Releases before 0.3 ask Cabal for a build plan, and where there is none
  run again with `packages: .` alone.
- Fourmolu and Ormolu are given the modules the record says Tilia
  attempted: Tilia formats the modules the components of a package
  declare, which is what a build compiles, and the others format whatever
  they are given. Each runs `--mode inplace FILE` from the package's root,
  one process per module, with its defaults: its own checks on, the
  package's `.cabal` file read, and a configuration of the package's if it
  has one. Then it runs `--mode check FILE` over each module it wrote. The
  modules of a package share 2,400 seconds for each pass. Each process
  runs on one core (`+RTS -N1`), which changes nothing but the time. Given
  files, both exit with 100 or 102 whatever went wrong, so what went wrong
  is read from what they print for each.

## The categories

Every module falls into exactly one, the first that applies:

1. **error**: the formatter could not read the module or failed (parse
   errors, exceptions, time-outs, or its own comment check), and wrote
   nothing.
2. **declined**: it refused the module on purpose and left it as written.
   Only Tilia declines.
3. **broken**: the program it formatted differs from the input's, as its
   own check found (and wrote nothing) or as the oracle finds in what it
   wrote.
4. **not-idempotent**: formatting its output again changes it, or fails.
5. **formatted**: written, or already formatted, and passing every check.

## Judging two runs

`versus RUN OTHER` judges every module either run wrote with the oracle,
`oracle/`, and puts each module of the record in a category for both, over
the packages both runs formatted. It prints how many fall into each, their
causes, and the comment defects. The oracle reads a module's flags from its
component in the `.cabal` file, its conditionals settled for the run's
compiler on x86_64 Linux, with GHC's own flag reader.

- The program. The flags in force after the header pragmas must be the same.
  The imports must bring the same names into scope from each module, however
  they are merged or sorted, `hiding` lists included. The rest of the syntax
  tree, parsed by GHC's parser with Haddocks in it, must be the same up to
  what records only how something was written: positions, layout,
  punctuation, the spelling of literals, parentheses around constraints,
  Haddocks that say nothing, and the whitespace of Haddocks (Tilia's
  `syntaxDifference`, given everything but the imports).
- CPP. A configuration gives a value to everything the conditions of input
  and output ask about: whether a macro is defined, the version of a
  package, a number. Both modules are evaluated under every combination of
  values, up to 64, else under each value of each variable with the rest at
  their highest and at their lowest, so a formatter may restructure its
  conditionals as long as every configuration comes out the same. Where a
  configuration of the input does not parse, cpp expands the macros the
  module defines and the two are compared again, `__LINE__` held fixed. A
  configuration of the input that still does not parse is not judged.
- The comments. GHC's lexer reads the comments of every branch of input and
  output, and their lines are compared: delimiters, empty lines and runs of
  whitespace are normalised away, a Haddock's first line starts with its
  marker (`|` for both `|` and `^`), a marker a formatter escaped with a
  backslash reads as the marker, and header pragmas are left to the program
  check. Lines lost and gained are counted as a multiset; a lost line and a
  gained one alike enough, or one split in several, count as altered. Below
  the imports, where no formatter sorts anything, they must also come in the
  same order: ordinary comments among themselves and Haddocks among
  themselves, as written, since where a Haddock goes is up to what it
  documents, which the program check covers.

**broken** is split by how it was found: by the formatter's own check, with
nothing written; and by the oracle, in the code or in Haddocks alone. A
module the oracle cannot read (its input does not parse under the
component's flags in any configuration) is counted on what the formatter
itself reported.

## Reproductions

`repro RUN` reproduces a seeded sample of each category but formatted, and,
after `versus`, of each kind of comment defect, each in a package of the
module alone with its component's edition, extensions and dependencies, or
in a copy of its whole package where what it imports from its package
decides the outcome. The formatter runs there as the run ran it, with a
fresh cache, and the oracle judges what it writes. `--count` and `--seed`
choose the sample, and modules named as `PACKAGE/FILE` are reproduced as
well.
