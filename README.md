# Tilia

[![License BSD3](https://img.shields.io/badge/license-BSD3-brightgreen.svg)](https://opensource.org/licenses/BSD-3-Clause)
[![Hackage](https://img.shields.io/hackage/v/tilia.svg?style=flat)](https://hackage.haskell.org/package/tilia)
[![Stackage Nightly](https://www.stackage.org/package/tilia/badge/nightly)](https://www.stackage.org/nightly/package/tilia)
[![Stackage LTS](https://www.stackage.org/package/tilia/badge/lts)](https://www.stackage.org/lts/package/tilia)

*In memory of Alexander Esgen [@amesgen](https://github.com/amesgen)*

* [Getting started](#getting-started)
* [Settings](#settings)
* [Excluding files](#excluding-files)
* [Formatting files outside project components](#formatting-files-outside-project-components)
* [Magic comments](#magic-comments)
* [Editor integration](#editor-integration)
* [Comparison with other formatters](#comparison-with-other-formatters)
* [Suggested setup per use-case](#suggested-setup-per-use-case)
* [Contribution](#contribution)
* [License](#license)

Tilia is a formatter for Haskell source code. Its primary design choices and
goals are:

* Use `ghc-lib-parser` for parsing.
* Let single vs multiline layout be influenced by the input.
* Admit as little configuration as possible.
* Ensure high-quality formatting of comments.
* Provide first-class support for CPP.
* Guarantee inference of operator fixity with absolute precision.
* Support automatic line wrapping controlled by a column limit setting
  without introducing any idempotence problems.
* Support literate Haskell in all its forms.

*If you are curious how Tilia works, see this [blog post][blog-post].*

[blog-post]: https://markkarpov.com/post/announcing-tilia

## Getting started

The two most useful commands are `inplace` and `check`:

```console
$ tilia inplace [TARGET...] # format files of the targets in place
$ tilia check   [TARGET...] # check that files of the targets are formatted
```

A target is a component or a file, and any number of targets may be given.
Without an explicit target it is assumed to be `all`. To be precise, the
kind of component we are talking about is exactly Cabal's notion of
component: libraries, foreign libraries, executables, test suites, and
benchmarks. For example, in the case of Tilia itself the valid choices are:

* `all`
* `tilia`, the package, which means every component of it
* `lib:tilia` or `tilia:lib:tilia`
* `exe:tilia` or `tilia:exe:tilia`
* `test:tests` or `tilia:test:tests`, or just `tests`
* `bench:bench` or `tilia:bench:bench`, or just `bench`

A target with the extension of a Haskell source file (`.hs`, `.lhs`,
`.hs-boot`, or `.hsig`) names that file, which is formatted with the
settings of the component it belongs to. A file that belongs to no component
causes Tilia to fail.

Tilia respects Cabal projects as defined by `cabal.project` files. It finds
the project by starting at the working directory and walking upwards for a
`tilia.toml`, a `cabal.project`, or a `.cabal` file. The nearest
`tilia.toml` or `cabal.project` settles it, and either wins over a `.cabal`
file that is nearer, so a package inside a multi-package repository resolves
to the repository. A directory with a `tilia.toml` and no Cabal files is a
project with no packages. It is worth pointing out that a package in the
tree that neither `packages` nor `optional-packages` names is not part of
the project and will not be visited. Within a package, only the modules a
component declares get formatted: its `exposed-modules`, `other-modules`,
`signatures`, and `main-is`, in every conditional branch, found under its
`hs-source-dirs` as `.hs`, `.lhs`, `.hs-boot`, or `.hsig` files. A
`Setup.hs` or `Setup.lhs` next to a package's `.cabal` file is formatted
too.

Since 0.3.0.0, Tilia does not run Cabal and does not need it installed. It
determines your dependencies directly from `.cabal` files, so that it also
knows the operators of a conditional dependency that is not enabled. A
dependency is taken at the version that is shipped with the compiler, if
available, and otherwise at the latest release on Hackage that its bounds
admit. Where there is no index yet, Tilia downloads it. The sources of the
dependencies Tilia reads are downloaded into the package cache of Cabal, so
Tilia and Cabal can share downloads.

Finally, here are some other flags that may be of interest:

* `--check-ast` performs an AST-equivalence check.
* `--check-idempotence` performs an idempotence check.
* `--debug-fixity` prints information that is useful for debugging
  formatting of operator chains.
* `--no-cache` neither reads from nor writes to the cache.
* `--no-downloads` downloads neither the index nor sources that are
  missing, and a file whose operators come from a dependency that could not
  be read is then declined.
* `--must-not-decline` turns declined files into failures.

## Settings

A project can change how Tilia formats it in a `tilia.toml` file in its
root. Here is an example that tweaks every available setting:

```toml
# Use indentation step 4.
indentation = 4
# Break what runs past column 100 rather than 80.
column-limit = 100
# Start each line of a broken list with its comma.
leading-commas = true
# Start each line of a broken type with its arrow.
leading-arrows = true
```

| Setting          | Values                 | Default |
| ---------------- | ---------------------- | ------- |
| `indentation`    | 2 or 4                 | 2       |
| `column-limit`   | a whole number above 0 | 80      |
| `leading-commas` | `true` or `false`      | `false` |
| `leading-arrows` | `true` or `false`      | `false` |

## Excluding files

You can tell Tilia to skip certain files and/or directories by listing them
in a `.tiliaignore` file, which Tilia reads the way Git reads `.gitignore`:

```gitignore
# Fixtures compiled by a separate driver
tests/shouldwork/
tests/shouldfail/

# Generated modules wherever they are, except one
*Generated.hs
!/src/Keep/Generated.hs
```

A `.tiliaignore` can be in the project root or in any directory below it,
and its patterns are relative to that directory. Everything `.gitignore`
offers works the same: the globs `*`, `?`, `[…]`, and `**`, a `/` at the
start or in the middle to anchor a pattern to its directory, a `/` at the
end to match directories only, `!` to re-include what an earlier pattern
excluded, `#` for comments, and `\` to escape any of these. As with Git, a
pattern in a deeper file wins over one above it, and a file whose directory
is excluded cannot be re-included.

## Formatting files outside project components

Tilia formats the modules a project's components declare. Other Haskell
files, such as a template that modules `#include`, examples, or scripts, can
be listed in an `[extra-formattable-files]` table of `tilia.toml`, each
pattern with where its files take their language, extensions, and
dependencies from:

```toml
[extra-formattable-files]
# Included by the modules of the test suite.
"test/Shared/Template.hs" = "test:spec"
# Built against the library.
"examples/*.hs" = "lib:demo"
# Cabal scripts, read as their {- cabal: … -} blocks say.
"scripts/*.hs" = "cabal-script"
# Stack scripts, read as their -- stack headers say.
"tools/*.hs" = "stack-script"
# Programs run with runghc, read with GHC's defaults.
"script/Gen*.hs" = "runghc-script"
# Markdown, whose haskell code blocks are formatted.
"README.md" = "lib:demo"
```

The patterns are written as in a `.tiliaignore`, relative to the project
root. A value is `cabal-script`, `stack-script`, `runghc-script`, or a
component, written as it would be on the command line, which has to name
exactly one of the project's components. A listed file is formatted with
what its component puts in force whenever that component, its package, or
`all` is selected. A script is selected by its filename or as part of `all`.
Where several patterns select a file, the last one wins. A Markdown file is
listed only by a pattern that explicitly includes a Markdown extension
(`.md` or `.markdown`), and its code blocks of the class `haskell`, except
those of the class `ignore`, are formatted together as one module.
`.tiliaignore` still has the last word on exclusion. Directories whose names
begin with a dot and `dist-newstyle` are not searched.

## Magic comments

The lines from a `{- TILIA_OFF -}` to the next `{- TILIA_ON -}` are left
exactly as written. Each of these magic comments can only be placed on a
line of its own between top-level declarations, and the code around them is
formatted as usual. A `{- TILIA_OFF -}` above all of a module's code, with
no `{- TILIA_ON -}` after it, leaves the whole module as written, whether or
not Tilia could format it. Tilia declines a module whose magic comments
stand anywhere else, or when the regions of code they encompass contain a
CPP directive.

Because Tilia respects grouping of declarations and can format CPP just like
ordinary Haskell, you normally should not need magic comments at all. They
are only useful for exceptional cases, e.g. if you deal with in-code tabular
data and want to preserve an arrangement such as this:

```haskell
{- TILIA_OFF -}
patterns =
    -- name          warp  weft  twist
    [ ("herringbone", [ 3,    2,    4 ])
    , ("houndstooth", [ 2,    3,    5 ])
    ]
{- TILIA_ON -}
```

## Editor integration

Tilia offers a dedicated command for editor integrations:

```console
$ tilia for-editor FILE < buffer.hs
```

It reads a module from standard input and formats it as if it were the
contents of `FILE` (a path): the project, the extensions in force, and the
dependencies are found by walking upwards from `FILE` rather than from the
working directory. `FILE` need not exist, but it has to be under the
`hs-source-dirs` of a component. The formatted module goes to standard
output. A module that is declined or excluded (see above) is returned
unchanged, and a failure exits with a non-zero status and prints nothing to
standard output, so an editor keeps its buffer as it is. The module is
always formatted as a whole; there is no formatting of a selected range.

For example, with [conform.nvim](https://github.com/stevearc/conform.nvim):

```lua
require("conform").setup({
  formatters = {
    tilia = { command = "tilia", args = { "for-editor", "$FILENAME" }, stdin = true },
  },
  formatters_by_ft = { haskell = { "tilia" } },
})
```

A program that would rather call Tilia as a library, such as a language
server plugin, can use `editorSession` and `formatBuffer` from
`Tilia.Editor`, which is what `for-editor` runs.

Tilia also has an HLS plugin. The most interesting feature of this plugin is
that it sources fixity info directly from the GHC session HLS already has.
In this mode of operation it is just as precise, but also significantly
faster because it does not need to work out fixities on its own.

## Comparison with other formatters

Tilia has been extensively tested on thousands of Hackage packages and
compared with other solutions. The [setup][hackage-scan] I use reguarly is:

* 5,000 Hackage packages for which a build plan could be found
* 80,187 modules in total
* 629 MB of Haskell source code

Which currently gives the following comparison for Tilia 0.3.2.0 vs Ormolu
0.9.0.0 vs Fourmolu 0.21.1.0:

| Metric                                      | Tilia   | Ormolu | Fourmolu |
|---------------------------------------------|--------:|-------:|---------:|
| Modules formatted                           | 99.43%  | 96.65% | 95.57%   |
| Modules declined                            | 0.53%   | —      | —        |
| Modules that resulted in an error           | 0.03%   | 2.76%  | 2.78%    |
| Modules broken (AST check failed)           | 0.00%   | 0.54%  | 1.31%    |
| Modules non-idempotent                      | 0.00%   | 0.05%  | 0.35%    |
| Modules with comment defects                | 0.02%   | 0.37%  | 0.41%    |

*For more information, see this [blog post][second-blog-post].*

[hackage-scan]: ./hackage-scan
[second-blog-post]: https://markkarpov.com/post/tilia-the-little-tree-that-grew

### Fourmolu

* Fourmolu formats operator chains by consulting a hardcoded library of
  operator fixities which it builds partly by running a rudimentary analysis
  over some hand-picked packages and partly by consuming a Hoogle dump. That
  hardcoded fixity library is built during development and then bundled into
  the executable. The library is necessarily both incomplete and prone to
  going out of date. Furthermore, Fourmolu does not automatically account
  for custom operators that occur in the code it is asked to format. For
  that you need to add `fixities` in `fourmolu.yaml` where you redeclare the
  fixities of your custom operators and any relevant re-exports. Tilia
  performs resolution of operator fixities automatically and needs no
  hand-holding.
* Fourmolu's CPP support is rudimentary. It splits the input file into
  sections that must be parseable on their own, then preserves CPP
  conditional blocks verbatim. First, the requirement for the sections to be
  parseable on their own is only sometimes satisfied—CPP directives tend to
  fall at arbitrary points in the code, which makes Fourmolu choke. Second,
  preserving CPP conditional blocks verbatim is not good enough. For
  example, if Fourmolu re-indents the surrounding code and the CPP
  conditional block stays as it was, the result is broken code. Tilia
  handles CPP as a first-class formattable object and is capable of
  formatting 99% of Hackage.
* Tilia formats literate Haskell in all styles, including Markdown, whereas
  Fourmolu does not support that feature.
* Fourmolu has a very different CLI focused on explicit file names, so that
  its users find themselves running invocations like `fourmolu -i $(git
  ls-files '*.hs' '*.hs-boot')`. Tilia understands both Cabal components and
  file names as explained above.
* Fourmolu can be asked to format regions in a file with `--start-line` and
  `--end-line` options. Tilia has no such functionality since it operates at
  a higher level (Cabal components or whole projects), which is aligned with
  the current trends in software development.
* Fourmolu is self-contained and makes no assumption about the system where
  it is run. Tilia reads the packages the compiler has installed and may
  download the index of Hackage and the sources of packages, unless
  downloads are ruled out with `--no-downloads`. Fourmolu does none of this,
  which may be an advantage in some situations.
* Fourmolu is much more configurable.
* With `respectful: true`, its default, Fourmolu keeps together any
  declarations written without an empty line between them unless one has a
  Haddock, so a function spanning several lines stays glued to a data
  declaration under it. With `respectful: false` it puts an empty line
  between every two, a run of fixity declarations included. Tilia takes the
  middle course: one-line declarations of one kind written together stay
  together, while a declaration spanning several lines or having a Haddock,
  and declarations of different kinds, get an empty line between them.
* Tilia implements a number of layout improvements over Fourmolu: e.g.
  recognizing `let`/`in` chains and printing them nicely instead of letting
  them “explode”.
* Tilia breaks excessively long lines automatically. This feature is always
  on and is not known to introduce any problems with idempotence, whereas
  Fourmolu warns that setting its `column-limit` option may break
  idempotence.
* Tilia separates third-party and first-party imports with a blank line.
  This is analogous to `import-grouping: by-scope`, except Tilia takes all
  packages in your `cabal.project` to be first-party, not only the current
  package that is being formatted.

## Suggested setup per use-case

### Local development

Have the compiler your project is built with on `PATH`, as you would to
build it, and nothing else needs setting up. Tilia works out the
dependencies and gets their sources as described above, and maintains its
cache in the user's cache directory: `~/.cache/tilia`, or
`%LOCALAPPDATA%\tilia` on Windows.

### CI

On GitHub Actions, [setup-tilia](https://github.com/mrkkrp/setup-tilia)
installs Tilia and maintains its caches automatically, keyed on the version
of Tilia and on your `.cabal` and `cabal.project` files:

```yaml
- uses: haskell-actions/setup@v2
  with:
    ghc-version: '9.14.2'
- uses: actions/checkout@v7
- uses: mrkkrp/setup-tilia@v8
- run: tilia check
```

Nothing has to be built before the check.

### Haskell.nix

[haskell.nix](https://github.com/ican-group/haskell.nix) builds each
component with every dependency already installed, so Tilia finds all it
needs in the interface files, and with `--no-downloads` it fetches nothing,
which a Nix sandbox would not allow anyway.

This makes a formatting check that runs as part of the build, before a
component is compiled, with no development shell to set up for it. Each
component is built from the whole package source, so each checks the
component it builds:

```nix
project = pkgs.haskell-nix.cabalProject {
  # ...
  modules = [{
    packages.my-package.components = {
      library.preBuild = tiliaCheck "lib:my-package";
      exes.my-exe.preBuild = tiliaCheck "exe:my-exe";
    };
  }];
};
tiliaCheck = target: ''
  ${tilia.packages.${system}.default}/bin/tilia check ${target} \
    --no-cache \
    --no-downloads \
    --must-not-decline
'';
```

Here `tilia` is this repository as a flake input. There is nowhere to keep a
cache between Nix builds, hence `--no-cache`, so every check reads the
interfaces again, which has been optimized to perform nearly as fast as a
cached run outside of Nix (a fraction of a second on a project the size of
Tilia).

## Contribution

Issues, bugs, and questions may be reported in [the GitHub issue tracker for
this project][issue-tracker].

Pull requests are also welcome, see [HACKING.md](./HACKING.md).

[issue-tracker]: https://github.com/mrkkrp/tilia/issues

## License

Copyright © 2026–present Mark Karpov

Distributed under the BSD 3-clause license.
