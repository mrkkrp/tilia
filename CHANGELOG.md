## Unreleased

* Fixities are no longer read from the test suites, benchmarks and
  executables of dependencies. [PR 680].
* A run reads the project's configuration and the installed packages
  once, so `for-editor` answers a few milliseconds sooner. [PR 676].
* Braces written around the guards of a multi-way if are kept, so an
  operator or a `::` after them no longer joins the last guard. [PR 690].
* A chain of `let`s with `in` ending each line no longer comes out
  unparsable where its first `let` begins a statement. [PR 688].
* An or-pattern broken across lines between braces keeps its semicolons,
  so it no longer comes out as a constructor applied to its items.
  [PR 689].
* A type family equation written with an empty `forall.` is indented
  under it when it breaks, so a closed family with such an equation no
  longer comes out unparsable. [PR 687].
* With `leading-arrows`, the dot after the `forall` of a broken type
  family equation goes a step in from the `forall` rather than a column.
  [PR 687].
* With `leading-arrows`, the right-hand side of a type family equation
  broken after its `forall` goes a step in from the left-hand side rather
  than a column. [PR 687].
* The `forall` of a type or data family instance that breaks after it
  stays on the line of `type instance`, `data instance` or `type` rather
  than going on a line of its own. [PR 687].
* A cost centre, `{-# SCC … #-}`, broken after its pragma puts what it
  covers a step in from the line the pragma is on wherever it stands, so
  one around the scrutinee of a `case` in a `do` block no longer comes out
  unparsable. Under a pragma that begins its line, what it covers is now
  a step in rather than lined up with it. [PR 693].
* Tilia now formats `.lhs` (literate Haskell) modules in both styles (bird
  tracks and code blocks). Where formatting would move a run of prose the
  module fails with exit code 31. [Issue 685].
* A bracketed expression written in each branch of a conditional stays
  whole in each branch, so the conditional is no longer cut in two around
  its brackets. [PR 696].
* A conditional nested two deep in a conditional that comes out in two,
  as one going on past the bindings of a `let` does, is no longer written
  again as an empty copy of itself in the second. [PR 695].
* Where a conditional varies what brackets written outside it hold, the
  copy in each branch is broken past the column limit rather than held on
  one line, so formatting such a module twice no longer changes it.
  [PR 698].
* A lambda command whose patterns take several lines goes on the line
  after what it follows, as a lambda expression does, rather than staying
  beside it. [PR 700].
* `--debug-fixity` counts beside an import only the fixities its import
  list or hiding list lets in, rather than all its module exports, so
  `import Data.List (sort)` now shows `Data.List: 0 fixities`. [PR 699].
* The `tilia` executable is 2.8 MB (5%) smaller, as the names GHC writes
  into interface files as keys are kept as text. [PR 701].
* A primitive operation a module hands on by name from `GHC.Prim`, such
  as `+#`, now gets its fixity, so the modules that use it are no longer
  declined. [PR 701].
* A run reads the project's `tilia.toml` and `.tiliaignore` files before
  it looks at its targets, so an invalid `tilia.toml` is reported ahead of
  a target the project does not hold, and by `for-editor` even for a file
  that `.tiliaignore` excludes. [PR 705].
* Tilia now formats the files that no component declares as found in a
  `[extra-formattable-files]` table in `tilia.toml`. [Issue 635].
* The nearest directory above the working directory or a file that holds a
  `tilia.toml` is now taken as the project's root, as one that holds a
  `cabal.project` is, so a package with a `tilia.toml` of its own is
  formatted on its own, and a directory with a `tilia.toml` and no Cabal
  files is a project with no packages. [PR 697].
* Tilia now formats the `haskell` code blocks of the Markdown files that a
  `[extra-formattable-files]` table lists, and `.lhs` modules written in
  Markdown. [Issue 694].

[Issue 635]: https://github.com/mrkkrp/tilia/issues/635
[Issue 636]: https://github.com/mrkkrp/tilia/issues/636
[PR 676]: https://github.com/mrkkrp/tilia/pull/676
[PR 680]: https://github.com/mrkkrp/tilia/pull/680
[Issue 685]: https://github.com/mrkkrp/tilia/issues/685
[PR 687]: https://github.com/mrkkrp/tilia/pull/687
[PR 688]: https://github.com/mrkkrp/tilia/pull/688
[PR 689]: https://github.com/mrkkrp/tilia/pull/689
[PR 690]: https://github.com/mrkkrp/tilia/pull/690
[PR 693]: https://github.com/mrkkrp/tilia/pull/693
[Issue 694]: https://github.com/mrkkrp/tilia/issues/694
[PR 695]: https://github.com/mrkkrp/tilia/pull/695
[PR 696]: https://github.com/mrkkrp/tilia/pull/696
[PR 697]: https://github.com/mrkkrp/tilia/pull/697
[PR 698]: https://github.com/mrkkrp/tilia/pull/698
[PR 699]: https://github.com/mrkkrp/tilia/pull/699
[PR 700]: https://github.com/mrkkrp/tilia/pull/700
[PR 701]: https://github.com/mrkkrp/tilia/pull/701
[PR 705]: https://github.com/mrkkrp/tilia/pull/705

## Tilia 0.3.2.0

* A conditional whose branches differ only in an `UNPACK` or `NOUNPACK`
  pragma, or in the safety of a foreign import, is no longer written again
  as an empty copy of itself, one more on every run. A comment written
  next to such a pragma or safety now stays where it was written. [PR 662].
* Where no GHC is on the `PATH`, the `impl(ghc …)` conditions of a
  project's `.cabal` files are settled as GHC 9.14 would settle them,
  rather than leaving out both of their branches. The extensions, the
  language and the `cpp-options` set under them are now in force, so
  `r.field` with `OverloadedRecordDot` turned on there is no longer
  written `r . field`. [PR 663].
* Two imports of one module that a conditional in a third import's list
  stands between are folded into one import whose names are sorted at
  once, rather than on the next run, so formatting such a module twice no
  longer changes it. Two such imports hiding the same names no longer come
  out hiding each name twice. [PR 664].
* Formatting no longer takes time exponential in how deeply chains of
  operators nest on a line that runs past the column limit, such as a
  decoder written as one chain of `>>= \x ->`. In 0.3.1.0 such a module
  could take half a minute to format rather than a fraction of a second.
  [PR 665].
* A data, class or foreign declaration written on one line that a Haddock
  spreads over several lines is now laid out over several lines on the
  first pass rather than on the next. A class or GADT written on one line
  with a documented member no longer comes out unparsable. [PR 666].
* The lines of a block comment, or of a block Haddock, keep their
  indentation against each other when some of them are written left of
  its opening `{-`, as commented-out code often is; they used to come out
  all on one column. A `-}` on a line of its own keeps its place against
  the `{-`. [PR 667].
* An operator a module hands on as a member of a type, as in
  `module P (NonEmpty ((:|)))`, now takes its fixity from an import that
  names the type, such as `import Data.List.NonEmpty (NonEmpty ((:|)))`,
  rather than being declined where another import could not be read.
  [PR 668].
* A top-level `flags` field in `cabal.project`, its `.local` or a file it
  imports now sets the flags of the project's own packages and of its
  `source-repository-package` checkouts, as it does for `cabal`. The
  extensions and `cpp-options` set under such a flag are now in force, so
  `r.field` with `OverloadedRecordDot` turned on there is no longer
  written `r . field`. [PR 671].
* A file that `tilia inplace` fails to write in full, as on a full disk,
  is left as it was rather than cut short, and the reason given no longer
  names the file a second time. A file in a directory Tilia cannot write
  to is now reported as failed rather than written in place. [PR 671].
* A module whose header has GHC translate it with `-F` and `-pgmF`, as
  hspec-discover or hsx2hs do, and which does not parse as written is
  declined with a reason that names the program, rather than reported as
  a parse error. Under `--must-not-decline` it exits with 30. [PR 672].
* A module whose `#elif` chain covers every case without an `#else`, such as
  `#if __GLASGOW_HASKELL__ < 908` … `#elif __GLASGOW_HASKELL__ >= 908`, is
  no longer declined over the configuration that takes none of its branches,
  which no build takes. [PR 673].
* A `downloads` Cabal flag, on by default, can be turned off to build Tilia
  without `req` and the network stack under it. A build without it downloads
  nothing, as if every run had `--no-downloads`. [Issue 681].

[PR 662]: https://github.com/mrkkrp/tilia/pull/662
[PR 663]: https://github.com/mrkkrp/tilia/pull/663
[PR 664]: https://github.com/mrkkrp/tilia/pull/664
[PR 665]: https://github.com/mrkkrp/tilia/pull/665
[PR 666]: https://github.com/mrkkrp/tilia/pull/666
[PR 667]: https://github.com/mrkkrp/tilia/pull/667
[PR 668]: https://github.com/mrkkrp/tilia/pull/668
[PR 671]: https://github.com/mrkkrp/tilia/pull/671
[PR 672]: https://github.com/mrkkrp/tilia/pull/672
[PR 673]: https://github.com/mrkkrp/tilia/pull/673
[Issue 681]: https://github.com/mrkkrp/tilia/issues/681

## Tilia 0.3.1.0

* A block comment written right after a minus or the tick of a promoted
  name is no longer glued to what follows it: `- {- below zero -} reading`
  rather than `- {- below zero -}reading`. [PR 649].
* With `UnboxedTuples` or `UnboxedSums` on, an operator that begins with
  `#` keeps the space after an opening parenthesis but no longer the one
  before the closing parenthesis, which only `#` alone needs: `( #<| )` is
  written `( #<|)`. [PR 649].
* A Template Haskell quotation that holds a star, a fixity declaration or
  an abstract closed family is no longer spaced inside both of its
  brackets. A space goes only before a closing bracket its body would run
  into: `[d|infixl 6 +++ |]`. [PR 649].
* What stands before a `$`, or before an operator a block hangs from, is
  broken where its line would run past the column limit, and the operator
  then leads the next line, as any other operator does. It used to stay on
  one line however long it was. [Issue 648].
* A right-hand side, or the body of a case alternative or a lambda, whose
  chain of operators can neither hang nor trail beside the `=` or `->`
  within the column limit goes on the next line, rather than leaving the
  start of the chain beside it. [PR 651].
* The pattern of a case alternative, of a `\case` or `\cases` alternative
  and of a pattern binding is broken where it runs past the column limit,
  as the patterns of a function's equation are. It used to stay on one line
  however long it was. [PR 652].
* A `case` that hangs from an `=` or `->`, a guard's included, goes on the
  next line where its head would otherwise run past the column limit,
  rather than having its scrutinee broken. A chain of operators after the
  `=` or `->` of a guard now moves to the next line in the same way, as it
  already does in an equation without guards. [PR 652].
* A `let` that ends a guard is no longer put between braces where the
  guard's `=` or `->` was written after it on its line:
  `| let c' = toInteger c ->` stays as written. Braces are still added
  where the `=` or `->` was written on a later line. [PR 660].
* A line dominated by one fragment, such as a long string, a long name or
  the body of a quasi-quotation, taking 70% of the column limit or more, is
  no longer broken, however far it runs past the limit: breaking it would
  leave the fragment as wide on a line of its own. A chain such as `it "…" $
  do` whose description takes up most of the line stays on one. [PR 661].

[Issue 648]: https://github.com/mrkkrp/tilia/issues/648
[PR 649]: https://github.com/mrkkrp/tilia/pull/649
[PR 651]: https://github.com/mrkkrp/tilia/pull/651
[PR 652]: https://github.com/mrkkrp/tilia/pull/652
[PR 660]: https://github.com/mrkkrp/tilia/pull/660
[PR 661]: https://github.com/mrkkrp/tilia/pull/661

## Tilia 0.3.0.0

* Tilia no longer runs `cabal` and no longer needs it installed. It works
  out what the project depends on from its `.cabal` files, the packages
  installed with the compiler, and the Hackage index. Tilia now performs its
  own downloads, but it shares Cabal's index and package cache, so a
  download made by one tool serves the other. Stack projects can be
  formatted seamlessly and efficiently even if Cabal cannot solve a build
  plan for them. [PR 624].
* Every dependency is read, even those that are conditional and not enabled.
  An operator imported behind a flag that is off, or for another platform or
  compiler, is laid out by the fixity its package declares rather than as
  one whose fixity is unknown. [PR 624].
* `--build-plan` is removed since its only purpose was to allow running
  Tilia without Cabal. [PR 624].
* `tilia inplace` and `tilia check` take any number of targets, and a target
  may name a file: an argument with the extension of a Haskell source file
  is formatted with the settings of the component it belongs to. [PR 629].
* A `{- TILIA_OFF -}` below the pragmas of a module with neither a header
  nor imports is honoured, as it is below a header, rather than declined.
  [PR 632].
* This version of Tilia builds with both `Cabal-syntax-3.16` and
  `Cabal-syntax-3.18`. [PR 645].

[PR 624]: https://github.com/mrkkrp/tilia/pull/624
[PR 629]: https://github.com/mrkkrp/tilia/pull/629
[PR 632]: https://github.com/mrkkrp/tilia/pull/632
[PR 645]: https://github.com/mrkkrp/tilia/pull/645

## Tilia 0.2.0.1

* Interface files of GHC 9.8 and older are read with the namespace of
  every name, as newer ones are, so an operator reached through one is no
  longer declined. [PR 619](https://github.com/mrkkrp/tilia/pull/619).
* A dependency's import of a module only the project's own libraries
  hold is read from them, so the operators it brings in are no longer
  declined. [PR 620](https://github.com/mrkkrp/tilia/pull/620).

## Tilia 0.2.0.0

### Settings

* A project can change how Tilia formats it in a `tilia.toml` file in its
  root. [Issue 346], [PR 425].
* A construct written on one line that runs past the column limit is broken
  over several lines where possible. The limit is 80 unless `column-limit`
  sets another, as in `column-limit = 100`. [Issue 309], [issue 346].
* With `indentation = 4`, each level of nesting is indented by 4 columns
  rather than two, and 2 and 4 are the only values it takes. [PR 398].
* With `leading-commas = true` every construct that separates its parts with
  commas puts each comma at the start of a line when broken. A record
  field's Haddock then goes under it as `-- ^`, and the section headings and
  the Haddocks among the items of an export list line up with the items.
  [Issue 353].
* With `leading-arrows = true`, a type broken over several lines puts each
  `::`, `=>` and `->` in it, and the `.` of a `forall`, at the start of a
  line, and an argument's Haddock goes under it as `-- ^`. [Issue 380].

### Turning formatting off

* Formatting can be turned off by placing `{- TILIA_OFF -}` and `{-
  TILIA_ON -}` around code regions that should not be formatted.
  [Issue 310].

### Layout

* One-line top-level declarations of one kind written together stay
  together, and so do pragmas written together. [Issue 284], [issue 347].
* A pragma stays next to the declaration it names, and a signature next to
  its binding across a directive. [PR 390], [PR 393], [PR 476], [PR 501].
* Where `UnicodeSyntax` is in force, symbols that have Unicode forms come
  out in them. [Issue 350].
* A context of one constraint written on one line loses the parentheses it
  does not need. [PR 493].
* A `where` written after a class, an instance or a GADT declaration with
  nothing under it stays. [Issue 517].
* A block of an expression, such as a `do`, a `case` or a `let`, written
  between braces keeps them, and one written without them gets none.
  [Issue 447], [PR 494], [PR 502], [PR 520], [PR 524].
* More of what is written beside an `=`, a `<-` or a keyword stays there, in
  type synonyms, rules, type family equations, data declarations, pattern
  synonyms, GADT signatures and implicit parameter bindings. [PR 428],
  [PR 460], [PR 464], [PR 465], [PR 470], [PR 474], [PR 495], [PR 497].
* Pragmas come out more evenly: `DEPRECATED` and `WARNING` line up with what
  they are on, `MINIMAL` alternatives one under another, `CTYPE` in
  capitals, options one space apart, and header pragmas sorted where their
  order does not matter. [Issue 415], [issue 417], [PR 428], [issue 431],
  [issue 434], [issue 453], [PR 541].
* `NOINLINE` pragmas, `SPECIALISE NOINLINE` among them, keep the spelling
  they are written with, `NOINLINE` or `NOTINLINE`. [PR 590].
* Header pragmas that name an edition keep the order they were written in,
  an options pragma naming one with `-X` among them, since GHC compiles a
  module under the edition named last. [PR 590].
* In arrow notation, a chain of commands is laid out as a chain of
  expressions is. [PR 422], [PR 428].
* The body of a lambda or an alternative whose patterns span several lines
  goes one step in from where they begin, and an instance head broken after
  `instance` puts its `where` on a line of its own. [PR 469], [PR 575].
* A record that is a data declaration's only constructor is laid out as one
  of several is: lined up after an `=` that begins a line, with its braces
  one step in from it. [PR 581].
* In a chain of operators broken over lines, a tighter chain written first
  puts its operators a step further in than the looser ones after it where
  a tighter chain follows one of them, as that chain does, unless a block
  leads it. [PR 588].
* A block after `$!`, `seq` or any other operator of fixity `infixr 0`
  begins on the line of the equation, as one after `$` does. [PR 591].
* Several layouts that did not parse, or that GHC read as another program,
  are no longer printed. [PR 428], [PR 522], [PR 548], [PR 549],
  [PR 591], [PR 597].

### Imports

* Imports of a project's own modules come after the others, as a group of
  their own. [Issue 349].
* `import safe` parses wherever a Safe Haskell mode is in force. [PR 556].
* An import that a conditional continues is folded with no other import of
  its module and sorts the same in every configuration, rather than being
  copied into each branch. [PR 606].
* A comment written above, beside or under an import folded into another
  stays with the import it is folded into, and a `#define` written between
  the two formats in one pass. [PR 606].

### Comments

* Comments stay where they were written in many more places: inside `()`,
  after an opening bracket, around a context's parentheses and a `deriving`
  clause, after commas and operators that end a line, under constructors
  and fields, and under the last declaration of a module. [PR 364],
  [PR 386], [Issue 443], [PR 462], [PR 499], [PR 550], [PR 552], [PR 555],
  [PR 567], [PR 568], [issue 570], [PR 573].
* Haddocks on constructors, fields and arguments come out right in one pass,
  and a Haddock no longer runs into the one above it. [Issue 407],
  [PR 424], [PR 461], [PR 548].
* A divider, a comment of three dashes or more and nothing else, stays
  right above a Haddock and right under a module's Haddock rather than
  being held off it by an empty line. [PR 596].
* A comment no longer runs into a Haddock moved right above it, and is held
  off a Haddock by an empty line only where the two come out next to each
  other. [PR 604].
* A remark no longer comes out after a block comment written after it on
  its line. [PR 608].
* An empty line written under a short line, such as a `do` or a `let` on a
  line of its own, a closing bracket or the end of a quasi-quotation, stays
  above the comment or the binding under it. [PR 615].

### Conditional compilation

* Where the branches of a conditional each write their own version of part
  of a construct, each branch keeps what it needs to parse. [PR 388],
  [PR 463], [PR 472], [PR 505], [PR 523], [PR 525], [PR 527], [PR 554],
  [PR 567], [PR 575].
* A comma, an operator or an `=` that every configuration has no longer
  stands alone on a line next to a conditional: it goes into each branch
  with what it joins, or at the end of the line before. [PR 579].
* A class or an instance keeps its head outside the conditionals its
  members or its `where` are behind, and each conditional where it was
  written. [PR 506], [PR 508], [issue 517], [issue 518], [issue 519].
* A record constructor that every configuration has stays outside a
  conditional adding constructors after it. [PR 581].
* An operator and its operand behind a conditional with another argument
  after them no longer leave an empty conditional, one more each time the
  module is formatted. [PR 582].
* A macro use ending a block above a comment stays in the block, and a
  directive written above a leading bar or comma stays above it. [PR 593].
* A conditional that switches an extension no longer changes the program in
  its other configurations. [PR 436], [PR 468], [PR 498], [PR 526].
* Conditionals asking one question in different spellings, or about the
  operating system or the architecture, no longer have a module declined.
  [PR 467], [PR 556].
* A conditional some of whose branches the answer to a pragma's
  conditional rules out, such as `#if defined(A)` / `#elif defined(C)`
  beside a pragma behind `#if defined(A) || defined(B)`, no longer has a
  module declined. [PR 612].
* Macros, lines joined with a backslash and lines of comments that look
  like directives are read as cpp reads them. [PR 521], [PR 531], [PR 547].
* Comments and empty lines around conditionals stay where they were
  written, and a conditional around a pragma stays whole. [PR 436],
  [PR 475], [PR 507], [PR 546], [PR 548], [PR 550], [PR 557].
* A module that cpp would read otherwise than Tilia does is declined.
  [PR 536], [PR 539], [PR 546], [PR 548].
* A module with many conditionals in one construct is no longer refused as
  having too many configurations. [PR 436], [PR 477].

### Operators and fixities

* Fixities are read from literate modules, from Haskell files a module
  includes, under the names `mixins` give, and from the package a
  package-qualified import names. [PR 551], [PR 574].
* Import lists are read as GHC reads them: a `T (..)` by namespace, a type
  synonym's `(..)` as naming the synonym alone, and a name listed on its own
  as coming from that import. [PR 551], [PR 572].
* An operator whose fixity cannot be settled for certain has the module
  declined, rather than being formatted as `infixl 9`. [PR 423], [PR 574].
* Fixities are read only from installed packages whose name and version
  the build plan has, and a dependency's imports from its own package and
  the plan's, never from the project's own modules, such as a `Prelude`
  of its own. [PR 592].
* A `module X` export hands on the operators of a module imported
  qualified as `X` that another import of it brings in unqualified, as GHC
  does, rather than leaving them as `infixl 9`. [PR 605].
* A conditional on a macro that a component's `cpp-options` define is
  settled by the flags the build plan gives, a macro they define only under
  a condition the plan rules out being undefined. An imported module is
  read only in the branches a build takes, and an operator of a branch no
  build takes is no longer declined where its import cannot be read.
  [PR 618].
* Fixities are read from a module as cpp expands the macros it defines, so
  one that stands for declarations or for a precedence no longer leaves the
  module unread. [PR 618].

### Projects and tools

* A flag takes the value the build plan gives it, and the packages
  `cabal.project.local` adds belong to the project. [PR 391], [PR 392].
* A build plan solved for another compiler, or naming a package that has
  moved, is solved again. [PR 423].
* `--check-ast` reads a module that uses CPP as cpp hands it to GHC, and no
  longer reports two harmless changes to Haddocks. [PR 531], [PR 556].
* `--check-ast` no longer reports a comment beside the `where` of a module
  header as lost or gained where the module has no imports. [PR 590].
* Each kind of failure exits with a code of its own, so every code but 2,
  3 and 6 has changed since 0.1.4.0. A program that formatting changed now
  exits with 27, formatting that is not idempotent with 28, and an
  exception with 29. [PR 372], [PR 425], [PR 536].
* A mistyped flag or command exits with 64, as a target that names no
  component does, rather than with 1, which `check` exits with where a
  file would change. A project whose `cabal.project` or `.cabal` files
  cannot be read exits with 4 from every command, rather than with 64 from
  `check` and `inplace`. [PR 595].
* An entry of `packages` or `optional-packages` written as a Haskell
  string, as in `"my dir"`, is read as Cabal reads it, rather than as a
  name with the quotes in it, which named no directory. [PR 595].
* `for-editor` prints a module that `.tiliaignore` excludes as it was read
  before it sets the project up, so the module comes back even where the
  project has no build plan or its `tilia.toml` cannot be used. [PR 595].
* A `.cabal` file that cannot be read or does not parse, such as a fixture
  of a test, no longer hides the package that declares a module under it.
  [PR 595].
* What Tilia lists about a target that names no component, or about a file
  that does not parse, is indented under what it says, as was meant.
  [PR 595].
* `check` and `inplace` run from a directory inside the project name each
  file relative to the project's root, in diffs and in what they say about
  it, as `git diff` does, so that `git apply` takes a diff there, rather
  than naming a file outside the directory by its absolute path. [PR 595].

### Performance

* Modules with many Haddocks or long chains of operators format in time
  linear in their length. [PR 421], [PR 422].
* Modules with conditionals format faster. [PR 436], [PR 477], [PR 530].
* Dependencies full of conditionals are read faster, and `--check-ast` uses
  several cores. [PR 423], [PR 457].

[Issue 284]: https://github.com/mrkkrp/tilia/issues/284
[Issue 309]: https://github.com/mrkkrp/tilia/issues/309
[Issue 310]: https://github.com/mrkkrp/tilia/issues/310
[Issue 346]: https://github.com/mrkkrp/tilia/issues/346
[Issue 347]: https://github.com/mrkkrp/tilia/issues/347
[Issue 349]: https://github.com/mrkkrp/tilia/issues/349
[Issue 350]: https://github.com/mrkkrp/tilia/issues/350
[Issue 353]: https://github.com/mrkkrp/tilia/issues/353
[PR 364]: https://github.com/mrkkrp/tilia/pull/364
[PR 372]: https://github.com/mrkkrp/tilia/pull/372
[Issue 380]: https://github.com/mrkkrp/tilia/issues/380
[PR 386]: https://github.com/mrkkrp/tilia/pull/386
[PR 388]: https://github.com/mrkkrp/tilia/pull/388
[PR 390]: https://github.com/mrkkrp/tilia/pull/390
[PR 391]: https://github.com/mrkkrp/tilia/pull/391
[PR 392]: https://github.com/mrkkrp/tilia/pull/392
[PR 393]: https://github.com/mrkkrp/tilia/pull/393
[PR 398]: https://github.com/mrkkrp/tilia/pull/398
[Issue 407]: https://github.com/mrkkrp/tilia/issues/407
[Issue 415]: https://github.com/mrkkrp/tilia/issues/415
[Issue 417]: https://github.com/mrkkrp/tilia/issues/417
[PR 421]: https://github.com/mrkkrp/tilia/pull/421
[PR 422]: https://github.com/mrkkrp/tilia/pull/422
[PR 423]: https://github.com/mrkkrp/tilia/pull/423
[PR 424]: https://github.com/mrkkrp/tilia/pull/424
[PR 425]: https://github.com/mrkkrp/tilia/pull/425
[PR 428]: https://github.com/mrkkrp/tilia/pull/428
[Issue 431]: https://github.com/mrkkrp/tilia/issues/431
[Issue 434]: https://github.com/mrkkrp/tilia/issues/434
[PR 436]: https://github.com/mrkkrp/tilia/pull/436
[Issue 443]: https://github.com/mrkkrp/tilia/issues/443
[Issue 447]: https://github.com/mrkkrp/tilia/issues/447
[Issue 453]: https://github.com/mrkkrp/tilia/issues/453
[PR 457]: https://github.com/mrkkrp/tilia/pull/457
[PR 460]: https://github.com/mrkkrp/tilia/pull/460
[PR 461]: https://github.com/mrkkrp/tilia/pull/461
[PR 462]: https://github.com/mrkkrp/tilia/pull/462
[PR 463]: https://github.com/mrkkrp/tilia/pull/463
[PR 464]: https://github.com/mrkkrp/tilia/pull/464
[PR 465]: https://github.com/mrkkrp/tilia/pull/465
[PR 467]: https://github.com/mrkkrp/tilia/pull/467
[PR 468]: https://github.com/mrkkrp/tilia/pull/468
[PR 469]: https://github.com/mrkkrp/tilia/pull/469
[PR 470]: https://github.com/mrkkrp/tilia/pull/470
[PR 472]: https://github.com/mrkkrp/tilia/pull/472
[PR 474]: https://github.com/mrkkrp/tilia/pull/474
[PR 475]: https://github.com/mrkkrp/tilia/pull/475
[PR 476]: https://github.com/mrkkrp/tilia/pull/476
[PR 477]: https://github.com/mrkkrp/tilia/pull/477
[PR 493]: https://github.com/mrkkrp/tilia/pull/493
[PR 494]: https://github.com/mrkkrp/tilia/pull/494
[PR 495]: https://github.com/mrkkrp/tilia/pull/495
[PR 497]: https://github.com/mrkkrp/tilia/pull/497
[PR 498]: https://github.com/mrkkrp/tilia/pull/498
[PR 499]: https://github.com/mrkkrp/tilia/pull/499
[PR 501]: https://github.com/mrkkrp/tilia/pull/501
[PR 502]: https://github.com/mrkkrp/tilia/pull/502
[PR 505]: https://github.com/mrkkrp/tilia/pull/505
[PR 506]: https://github.com/mrkkrp/tilia/pull/506
[PR 507]: https://github.com/mrkkrp/tilia/pull/507
[PR 508]: https://github.com/mrkkrp/tilia/pull/508
[Issue 517]: https://github.com/mrkkrp/tilia/issues/517
[Issue 518]: https://github.com/mrkkrp/tilia/issues/518
[Issue 519]: https://github.com/mrkkrp/tilia/issues/519
[PR 520]: https://github.com/mrkkrp/tilia/pull/520
[PR 521]: https://github.com/mrkkrp/tilia/pull/521
[PR 522]: https://github.com/mrkkrp/tilia/pull/522
[PR 523]: https://github.com/mrkkrp/tilia/pull/523
[PR 524]: https://github.com/mrkkrp/tilia/pull/524
[PR 525]: https://github.com/mrkkrp/tilia/pull/525
[PR 526]: https://github.com/mrkkrp/tilia/pull/526
[PR 527]: https://github.com/mrkkrp/tilia/pull/527
[PR 530]: https://github.com/mrkkrp/tilia/pull/530
[PR 531]: https://github.com/mrkkrp/tilia/pull/531
[PR 536]: https://github.com/mrkkrp/tilia/pull/536
[PR 539]: https://github.com/mrkkrp/tilia/pull/539
[PR 541]: https://github.com/mrkkrp/tilia/pull/541
[PR 546]: https://github.com/mrkkrp/tilia/pull/546
[PR 547]: https://github.com/mrkkrp/tilia/pull/547
[PR 548]: https://github.com/mrkkrp/tilia/pull/548
[PR 549]: https://github.com/mrkkrp/tilia/pull/549
[PR 550]: https://github.com/mrkkrp/tilia/pull/550
[PR 551]: https://github.com/mrkkrp/tilia/pull/551
[PR 552]: https://github.com/mrkkrp/tilia/pull/552
[PR 554]: https://github.com/mrkkrp/tilia/pull/554
[PR 555]: https://github.com/mrkkrp/tilia/pull/555
[PR 556]: https://github.com/mrkkrp/tilia/pull/556
[PR 557]: https://github.com/mrkkrp/tilia/pull/557
[PR 567]: https://github.com/mrkkrp/tilia/pull/567
[PR 568]: https://github.com/mrkkrp/tilia/pull/568
[Issue 570]: https://github.com/mrkkrp/tilia/issues/570
[PR 572]: https://github.com/mrkkrp/tilia/pull/572
[PR 573]: https://github.com/mrkkrp/tilia/pull/573
[PR 574]: https://github.com/mrkkrp/tilia/pull/574
[PR 575]: https://github.com/mrkkrp/tilia/pull/575
[PR 579]: https://github.com/mrkkrp/tilia/pull/579
[PR 581]: https://github.com/mrkkrp/tilia/pull/581
[PR 582]: https://github.com/mrkkrp/tilia/pull/582
[PR 588]: https://github.com/mrkkrp/tilia/pull/588
[PR 590]: https://github.com/mrkkrp/tilia/pull/590
[PR 591]: https://github.com/mrkkrp/tilia/pull/591
[PR 592]: https://github.com/mrkkrp/tilia/pull/592
[PR 593]: https://github.com/mrkkrp/tilia/pull/593
[PR 595]: https://github.com/mrkkrp/tilia/pull/595
[PR 596]: https://github.com/mrkkrp/tilia/pull/596
[PR 597]: https://github.com/mrkkrp/tilia/pull/597
[PR 604]: https://github.com/mrkkrp/tilia/pull/604
[PR 605]: https://github.com/mrkkrp/tilia/pull/605
[PR 606]: https://github.com/mrkkrp/tilia/pull/606
[PR 608]: https://github.com/mrkkrp/tilia/pull/608
[PR 612]: https://github.com/mrkkrp/tilia/pull/612
[PR 615]: https://github.com/mrkkrp/tilia/pull/615
[PR 618]: https://github.com/mrkkrp/tilia/pull/618

## Tilia 0.1.4.0

* An import is resolved first among the modules of the importing file's own
  component, as GHC resolves it, so a test suite's own `Utils` gives its
  operators their fixities rather than a library's `Utils`, and a module
  another component holds no longer stands in for a dependency's module of
  that name. [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A pattern synonym bundled with a type in an export list, as in
  `T (E, (:<))`, keeps its fixity, and `T (.., P)` exports every constructor
  of `T` with its fixity, rather than the modules importing them taking
  these operators for `infixl 9`.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* Two runs storing one answer in the cache at once no longer leave it
  holding part of the answer, or none, which a later run could take for a
  module declaring fewer fixities, or none.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A `cabal.project` that takes its `packages` from a file it imports with
  `import:`, directly or through further imports, has those packages
  formatted, as `cabal` builds them, rather than being reported as naming no
  packages, and an edit to an imported file makes the build plan stale, as
  it does for `cabal`. An import from a URL is passed over.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* An entry of the `packages` field of a `cabal.project` written with `**`,
  as `**/*.cabal`, or with more than one `*` in a name, as `pkgs/*-*`, finds
  the packages it finds for `cabal`, rather than none.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* `inplace` counts a file it cannot write, such as a read-only one, among
  the failed files, says why, and goes on with the rest, printing its
  summary and exiting with a code of its own, 20, rather than stopping at
  that file with exit code 1, which `check` uses for a file that would
  change. [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A dependency's module is read only from its path under one of the
  package's source directories, rather than from any file in its tarball
  whose path ends the same way, which could be another module's, and a
  source directory written as `src/` or `./src` is found.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* `cabal path`, which tells where `cabal` keeps the sources it downloads,
  runs in the project's directory rather than in the one Tilia runs in, so a
  `remote-repo-cache` set in the project's `cabal.project` is found, as when
  `for-editor` formats a file from outside its project, and what it says is
  remembered for that project alone.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* An operator in a type takes the fixity of the type of its name where one
  may be in scope, and that of a promoted constructor only where none can
  be, while one written with a tick, as in `':+:`, takes the constructor's.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* The constructors of a data instance exported with their family, as in
  `F (..)`, keep their fixities.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* An operator that one CPP configuration of a module declares a fixity for
  and another exports without one is left unsettled, rather than taken to
  have the declared fixity in every configuration.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* `--check-ast` no longer reports a comment as gained where it is written
  under the last import or the `module` line, further left than the comment
  at the end of that line, and goes with the code after it.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* The diffs `check` prints apply with `git apply` and `patch`: a hunk at the
  end of a file no longer shows an empty line after the last one, a file
  without a newline at its end gets `\ No newline at end of file`, and
  carriage returns are kept, so a file whose formatting changes only its
  line endings gets a diff headed with its name.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* Only the comment Stack reads its options from, the one at the margin of
  the first line, or of the line under the `#!` line, whose first word is
  `stack`, is taken for a Stack script header, so a comment such as
  `-- stacks of disks` at the top of a module stays an ordinary one rather
  than being split from its next line by an empty one.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A Haddock written between `{-` and `-}` that documents nothing has only
  the trigger of its first line escaped, rather than a backslash also being
  put before anything on its other lines that looks like a trigger.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* The lines of a block comment keep their columns against its first line
  where tabs indent them, a tab counting up to the next multiple of eight as
  GHC counts it, rather than losing or keeping a character of indentation
  for each character before the comment.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* Foreign libraries are formatted like other components: `check` and
  `inplace` take their modules, `for-editor` settles a module's extensions
  from the one that holds it, and `flib:NAME` selects one. A target may name
  its kind in any of the spellings `cabal` takes, as `library:`,
  `foreign-library:`, `executable:`, `test-suite:` or `tst:`, in any case.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* Packages are found in a package database, and their interfaces read, where
  the database or an import directory has a path holding a space, a comma or
  a character outside ASCII, which `ghc-pkg` writes quoted and escaped.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* On Windows, an absolute entry of the `packages` field of a `cabal.project`
  written with forward slashes, as `C:/proj/lib`, is looked for where it
  points rather than under the working directory of its drive, and an entry
  written with backslashes can hold a glob.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* With a compiler whose interfaces are read through `ghc --show-iface`, one
  outside GHC 9.10 to 9.14, a constructor named after its type, such as
  `:*:`, gets its fixity rather than none.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A module whose quasi-quotation holds `{-# LINE` or `{-# COLUMN` as text is
  formatted rather than declined as one using those pragmas.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* Formatting a line with comments at its end takes time linear in the line's
  length rather than quadratic: a line of 64,000 characters with 20 block
  comments after it took 17.7 seconds to format, and takes 0.3.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A dependency's source that stays missing with no download to blame, such
  as one of a package the compiler already has, any source under
  `--no-downloads`, or one the fetch for a plan given with `--build-plan`
  does not bring in, no longer makes every run ask `cabal` twice where it
  keeps sources: it is asked again only after a download leaves a source
  missing. The fetch for a plan given with `--build-plan` no longer runs on
  every run for a source it does not bring in either.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A `cabal.project`, or a file it imports, that does not parse is reported
  as not parsing, with what the parser said, rather than as naming no
  packages. [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A byte order mark at the start of a `.tiliaignore` is skipped, as Git
  skips one in a `.gitignore`, rather than being read as part of its first
  pattern. [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A comment lined up with the last line of a construct at the end of a
  module, such as under the last binding of a `where` clause, stays under
  that line, as it does where code follows, rather than going to the margin
  after an empty line. [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A comment written before the closing bracket of a tuple section, as in
  `(x, {- later -})`, stays inside the section rather than moving to the
  front of the next declaration, where the module no longer parsed, or under
  the whole declaration. [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* Blank lines between implicit-parameter bindings in a `let` or a `where`
  are kept, as between value bindings, rather than dropped.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A `case`, a `do` block or another expression that hangs after `>-` stays
  on the line of the `>-`, as one after `-<` does, rather than going on a
  line of its own under it.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* `INLINABLE` pragmas keep the spelling they are written with, `INLINABLE`
  or `INLINEABLE`, rather than all coming out as `INLINEABLE`.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* `SPECIALISE` pragmas, `SPECIALISE INLINE` and `SPECIALISE instance`
  among them, keep the spelling they are written with, `SPECIALISE` or
  `SPECIALIZE`, rather than all coming out as `SPECIALIZE`.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* An options pragma with no options, such as `{-# OPTIONS_GHC #-}`, comes
  out with one space before `#-}` rather than two.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A `cabal` failure other than one to resolve dependencies, such as a
  `cabal.project` that does not parse, is printed once rather than twice, as
  `cabal` is asked again without the test suites and benchmarks only where
  it could not resolve dependencies with them.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* Whether what goes to standard error is colored is decided by whether
  standard error is a terminal, rather than by whether standard output is,
  and a `NO_COLOR` set to the empty string no longer turns colors off, as
  no-color.org asks. [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* The summary `inplace` prints is written in the locale's encoding, with
  what it cannot show transliterated, as what goes to standard error is,
  rather than as UTF-8 whatever the locale. The module `for-editor` prints
  and the diffs `check` prints are still UTF-8.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A module declined for an alternative that aborts with `#error` names the
  line of the `#error`, where it could name line 0 when the alternative
  settled a conditional around the `#error`.
  [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* A missing build plan is reported once, as in
  `no build plan for /p: nowhere.json does not exist`, rather than as
  `no build plan for /p: no build plan at nowhere.json`, and a plan that
  does not parse is named. A source file or a `.cabal` file that cannot be
  read, and a CPP configuration that does not parse, name their file once
  too. [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* `--debug-fixity` lists a fixity a module declares for a type beside the
  one it declares for a constructor of the same name, rather than the
  constructor's alone. [PR 348](https://github.com/mrkkrp/tilia/pull/348).
* `--debug-fixity` says which namespace each fixity it lists is for, as in
  `:. infixr 5 (term)`, and gives an operator one line where its fixity is
  the same among types and among terms, as in `:- infix 8 (type & term)`.
  [PR 354](https://github.com/mrkkrp/tilia/pull/354).
* A module with a line using a macro, or an `#include`, before a leading
  comma is declined, since formatting moves the comma above that line,
  where the preprocessor can then make code that does not parse, such as
  `[1, 2, , 3 4]`. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A braced block written on one line keeps its braces where it ends a bind
  or the last argument of an application and a `;` follows, as in
  `do { x <- do { a }; pure x }`, rather than coming out as
  `do x <- do a; pure x`, which takes `pure x` into the inner block. The
  same holds for the body of a `proc`, what follows `-<` or `>-`, the
  argument of a command application, and what `static` or an `SCC` pragma
  applies to. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* Declarations written on one line, as in `x = 1; y = 2`, are separated by
  one semicolon rather than by `; ;`.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A module without CPP that holds a line marker, as in `#line 40 "M.hs"` or
  `# 40 "M.hs"`, or a `#pragma` or `#!` line other than those a script
  begins with, is declined, as one with `{-# LINE #-}` pragmas is, rather
  than having those lines dropped.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* An or-pattern written across lines inside parentheses keeps the
  semicolons between its alternatives, rather than coming out as a
  constructor applied to the rest.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A block comment of several lines written after the `->` or `=` that opens
  a body goes after that token, on lines of its own, rather than before
  it, where the token began the next line and the module no longer parsed.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A minus or a backslash is kept apart from an operand beginning with a
  symbol character, as in `- ?x`, `- #x`, `- $(x)` and `\ -1 -> 0`, rather
  than printed against it, where the two read as one operator.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A quotation whose body may end with a symbol character, as that of
  `[d| infixl 6 +++ |]` or `[| x :: Proxy * |]` may, keeps the body apart
  from its brackets, in typed quotations too, rather than coming out as
  `[d|infixl 6 +++|]`, where `+++|` lexes as one operator.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A parenthesised command broken over several lines in an arrow `do` block
  closes its bracket one step in, rather than at the column of the block,
  where the module no longer parsed.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* An export list item naming a whole module keeps the keyword `module` in a
  signature, rather than coming out as `signature Prelude`.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* In a module with CPP, an indented line opening with an `OverloadedLabels`
  label named like a directive, such as `#line` or `#if`, stays as it is
  written, since cpp takes a `#` for a directive only at the start of a
  line, rather than being moved to the margin or having the module
  declined. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A language pragma holding a comment is kept where a pragma before it
  names the same extension, rather than dropped with its comment.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* `--check-ast` reports a language pragma holding a comment that went
  missing. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* `--check-ast` reports comments of an export list that come out in
  another order. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A line comment written after a block comment on its line stays after it,
  as in `w = {- e -} -- f`, rather than coming out before it, after `w =`.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A comment on a line of its own under a trailing block comment, before a
  closing bracket, stays on its line rather than being pulled up onto the
  block comment's line, so formatting with leading commas is idempotent
  there. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A block Haddock on the left field of an infix constructor, as in
  `Int {- ^ x -} :+ Int`, stays on its line, so formatting is idempotent
  there. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A `-- ^` Haddock whose text begins with `$` keeps it unescaped when it
  moves in front of what it documents, rather than coming out as
  `-- | \$…`, which `--check-ast` refused.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* The signature of an expression ending in a block, as in
  `do { pure () } :: IO ()`, stays outside the block: the block keeps its
  braces on one line, and across lines the `::` opens a line of its own at
  the expression's column, rather than going after the block's last
  statement, where the module no longer parsed.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A comment written at the end of the line after the `=` or `->` of a guard
  goes after that token, as after the `=` of an equation without guards,
  rather than before it. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A comment written at the end of the line after the `->` of a function
  type goes after the arrow rather than before it.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A block comment written after the opening bracket of an import list, on
  the line of the module's name, stays inside the brackets rather than
  going after the module's name.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A block comment written after the `=` of a data declaration, on the line
  of the type's name, stays after the `=` rather than going before it.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* In a list written with leading commas, a block comment and a line comment
  written after an item stay after that item, rather than coming out after
  its comma and then, on the next run, in front of the next item.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A block comment of several lines that code follows on its last line no
  longer gets an empty line under it where the source has one under that
  line. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A module with CPP holding a line marker written with a number, as in
  `# 40 "M.hs"`, or a `#!` line below its top, both of which cpp passes on
  to GHC, is declined, as one without CPP is, rather than having those
  lines dropped. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A `-- ^` Haddock continued on a line written `--$`, with no space, keeps
  that line as written when it moves in front of what it documents,
  rather than coming out escaped as `-- \$`, which changed the
  documentation. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* An associated family in a class body laid out on one line comes out with
  no space before the `;` after it.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* A string gap in the package name of an import is lined up with the
  opening quote where the name moves.
  [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* The category of a `WARNING` pragma is kept as written rather than rebuilt
  from its value. [PR 355](https://github.com/mrkkrp/tilia/pull/355).
* In a module with CPP, the directives written at the margin of a block
  Haddock stay there, as they already did in other block comments, rather
  than being indented with the Haddock's lines, where cpp no longer reads
  them and every configuration gets both branches of the Haddock.
  [Issue 116](https://github.com/mrkkrp/tilia/issues/116).
* In a module with CPP, a constraint headed by a macro the module defines,
  as in `HasCallStack_ (Eq a, Show a) =>` where `HasCallStack_` stands for
  `HasCallStack =>`, gets no parentheses around it, rather than ones that
  closed in what the macro stands for, which cpp turned into a qualified
  type or a pragma inside a context that GHC rejects.
  [PR 357](https://github.com/mrkkrp/tilia/pull/357).
* Where formatting leaves a module with no lines, as one holding only empty
  lines, `check` heads its hunk with `+0,0`, as `git diff` does, rather
  than `+1,0`. [PR 358](https://github.com/mrkkrp/tilia/pull/358).

## Tilia 0.1.3.0

* An empty context comes out as written in a class or a data declaration,
  as in `class () => C a`, and before a constructor, as in
  `forall a. () => C a`, rather than being dropped, as it was already kept
  in a signature and in a GADT constructor.
  [Issue 299](https://github.com/mrkkrp/tilia/issues/299).
* Extensions turned on or off with flags in an `OPTIONS_GHC` pragma, or in
  the older `OPTIONS` pragma, such as `-cpp`, `-XLambdaCase`,
  `-fglasgow-exts` and `-fbang-patterns`, are taken into account, so a
  module that needs them is parsed as GHC parses it.
  [Issue 280](https://github.com/mrkkrp/tilia/issues/280).
* An `OPTIONS` pragma in the header is sorted with the `OPTIONS_GHC`
  pragmas, keeping the order the two are written in among each other, rather
  than being left where it was written.
  [PR 319](https://github.com/mrkkrp/tilia/pull/319).
* An extension that turns another off, as `RebindableSyntax` turns off
  `ImplicitPrelude`, does so where it is turned on, as with GHC, so under
  `RebindableSyntax` the Prelude is not taken to be imported, and an import
  of it sorts among the others, as under `NoImplicitPrelude`.
  [PR 319](https://github.com/mrkkrp/tilia/pull/319).
* The pragmas of a header keep the order they are written in where sorting
  them would leave other extensions in force, as with `NoMonoLocalBinds`
  written above `TypeFamilies`, which turns `MonoLocalBinds` back on, or
  with an option turning off an extension a later `LANGUAGE` pragma turns
  on; and editions, of which GHC takes the last, keep their order among
  each other. [PR 319](https://github.com/mrkkrp/tilia/pull/319).
* An options pragma written twice in a row is kept twice rather than
  written once, since a flag such as `-fplugin-opt` counts each time it is
  given. [PR 322](https://github.com/mrkkrp/tilia/pull/322).
* A pragma written below the `module` line, which GHC does not read, stays
  where it is written rather than being moved above the line, where it
  takes effect, and the module is parsed without what it names, as GHC
  parses it. [Issue 288](https://github.com/mrkkrp/tilia/issues/288).
* `--check-ast` reads the pragmas of the header as GHC reads them, and
  reports a module whose formatting would change the order of the flags of
  its options, its `OPTIONS_HADDOCK` pragmas, or how GHC's own flag reader
  takes them to switch extensions, the edition or the Safe Haskell mode.
  [PR 322](https://github.com/mrkkrp/tilia/pull/322).
* An edition of the language a module names in its header, as in
  `{-# LANGUAGE GHC2024 #-}` or with `-XGHC2024`, takes the place of the
  `default-language` of its component, as with GHC, and what
  `default-extensions` and the module's pragmas switch is switched on top
  of it. [Issue 321](https://github.com/mrkkrp/tilia/issues/321).
* An extension turned off after one that implies it, as `NoExplicitForAll`
  after `RankNTypes`, stays off when the module is parsed, as with GHC,
  rather than being turned back on.
  [PR 323](https://github.com/mrkkrp/tilia/pull/323).
* The `LANGUAGE` pragmas of a header are sorted by name after the
  editions, rather than with the names that turn an extension off, and then
  `ImplicitPrelude` and `CUSKs`, after the rest; where sorting them would
  change what is in force, they keep the order they are written in, as
  before. [PR 323](https://github.com/mrkkrp/tilia/pull/323).
* A `LANGUAGE` pragma holding a comment, as in `, PolyKinds -- for T` on
  one of its lines, is read past the comment, as GHC reads it, and kept as
  written, rather than taking the name and the comment together for a name
  and putting the comment before the `#-}` of a pragma of its own, which GHC
  could not read. [Issue 324](https://github.com/mrkkrp/tilia/issues/324).
* `--debug-fixity` says that the imports disagree about a constructor
  written among types, as a promoted constructor is, where a run declines
  the module over it, rather than showing its fixity settled.
  [Issue 304](https://github.com/mrkkrp/tilia/issues/304).
* `.tiliaignore` files and the cache are read and written as UTF-8 whatever
  the locale, so under `LANG=C` a `.tiliaignore` holding a character
  outside ASCII no longer makes `check` and `inplace` crash, nor
  `for-editor` format what it ignores, and what the cache holds about an
  operator or a path with such a character is no longer worked out again on
  every run. The cache starts anew, so the first run after upgrading works
  everything out again. [Issue 290](https://github.com/mrkkrp/tilia/issues/290).
* Where the plan gives no hash to check a dependency's tarball against, a
  tarball that is not gzip, or is cut short, leaves its package unread, so
  that a module needing its fixities is declined, rather than ending the
  run. [Issue 303](https://github.com/mrkkrp/tilia/issues/303).
* The body of a typed Template Haskell quote written over several lines, as
  in `[|| … ||]`, is indented under its opening bracket together with its
  closing one, as that of an untyped quote is, rather than coming out at
  the column of the brackets.
  [Issue 300](https://github.com/mrkkrp/tilia/issues/300).
* A name an as-pattern binds at the top level, as `plus` in
  `plus@_ = (+)`, is taken for the module's own, rather than a module using
  it being declined where an import could not be read; a name bound inside
  the function of a view pattern, on the other hand, is not.
  [Issue 301](https://github.com/mrkkrp/tilia/issues/301).
* A module that re-exports the members of a type without the type, such as
  the methods of a class named by an operator, is no longer taken to declare
  the type's fixity, and a name a decoded interface file re-exports takes
  the fixity it has in the namespace it is exported in, as a type or as a
  term, rather than in both.
  [Issue 302](https://github.com/mrkkrp/tilia/issues/302).
* A conditional that begins among the bindings of a `where` clause and goes
  on into the declarations after it stays whole where the bindings are
  indented with a tab, as it already did where they are indented with
  spaces, rather than coming out in two.
  [Issue 297](https://github.com/mrkkrp/tilia/issues/297).
* A line that holds nothing but a use of a function-like macro and is
  indented with a tab is taken to be at the column the tab moves it to, as
  GHC takes it, rather than at the count of characters before it. One at the
  column of the code under it is put back as written, rather than the module
  being declined where the use does not read as code, and one further in is
  read as code that carries on the line above, rather than put back at the
  level of the code under it.
  [PR 333](https://github.com/mrkkrp/tilia/pull/333).
* A sub-library is looked for in the build plan under `lib:` and its name,
  as the plan writes it, rather than as the main library, so a package
  whose only library is a named one no longer makes the first run under a
  plan `cabal` solved ask it to solve again, and a sub-library the plan
  leaves out no longer counts as planned where the main library is.
  [Issue 296](https://github.com/mrkkrp/tilia/issues/296).
* A source directory that two packages name through different paths, as
  `shared` in one and `../a/shared` in the other, is taken to be one
  directory, so `check` and `inplace` format each module in it once, rather
  than once under each path.
  [Issue 295](https://github.com/mrkkrp/tilia/issues/295).
* A module that no `.cabal` file above it names, as one in a directory
  outside every package that packages of the project share through `..`,
  takes what a package of the project that names it puts in force, rather
  than failing for want of a `.cabal` file, and the fixities it declares
  are known to the modules importing it, rather than their being declined.
  [Issue 295](https://github.com/mrkkrp/tilia/issues/295).
* A character literal holding a double quote, as in `'"'`, is read as one,
  rather than as the start of a string, so a `{-# LINE #-}` written in a
  string after it no longer has the module declined, and one written in the
  code after it is no longer missed.
  [Issue 292](https://github.com/mrkkrp/tilia/issues/292).
* A line that holds nothing but a use of a function-like macro is put back
  at the indentation of the code under it, as it is written, rather than a
  step further in wherever what is around it begins on a line above. One
  among the statements of a `do` block, or between the equations of a
  function, no longer comes out carrying on the line above it.
  [Issue 279](https://github.com/mrkkrp/tilia/issues/279).
* A file whose formatting throws an exception is reported as failing, with
  the exception, rather than the exception ending the run with "thread
  blocked indefinitely in an MVar operation" and leaving every other file
  unwritten and unreported.
  [Issue 291](https://github.com/mrkkrp/tilia/issues/291).
* A dependency whose source is still missing after a download is no
  longer downloaded again on every run, nor is `cabal` asked twice where it
  keeps sources, which formatting on save paid for each time: what a
  download does not bring in is remembered under the plan, as it already
  was where the plan did not cover a component.
  [Issue 289](https://github.com/mrkkrp/tilia/issues/289).
* An entry of the `packages` field of a `cabal.project` that begins with
  dots or a slash, as `../lib`, `/abs/lib` or `.hidden`, is looked for where
  it points, as `cabal` looks for it, rather than under the project with the
  dots and the slash taken off, where it was usually not found and passed
  over. [Issue 294](https://github.com/mrkkrp/tilia/issues/294).
* A string literal comes out as written wherever it is: its gaps line up
  under its opening quote in a pattern and in a `WARNING` or `DEPRECATED`
  message, as they already did in an expression, a rule's name is no longer
  escaped again, as `"f/∘"` was into `"f/\8728"`, and an `SCC` label
  written without quotes no longer gains them.
  [PR 344](https://github.com/mrkkrp/tilia/pull/344).
* Top-level splices written one after another stay together across a
  comment or a preprocessor line between them, as standalone `deriving`
  declarations already did, rather than having blank lines put between
  them. [PR 344](https://github.com/mrkkrp/tilia/pull/344).
* An interrupt arriving while a package or a file is read stops the run,
  rather than being taken for that read failing.
  [PR 344](https://github.com/mrkkrp/tilia/pull/344).
* A run reads the build plan once where nothing is missing, and the sources
  of each dependency and the `.cabal` file of each package of the project
  once rather than once per component.
  [PR 344](https://github.com/mrkkrp/tilia/pull/344).
* A package declaring `cabal-version: 3.14`, `3.16` or `3.18` can be
  formatted, as `.cabal` files are read with Cabal-syntax 3.18 whichever
  compiler builds Tilia, where the release binaries, built with GHC 9.10.3
  and so Cabal-syntax 3.12, said its `.cabal` file did not parse. The
  release binaries are now built with GHC 9.14.1.
  [PR 345](https://github.com/mrkkrp/tilia/pull/345).
* The `.cabal` file of a dependency is read with Cabal-syntax, as the
  project's own are, rather than line by line, so a line of its description
  that begins with the name of a field is no longer taken for that field.
  [PR 345](https://github.com/mrkkrp/tilia/pull/345).

## Tilia 0.1.2.0

* A comment written beside the `..` of an item of an import or export list,
  as in `T ({- c -} ..)`, stays inside its parentheses rather than moving to
  the item after it. [Issue 254](https://github.com/mrkkrp/tilia/issues/254).
* A fixity declaration written without a precedence, such as
  ``infixr `cons` ``, comes out without one rather than with the `9` it
  defaults to. [Issue 267](https://github.com/mrkkrp/tilia/issues/267).
* The `where` of a module header written once after the `#endif` of a
  conditional around the export list stays there rather than being copied
  into each branch, and comments written right before or after it stay on
  their side of it. [Issue 266](https://github.com/mrkkrp/tilia/issues/266).
* Code that one branch of a conditional puts a prefix in front of, such as
  `again $`, comes out once after the `#endif` rather than in each branch
  where it is written at the column of the prefix.
  [Issue 263](https://github.com/mrkkrp/tilia/issues/263).
* A comment carrying on the remark that ends the line above stays with that
  remark where it is lined up under it and the code under the comment begins
  at the same column, or where it is indented further than the remark,
  rather than going with the code that follows.
  [Issue 255](https://github.com/mrkkrp/tilia/issues/255).
* With `UnboxedTuples` on, as with `UnboxedSums` already, an operator that
  begins with `#` keeps the space after an opening parenthesis, as in
  `( #<| )` and the section `( #<| x)`, and `#` alone the space before a
  closing one, as in `(x # )`, rather than coming out as `(#` or `#)`, which
  do not parse. [Issue 273](https://github.com/mrkkrp/tilia/issues/273).
* A comment under a quasi-quotation written over several lines stays out of
  it, rather than being moved before its `|]`, which changed what was
  quoted. [Issue 274](https://github.com/mrkkrp/tilia/issues/274).
* A module that begins with a byte order mark, which GHC skips, is
  formatted and keeps the mark, and fixities are taken from a project module
  that begins with one, rather than its not parsing.
  [Issue 275](https://github.com/mrkkrp/tilia/issues/275).
* `Tilia.Editor.compiledSession` builds a session from what a program that
  has compiled the project already knows, such as a language server, so that
  formatting needs neither Cabal nor the sources of dependencies.
  [Issue 234](https://github.com/mrkkrp/tilia/issues/234).

## Tilia 0.1.1.0

* Keep code that every configuration prints alike out of the branches of a
  conditional in many more cases rather than copying it into each of them.
  [PR 229](https://github.com/mrkkrp/tilia/pull/229).
* Lay a construct holding a quasi-quotation written over several lines out
  as if the quasi-quotation were written on one line, since its lines are
  reproduced. It stays on the line of what comes before it, and what follows
  its `|]` stays on the line of the `|]`, rather than going on lines of
  their own. [Issue 208](https://github.com/mrkkrp/tilia/issues/208).
* A run whose build plan is up to date and whose cache is filled starts no
  other program: where `cabal` keeps the sources it downloads is remembered,
  the compiler's version is taken from the plan, and a plan that solving
  left as it was is not solved again on every run after a `.cabal` file is
  saved. [PR 236](https://github.com/mrkkrp/tilia/pull/236).
* The fixity a module declares for an operator it does not export is no
  longer taken to be that operator's fixity in the modules importing it,
  whether the module is read from its source or from its interface file. A
  module that brings in an operator of the same name from elsewhere is no
  longer declined over the two disagreeing.
  [Issue 238](https://github.com/mrkkrp/tilia/issues/238).
* A record field whose first line is written in each branch of a
  conditional, with a body the branches share after the `#endif`, comes out
  as written, rather than as its name, a `=` on a line of its own and a
  second conditional, which formatting again indented further. Where several
  such fields follow one another, the body of the first is no longer copied
  into each branch. [Issue 240](https://github.com/mrkkrp/tilia/issues/240).
* The `VERSION_` and `MIN_VERSION_` macros of a package the build plan does
  not hold are taken to be undefined, as Cabal defines them only for the
  dependencies of a component. A module is no longer declined over an
  operator that only a branch behind `#ifdef VERSION_x` imports where the
  plan has no `x`. [Issue 241](https://github.com/mrkkrp/tilia/issues/241).
* A pattern written over several lines keeps `<-` and the expression after
  it on its last line where they were written there, in a pattern guard as
  in a `do` block, and the closing bracket of a list or tuple pattern in a
  pattern guard comes out under the opening one, rather than a step further
  in, which only a layout block needs.
  [Issue 210](https://github.com/mrkkrp/tilia/issues/210).
* The `of` of a `case` written on a line of its own after a conditional
  comes out indented past the `case`, as written, rather than at the column
  of the statement, where it began a new one and the module no longer
  parsed. [Issue 237](https://github.com/mrkkrp/tilia/issues/237).
* `--check-ast` no longer reports a comment as lost where it carries on the
  trailing comment of the last import and sorting moves that import, with
  the comment, above another.
  [Issue 252](https://github.com/mrkkrp/tilia/issues/252).
* A type or class imported with `(..)` from a module that exports it without
  its members, such as `ParseError (..)` from `Text.Parsec`, is no longer
  taken to bring in every operator that module exports. A module that brings
  in an operator of the same name from elsewhere is no longer declined over
  the two disagreeing. [Issue 253](https://github.com/mrkkrp/tilia/issues/253).
* A `case` whose head is written whole in each branch of a conditional comes
  out as written, rather than with `case` once above the conditional and the
  scrutinee at the column of the statement, where it began a new one and the
  module no longer parsed. An `of` written after the `#endif` goes at the
  end of each branch, and a comment written after `of` stays after it rather
  than in front of it. [Issue 250](https://github.com/mrkkrp/tilia/issues/250).
* A `let` whose `in` ends its line, followed by another `let` on the next
  line, is kept as one of a chain however many lines its bindings take. One
  written in each branch of a conditional stays there as written, rather
  than coming out with its `let` and `in` outside the conditional and, once
  formatted again, as an `in let` on one line.
  [Issue 251](https://github.com/mrkkrp/tilia/issues/251).

## Tilia 0.1.0.0

### Conditional compilation

Modules that use the C preprocessor are formatted in one pass, with their
comments where they were written, in all the cases found so far. Where the
configurations of a module differ in only a part of something, such as an
argument, an item of a list, the start of a statement, the Haddock of a
constructor or an overlap pragma in an instance head, the conditional stays
around that part in many more cases, rather than the code around it being
copied into each branch, and conditionals stay nested and whole as they were
written. A comment that comes out right above a directive goes to the
margin, and the empty lines around a conditional and at the ends of its
branches follow what the configurations print.

Directives come out as written: one continued with a backslash, a `#define`
continued over several lines and the directive under it, the text after
`#else` and `#endif`, and an alternative that holds nothing but `#error`. A
line that holds nothing but a use of a function-like macro the module
defines is put back as written rather than read as code. Configurations that
no definition of the macros gives are no longer tried, so a module is no
longer declined over one of them, and what only other compilers see, behind
`__MHS__` or `__HUGS__`, is not taken to be in scope. A module with many
conditionals is formatted a fragment at a time, so few run out of
configurations, and the fixities in a module whose branches do not parse
together are worked out from each configuration.

Issues and pull requests: [Issue 6], [Issue 7], [PR 34], [PR 39], [PR 44],
[PR 54], [PR 56], [PR 57], [Issue 60], [Issue 61], [Issue 64], [Issue 65],
[Issue 66], [Issue 68], [Issue 69], [Issue 70], [Issue 82], [PR 111],
[Issue 113], [Issue 117], [Issue 118], [Issue 133], [Issue 134],
[Issue 153], [Issue 154], [Issue 155], [Issue 167], [Issue 172],
[Issue 178], [Issue 179], [Issue 197].

### Operators and fixities

Tilia finds the fixity of an operator more often and more precisely. It
settles each name a module re-exports on its own, takes the names an import
hides into account in a whole-module re-export, and no longer blames an
operator on a module it cannot read where the operator cannot have come from
there: a name the module defines, one a local binding captures, which takes
the fixity its binding group declares, or one an import that can be read
brings in, among them the constructors, fields and methods of `T(..)` and
every name an interface file refers to by key. The fixities of the packages
that come with the compiler are read from its interface files rather than
from a table written for one version of it, and `:` has its fixity wherever
it is written. Where Tilia declines a file over an operator its imports
bring in with different fixities, it names each fixity and the imports that
bring it.

Issues and pull requests: [PR 52], [Issue 67], [Issue 84], [Issue 86],
[PR 98], [PR 101].

### Comments

Comments stay with the code they were written beside in many more places:
under the last line of a construct and lined up with it, after an operator
that ends a line or between that operator and its operand, between a name
and its `=`, above the `in` of a `let`, around the guards of a `case`,
between a Haddock and what it documents, inside empty brackets and before
closing ones, at the end of a line with comments lined up under it, under a
remark they carry on, and after the last declaration of a Backpack
signature, where they used to be dropped.

A section heading keeps the comments written right against it. An empty line
written under a comment is kept, none is put around a comment where the
author wrote none, and a comment is held off a Haddock only where it would
otherwise run into it. Block comments are spaced against brackets and commas
as written. A Haddock written with no space after its trigger, or holding
nothing but a space, is formatted.

Issues and pull requests: [Issue 62], [Issue 63], [PR 79], [Issue 94],
[Issue 119], [Issue 120], [Issue 121], [Issue 122], [Issue 132],
[Issue 137], [Issue 147], [Issue 148], [Issue 151], [Issue 152],
[Issue 158], [Issue 159], [Issue 180], [Issue 182], [Issue 183],
[Issue 184], [Issue 185], [PR 201], [Issue 205], [Issue 206], [Issue 217].

### Layout

More of the layout an author chose is kept where it reads well. A `do`
block, a `case` or a lambda stays on the line of the `$`, `=` or `->` it was
written after; a chain of `let … in`, each on a line of its own, comes out
as a column; the names of a signature for several names stay on one line
where they were written on one; and a module header with a `DEPRECATED` or
`WARNING` pragma on a line of its own keeps its lines. `OPTIONS_GHC` pragmas
keep the order they were written in, which is the order GHC reads their
flags in, and a `DEPRECATED` or `WARNING` pragma that names nothing is no
longer dropped.

Issues and pull requests: [Issue 96], [Issue 136], [Issue 181], [Issue 198],
[Issue 209], [Issue 211], [Issue 215], [Issue 218].

### Imports

An import list written on one line stays on one line. Imports of one module
are folded only where together they cannot bring in more than they did
apart: imports hiding different names stay apart, and so does a name in a
`hiding` list from the same name with its own parentheses. Sorting the
imports leaves the empty line under the module header and a heading comment
above the imports where they are, and it respects conditionals: an import
whose clause is behind one sorts among the others, the names on either side
of one in an import list sort apart, and `#define` lines no longer keep
apart what is written either side of them.

Issues and pull requests: [PR 55], [PR 73], [PR 76], [Issue 92],
[Issue 135], [Issue 150].

### Projects and tools

Tilia reads a Cabal package the way `cabal` builds it: a component that
names no `default-language` is Haskell98, the older `extensions` field
counts, and so do extensions behind a condition the build meets. A package
with a component named `all` gets a build plan. `.tiliaignore` files are
read the way Git reads `.gitignore` files, with globs, negation, and a file
in any directory. `tilia for-editor FILE`, and `Tilia.Editor` for programs
that use Tilia as a library, are there for editor integrations.

Issues and pull requests: [PR 41], [PR 51], [Issue 131], [Issue 156],
[Issue 186], [PR 200].

### Performance

Tilia is faster throughout. A run works out what a module offers once,
however many threads ask for it, parses each module that operators are
looked up in and reads each source tarball once, keeps summaries of the
project's own modules between runs, and reads what interface files refer to
by key rather than run `ghc --show-iface`. A run that starts with nothing
cached is up to three times as fast and needs half the memory.

Formatting walks a module's syntax tree once, reads its comments off the
tokens, places comments in time that does not grow with the square of the
size of a module, and works out the configurations of conditionals that do
not depend on one another on several cores. A module with thousands of
comments formats twice as fast, one whose conditionals reach from above the
declarations into them in less than half the time, and one with many
conditionals up to twice as fast where cores are free. `tilia check` diffs
faster.

Issues and pull requests: [PR 37], [PR 46], [PR 47], [PR 48], [PR 49],
[PR 50], [PR 130], [PR 201], [PR 202], [PR 203], [PR 228].

[Issue 6]: https://github.com/mrkkrp/tilia/issues/6
[Issue 7]: https://github.com/mrkkrp/tilia/issues/7
[PR 34]: https://github.com/mrkkrp/tilia/pull/34
[PR 37]: https://github.com/mrkkrp/tilia/pull/37
[PR 39]: https://github.com/mrkkrp/tilia/pull/39
[PR 41]: https://github.com/mrkkrp/tilia/pull/41
[PR 44]: https://github.com/mrkkrp/tilia/pull/44
[PR 46]: https://github.com/mrkkrp/tilia/pull/46
[PR 47]: https://github.com/mrkkrp/tilia/pull/47
[PR 48]: https://github.com/mrkkrp/tilia/pull/48
[PR 49]: https://github.com/mrkkrp/tilia/pull/49
[PR 50]: https://github.com/mrkkrp/tilia/pull/50
[PR 51]: https://github.com/mrkkrp/tilia/pull/51
[PR 52]: https://github.com/mrkkrp/tilia/pull/52
[PR 54]: https://github.com/mrkkrp/tilia/pull/54
[PR 55]: https://github.com/mrkkrp/tilia/pull/55
[PR 56]: https://github.com/mrkkrp/tilia/pull/56
[PR 57]: https://github.com/mrkkrp/tilia/pull/57
[Issue 60]: https://github.com/mrkkrp/tilia/issues/60
[Issue 61]: https://github.com/mrkkrp/tilia/issues/61
[Issue 62]: https://github.com/mrkkrp/tilia/issues/62
[Issue 63]: https://github.com/mrkkrp/tilia/issues/63
[Issue 64]: https://github.com/mrkkrp/tilia/issues/64
[Issue 65]: https://github.com/mrkkrp/tilia/issues/65
[Issue 66]: https://github.com/mrkkrp/tilia/issues/66
[Issue 67]: https://github.com/mrkkrp/tilia/issues/67
[Issue 68]: https://github.com/mrkkrp/tilia/issues/68
[Issue 69]: https://github.com/mrkkrp/tilia/issues/69
[Issue 70]: https://github.com/mrkkrp/tilia/issues/70
[PR 73]: https://github.com/mrkkrp/tilia/pull/73
[PR 76]: https://github.com/mrkkrp/tilia/pull/76
[PR 79]: https://github.com/mrkkrp/tilia/pull/79
[Issue 82]: https://github.com/mrkkrp/tilia/issues/82
[Issue 84]: https://github.com/mrkkrp/tilia/issues/84
[Issue 86]: https://github.com/mrkkrp/tilia/issues/86
[Issue 92]: https://github.com/mrkkrp/tilia/issues/92
[Issue 94]: https://github.com/mrkkrp/tilia/issues/94
[Issue 96]: https://github.com/mrkkrp/tilia/issues/96
[PR 98]: https://github.com/mrkkrp/tilia/pull/98
[PR 101]: https://github.com/mrkkrp/tilia/pull/101
[PR 111]: https://github.com/mrkkrp/tilia/pull/111
[Issue 113]: https://github.com/mrkkrp/tilia/issues/113
[Issue 117]: https://github.com/mrkkrp/tilia/issues/117
[Issue 118]: https://github.com/mrkkrp/tilia/issues/118
[Issue 119]: https://github.com/mrkkrp/tilia/issues/119
[Issue 120]: https://github.com/mrkkrp/tilia/issues/120
[Issue 121]: https://github.com/mrkkrp/tilia/issues/121
[Issue 122]: https://github.com/mrkkrp/tilia/issues/122
[PR 130]: https://github.com/mrkkrp/tilia/pull/130
[Issue 131]: https://github.com/mrkkrp/tilia/issues/131
[Issue 132]: https://github.com/mrkkrp/tilia/issues/132
[Issue 133]: https://github.com/mrkkrp/tilia/issues/133
[Issue 134]: https://github.com/mrkkrp/tilia/issues/134
[Issue 135]: https://github.com/mrkkrp/tilia/issues/135
[Issue 136]: https://github.com/mrkkrp/tilia/issues/136
[Issue 137]: https://github.com/mrkkrp/tilia/issues/137
[Issue 147]: https://github.com/mrkkrp/tilia/issues/147
[Issue 148]: https://github.com/mrkkrp/tilia/issues/148
[Issue 150]: https://github.com/mrkkrp/tilia/issues/150
[Issue 151]: https://github.com/mrkkrp/tilia/issues/151
[Issue 152]: https://github.com/mrkkrp/tilia/issues/152
[Issue 153]: https://github.com/mrkkrp/tilia/issues/153
[Issue 154]: https://github.com/mrkkrp/tilia/issues/154
[Issue 155]: https://github.com/mrkkrp/tilia/issues/155
[Issue 156]: https://github.com/mrkkrp/tilia/issues/156
[Issue 158]: https://github.com/mrkkrp/tilia/issues/158
[Issue 159]: https://github.com/mrkkrp/tilia/issues/159
[Issue 167]: https://github.com/mrkkrp/tilia/issues/167
[Issue 172]: https://github.com/mrkkrp/tilia/issues/172
[Issue 178]: https://github.com/mrkkrp/tilia/issues/178
[Issue 179]: https://github.com/mrkkrp/tilia/issues/179
[Issue 180]: https://github.com/mrkkrp/tilia/issues/180
[Issue 181]: https://github.com/mrkkrp/tilia/issues/181
[Issue 182]: https://github.com/mrkkrp/tilia/issues/182
[Issue 183]: https://github.com/mrkkrp/tilia/issues/183
[Issue 184]: https://github.com/mrkkrp/tilia/issues/184
[Issue 185]: https://github.com/mrkkrp/tilia/issues/185
[Issue 186]: https://github.com/mrkkrp/tilia/issues/186
[Issue 197]: https://github.com/mrkkrp/tilia/issues/197
[Issue 198]: https://github.com/mrkkrp/tilia/issues/198
[PR 200]: https://github.com/mrkkrp/tilia/pull/200
[PR 201]: https://github.com/mrkkrp/tilia/pull/201
[PR 202]: https://github.com/mrkkrp/tilia/pull/202
[PR 203]: https://github.com/mrkkrp/tilia/pull/203
[Issue 205]: https://github.com/mrkkrp/tilia/issues/205
[Issue 206]: https://github.com/mrkkrp/tilia/issues/206
[Issue 209]: https://github.com/mrkkrp/tilia/issues/209
[Issue 211]: https://github.com/mrkkrp/tilia/issues/211
[Issue 215]: https://github.com/mrkkrp/tilia/issues/215
[Issue 217]: https://github.com/mrkkrp/tilia/issues/217
[Issue 218]: https://github.com/mrkkrp/tilia/issues/218
[PR 228]: https://github.com/mrkkrp/tilia/pull/228

## Tilia 0.0.2.0

* Keep explicit braces on empty cases in both single-line and multiline
  layouts. [PR 13](https://github.com/mrkkrp/tilia/pull/13).
* Discover existing `optional-packages` in Cabal projects. [PR
  13](https://github.com/mrkkrp/tilia/pull/13).
* Where components share a source directory, format a module with the
  settings of the component that declares it. [PR
  13](https://github.com/mrkkrp/tilia/pull/13).
* Inherit component settings for conditional source directories. [PR
  13](https://github.com/mrkkrp/tilia/pull/13).
* Compare formatted CPP configurations under matching branch choices rather
  than matching the order or number of distinct source strings. [PR
  13](https://github.com/mrkkrp/tilia/pull/13).
* Preserve error-only CPP alternatives without parsing them as Haskell. [PR
  13](https://github.com/mrkkrp/tilia/pull/13).
* Exclude the files and directories named by a project's `.tiliaignore`.
  [PR 14](https://github.com/mrkkrp/tilia/pull/14).
* Keep the whitespace a line of a multi-line string literal ends in. [PR
  15](https://github.com/mrkkrp/tilia/pull/15).
* Do not fail on a `SPECIALIZE` expression with no head variable. [PR
  15](https://github.com/mrkkrp/tilia/pull/15).
* Put no space between a record and its braces on one line, as in
  `T{a = 1}`, `x{a = 1}`, and `data T = T{a :: Int}`. [Issue
  17](https://github.com/mrkkrp/tilia/issues/17).
* Format only the modules components declare rather than every Haskell
  file under their source directories. [Issue
  3](https://github.com/mrkkrp/tilia/issues/3).
* Format a package's `Setup.hs` with the compiler's default extensions. [PR
  20](https://github.com/mrkkrp/tilia/pull/20).
* Read the interfaces of dependencies concurrently, and each one once. [PR
  23](https://github.com/mrkkrp/tilia/pull/23).
* Read re-exported operators that contain a vertical bar, such as `.|.`. [PR
  24](https://github.com/mrkkrp/tilia/pull/24).
* Read the exports and fixities of dependencies straight out of their
  interface files rather than through `ghc --show-iface`. [PR
  24](https://github.com/mrkkrp/tilia/pull/24).
* Add `--no-cache` to neither read from nor write to the cache. [PR
  25](https://github.com/mrkkrp/tilia/pull/25).
* Add `--no-downloads` to not download the sources of dependencies that are
  missing. [PR 26](https://github.com/mrkkrp/tilia/pull/26).
* Add `--must-not-decline` to turn declined files into failures. [PR
  27](https://github.com/mrkkrp/tilia/pull/27).
* Add `--build-plan` to trust a given build plan as up to date rather than
  have Cabal solve one. [Issue 4](https://github.com/mrkkrp/tilia/issues/4).

## Tilia 0.0.1.0

* Initial release.
