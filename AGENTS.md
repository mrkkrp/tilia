## General guidelines

See `HACKING.md`.

## Docs and comments

When you write docs in source code most of them must be a single sentence
that conveys the essence of the thing you are documenting. Do not be afraid
to use precise technical terms. Prefer them strongly to multi-word plain
English formulations. Each sentence after the first one needs justification
to be included—it must be important and non-trivial information.

Do not write line comments that explain what is going on inside the code,
unless the point they convey is truly important and non-trivial. Code should
dominate comments, not the other way around.

Instead of writing in Claudisms, try to write in a style that is already
used in the codebase.

Write lines that are no longer than 76 characters, if possible. The same
applies to commit messages and especially commit headers—they always have to
be under 76 characters. This does not apply to anything you post on GitHub.

## Code

Give every function you add or change a one-sentence Haddock. A function of
several arguments gets a `-- |` line before each of them; a function of one
argument, such as `collectAstNodes :: HsModule GhcPs -> AstNodes`, gets
none. Bindings in a `where` take no comments.

Use one word for one concept across a module's name, its types and
functions, the docs, commit messages and the changelog. Grep for the word
before you take it, so that it does not already mean something else.

`Tilia.Doc` is the interface to documents, and only it imports
`Tilia.Doc.Internal`; renderers build documents with
`Tilia.Doc.Combinators`. Let the layout combinators (`layoutFrom`,
`layoutAcross`, a `variant` inside them) decide layout by how something was
written rather than checking spans. To say where a token was written, give
it a region (`keywordAt`, `located`); a `fence` scopes comments. Prefer
giving the renderer a region to adding a layout primitive or a combinator.

Fix the CPP support in the merge or the machinery around it, never with a
pass that rewrites the merged document, and never by checking for directives
in rendering code. Putting back what no configuration prints (conditionals,
directives, comments, and the empty lines written between conditionals) is
that machinery.

Export a record whole, as `T (..)`.

## Fixities

Resolve an import's fixities only among the build plan's library units,
matched by package name and version, through their exposed modules. The
libraries of the project's own packages are among them, read from their
sources, but a dependency's import reaches them only where no other
package of the plan holds the module. A module several of the plan's
packages hold is read from the first of them, and no more of GHC's
package machinery is modelled. Do not model which `ghc-pkg` a run should
ask, visibility per component, or cache keys finer than a package's
identity.

Fix a fixity finding only where a real project, from a Hackage scan or a
user's report, shows a false decline or a wrong fixity, and only within
these rules; document anything else as a limitation.

## Checking your implementations

Before declaring something done, ask yourself the question: is this the
simplest and irreducible implementation of this logic? Are
simplifications/ablations possible that make the solution more elegant?

Before fixing a defect, decide whether it is an oversight, a case the
existing machinery misses, or a mismatch between the design and real code,
which no local fix cures without leaving the shapes next to it broken.
Correct an oversight in the way the machinery already works, and meet a
mismatch with a principled redesign rather than an ad-hoc fix. Try the
shapes next to the one you fix, not only its reduction.

Where the smallest fix for a rare shape adds a primitive, a constructor or a
pipeline stage, report its size and ask before building it: declining such a
module is an acceptable outcome.

## Commits and pull requests

Make one commit per cause, with its vendored example. Its title, in the
imperative and under 76 characters, names the feature that changes and the
effect a user sees, not the mechanism: "Do not report a comment carried on
under the last import as lost" for a fix to `--check-ast`. The body says
what went wrong and why, what the change does, where the problem was found,
and what it costs in the benchmarks.

## Audits

When asked to perform an audit of the codebase it means that you should scan
it for redundant or obsolete fragments (both in code and documentation), as
well as potential bugs and design flaws. Fan out agents as necessary to
accomplish this.
