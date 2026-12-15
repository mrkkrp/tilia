#!/usr/bin/env python3
"""Show what a change does to a corpus, as a page to review.

Usage:

    ./compare-corpus.py [BASE] [--corpus hackage] [--output PAGE]

Run it in the development shell. `BASE` defaults to `origin/master` and is
compared with the working tree. `--corpus` names the corpus as the test
suite does, `hackage`, `tilia` or `ghc-9.14.2-testsuite`, or is `all`. The
page goes to `dist-newstyle/corpus-comparison.html` unless `--output` says
otherwise, and opens in a browser as it is.

With `TILIA_CORPUS_DUMP` set, the test suite writes what each example of the
corpora comes out as, or why it does not, under the directory it names, for
each settings it checks, and the example itself under `input`. This script
runs it in a clone checked out at `BASE`, kept in
`dist-newstyle/compare-corpus/base` so that a later run builds only what
changed, and in the working tree, and `corpus-diff-viewer/view.py` puts
every example whose output differs on one page, with its differences under
each settings and its input. `BASE` must be a revision whose test suite
reads `TILIA_CORPUS_DUMP`.
"""

from __future__ import annotations

import argparse
import os
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent


def git(*args: str) -> str:
    return subprocess.run(
        ["git", *args], cwd=ROOT, check=True, capture_output=True, text=True
    ).stdout.strip()


def base_tree(rev: str) -> Path:
    # Kept between runs, so that each builds only what changed since the last.
    # It borrows the objects of this repository, so it has every commit.
    tree = ROOT / "dist-newstyle" / "compare-corpus" / "base"
    if not tree.is_dir():
        git("clone", "--quiet", "--shared", "--no-checkout", str(ROOT), str(tree))
    subprocess.run(
        ["git", "checkout", "--quiet", "--force", "--detach", commit(rev)],
        cwd=tree,
        check=True,
    )
    return tree


def commit(rev: str) -> str:
    # The clone's own refs differ from those of this repository.
    return git("rev-parse", "--verify", f"{rev}^{{commit}}")


def dump(tree: Path, corpus: str, into: Path) -> None:
    match = "Tilia.Corpus" if corpus == "all" else f"Tilia.Corpus/{corpus}/"
    print(f"Formatting the corpus in {tree}", file=sys.stderr)
    # The suite fails wherever the outputs differ from what it records, as
    # they do when a change is compared, so what it says matters only where
    # it wrote nothing.
    run = subprocess.run(
        ["cabal", "test", "--test-option=--match", f"--test-option={match}"],
        cwd=tree,
        env={**os.environ, "TILIA_CORPUS_DUMP": str(into)},
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    )
    if not into.is_dir():
        sys.stderr.write(run.stdout)
        sys.exit(
            f"{tree} wrote no examples: does its test suite read TILIA_CORPUS_DUMP?"
        )


def view(dump: Path, corpus: str, into: Path) -> Path:
    # The viewer reads a dump of one corpus without the corpus's directory
    # under each settings.
    if corpus == "all":
        return dump
    into.mkdir()
    for settings in dump.iterdir():
        (into / settings.name).symlink_to(settings / corpus)
    return into


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Show what a change does to a corpus, as a page to review."
    )
    parser.add_argument("base", nargs="?", default="origin/master")
    parser.add_argument("--corpus", default="hackage")
    parser.add_argument(
        "--output",
        type=Path,
        default=ROOT / "dist-newstyle" / "corpus-comparison.html",
    )
    args = parser.parse_args()

    base = {"name": args.base, "rev": git("rev-parse", "--short", args.base)}
    head = {
        "name": git("rev-parse", "--abbrev-ref", "HEAD"),
        "rev": git("rev-parse", "--short", "HEAD"),
    }
    if git("status", "--porcelain", "--untracked-files=no"):
        head["rev"] += " with changes"

    with tempfile.TemporaryDirectory(prefix="compare-corpus-") as tmp:
        work = Path(tmp)
        dump(base_tree(args.base), args.corpus, work / "base-dump")
        dump(ROOT, args.corpus, work / "head-dump")
        subprocess.run(
            [
                ROOT / "corpus-diff-viewer" / "view.py",
                view(work / "base-dump", args.corpus, work / "base"),
                view(work / "head-dump", args.corpus, work / "head"),
                "--base",
                base["name"],
                base["rev"],
                "--head",
                head["name"],
                head["rev"],
                "--title",
                f"Corpus comparison · {args.corpus}",
                "--output",
                args.output,
            ],
            check=True,
        )


if __name__ == "__main__":
    main()
