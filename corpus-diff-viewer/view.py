#!/usr/bin/env python3
"""Put every example whose output differs between two dumps on one page to
review.

Usage:

    corpus-diff-viewer/view.py BASE HEAD --base NAME REVISION
        --head NAME REVISION --title TITLE --output PAGE

A dump holds a directory for each settings, `default` and `alternative`,
with what each example produces under its name, or why it fails under its
name with `.err` appended, and the examples themselves in `input` beside
them. The test suite writes its corpora in this form in `TILIA_CORPUS_DUMP`
(a directory), and `compare-corpus.py` and `hackage-scan/scan.py` give this
script dumps of that layout. The page shows each example's differences under
each settings both dumps have, and its input, and opens in a browser as it
is.
"""

from __future__ import annotations

import argparse
import difflib
import functools
import json
import re
import sys
from pathlib import Path
from typing import Callable

ROOT = Path(__file__).resolve().parent
TEMPLATE = ROOT / "page.html"
DEFAULT_SETTINGS = "default"
INPUT = "input"
CONDITIONAL = re.compile(r"^\s*#\s*if")


def outputs(root: Path) -> dict[str, Path]:
    return {
        str(path.relative_to(root)): path
        for path in root.rglob("*")
        if path.is_file()
    }


def read(path: Path | None) -> list[str]:
    # One dump can have nothing of an example under some settings.
    if path is None:
        return ["(not formatted with these settings)"]
    return path.read_text(encoding="utf-8").split("\n")


def outcome(path: Path | None) -> str:
    if path is None:
        return "absent"
    return "declined" if path.suffix == ".err" else "formatted"


def compared(
    base: Path, head: Path, source: Callable[[str], str | None]
) -> list[dict]:
    before, after = outputs(base), outputs(head)
    names = {name.removesuffix(".err") for name in before.keys() | after.keys()}
    files = []
    for name in sorted(names):
        a = before.get(name) or before.get(name + ".err")
        b = after.get(name) or after.get(name + ".err")
        x, y = read(a), read(b)
        if x == y and outcome(a) == outcome(b):
            continue
        hunks: list[list] = []
        for line in difflib.unified_diff(x, y, lineterm="", n=3):
            header = re.match(r"@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@", line)
            if header:
                hunks.append([int(header[1]), int(header[2]), 0, []])
            elif not line.startswith(("---", "+++")):
                hunks[-1][3].append(line)
        for hunk in hunks:
            removed = "".join(l[1:] for l in hunk[3] if l[0] == "-").split()
            added = "".join(l[1:] for l in hunk[3] if l[0] == "+").split()
            hunk[2] = int("".join(removed) != "".join(added))
        files.append(
            {
                "p": name,
                "a": sum(l[0] == "+" for h in hunks for l in h[3]),
                "d": sum(l[0] == "-" for h in hunks for l in h[3]),
                "c": int(any(CONDITIONAL.match(l) for l in x + y)),
                "t": int(any(h[2] for h in hunks) or outcome(a) != outcome(b)),
                "h": hunks,
            }
        )
        text = source(name)
        if text is not None:
            files[-1]["r"] = regions(
                text.removesuffix("\n").split("\n"),
                [
                    x if outcome(a) == "formatted" else None,
                    y if outcome(b) == "formatted" else None,
                ],
                hunks,
            )
    return files


def input_of(roots: list[Path], name: str) -> str | None:
    # The head's input first: the base has none of an example it does not
    # know, and none at all from before it wrote them.
    path = next((r / name for r in roots if (r / name).is_file()), None)
    return None if path is None else path.read_text(encoding="utf-8")


def anchors(output: list[str], source: list[str]) -> list[tuple[int, int]]:
    # The lines formatting kept but for spaces and the commas it moves
    # between line ends, as pairs of an output line and an input line counted
    # from 1, which pin the output to the input.
    def kept(lines: list[str]) -> list[tuple[int, str]]:
        squeezed = (
            (n, "".join(l.split()).strip(",")) for n, l in enumerate(lines, 1)
        )
        return [(n, l) for n, l in squeezed if l]

    out, src = kept(output), kept(source)
    matcher = difflib.SequenceMatcher(None, [l for _, l in out], [l for _, l in src])
    return [
        (out[i + k][0], src[j + k][0])
        for i, j, size in matcher.get_matching_blocks()
        for k in range(size)
    ]


def regions(
    source: list[str], outputs: list[list[str] | None], hunks: list[list]
) -> list[list[int]]:
    # The input lines each hunk comes from: from the last anchor at or above
    # it to the first at or below it, in each output there is, merged where
    # they meet. Where neither side is an output, the whole input.
    sides = [
        (k, anchors(out, source)) for k, out in enumerate(outputs) if out is not None
    ]
    if not sides:
        return [[1, len(source)]]
    spans = []
    for hunk in hunks:
        found = []
        for k, pairs in sides:
            start = hunk[k]
            count = sum(l[0] in (" -", " +")[k] for l in hunk[3])
            end = start + max(count, 1) - 1
            found.append(
                (
                    max((i for o, i in pairs if o <= start), default=1),
                    min((i for o, i in pairs if o >= end), default=len(source)),
                )
            )
        spans.append([min(lo for lo, _ in found), max(hi for _, hi in found)])
    merged: list[list[int]] = []
    for lo, hi in sorted(spans):
        if merged and lo <= merged[-1][1] + 1:
            merged[-1][1] = max(merged[-1][1], hi)
        else:
            merged.append([lo, hi])
    return merged


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Put every example whose output differs between two dumps "
        "on one page to review."
    )
    parser.add_argument("base_dump", type=Path, metavar="BASE")
    parser.add_argument("head_dump", type=Path, metavar="HEAD")
    for side in ("base", "head"):
        parser.add_argument(
            f"--{side}", nargs=2, required=True, metavar=("NAME", "REVISION")
        )
    parser.add_argument("--title", required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()

    roots = [args.head_dump / INPUT, args.base_dump / INPUT]
    source = functools.cache(lambda name: input_of(roots, name))
    settings = sorted(
        (
            p.name
            for p in args.head_dump.iterdir()
            if p.is_dir() and p.name != INPUT and (args.base_dump / p.name).is_dir()
        ),
        key=lambda name: (name != DEFAULT_SETTINGS, name),
    )
    data = {
        "title": args.title,
        "base": {"name": args.base[0], "rev": args.base[1]},
        "head": {"name": args.head[0], "rev": args.head[1]},
        "settings": [
            {
                "name": name,
                "files": compared(
                    args.base_dump / name, args.head_dump / name, source
                ),
            }
            for name in settings
        ],
    }
    data["inputs"] = {
        f["p"]: source(f["p"])
        for s in data["settings"]
        for f in s["files"]
        if "r" in f
    }

    page = TEMPLATE.read_text(encoding="utf-8").replace(
        "/*DATA*/", json.dumps(data, ensure_ascii=False).replace("</", "<\\/")
    )
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(page, encoding="utf-8")
    for entry in data["settings"]:
        print(f"{entry['name']}: {len(entry['files'])} examples differ", file=sys.stderr)
    print(args.output)


if __name__ == "__main__":
    main()
