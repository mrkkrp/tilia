#!/usr/bin/env python3
"""Regenerate src/Tilia/Fixity/Interface/KnownKeys/GhcNNN.hs for a GHC series.

Usage:

    ./generate-known-keys.py --ghc /path/to/ghc-9.12.4/bin/ghc

`--ghc` defaults to whatever `ghc` is on PATH. The compiler needs no project
or package environment.

GHC writes some names into interface files as keys rather than spelling them
out, and only its own tables say which name a key stands for. This script
builds a small program against the compiler's own `ghc` package, which prints
every key and the name it stands for, and writes them out for the series that
compiler belongs to. It writes out what the module of primitive operations
exports too, which GHC has no interface file for, and the fixities declared
there, as GHCi reports them.
"""

from __future__ import annotations

import argparse
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

DUMPER = r"""
module Main (main) where

import Data.Char (ord)
import Data.List (isPrefixOf)
import GHC.Builtin.Utils (ghcPrimExports, knownKeyNames)
import GHC.Types.Avail (availNames)
import GHC.Types.Name (Name, nameModule_maybe, nameOccName, nameUnique)
import GHC.Types.Name.Occurrence (isTcClsNameSpace, isTvNameSpace, occNameSpace, occNameString)
import GHC.Types.Unique (unpkUnique)
import GHC.Unit.Module (moduleName, moduleNameString)
import GHC.Utils.Outputable (alwaysQualify, mkDumpStyle, ppr, showSDocUnsafe, withPprStyle)

main :: IO ()
main = do
  mapM_ key knownKeyNames
  mapM_ prim (concatMap availNames ghcPrimExports)

prim :: Name -> IO ()
prim n = case nameModule_maybe n of
  Nothing -> pure ()
  Just m ->
    putStrLn . concat $
      ["prim\t", moduleNameString (moduleName m), "\t", namespace n, "\t", occNameString (nameOccName n)]

key :: Name -> IO ()
key n = case nameModule_maybe n of
  Nothing -> pure ()
  Just m ->
    let qualified =
          (moduleNameString (moduleName m) <> ".")
            `isPrefixOf` showSDocUnsafe (withPprStyle (mkDumpStyle alwaysQualify) (ppr n))
     in putStrLn . concat $
          [ "key\t",
            show (ord tag),
            "\t",
            show index,
            "\t",
            moduleNameString (moduleName m),
            "\t",
            namespace n,
            "\t",
            if qualified then "q" else "u",
            "\t",
            showSDocUnsafe (ppr n)
          ]
  where
    (tag, index) = unpkUnique (nameUnique n)

namespace :: Name -> String
namespace n
  | isTcClsNameSpace space || isTvNameSpace space = "t"
  | otherwise = "v"
  where
    space = occNameSpace (nameOccName n)
"""

# What GHCi answers `:info` with for a name that has a fixity.
FIXITY = re.compile(r"^infix([lr]?) (\d+) `?(\S+?)`?$")
# A name that is written as it is rather than in parentheses.
IDENT = re.compile(r"[A-Za-z_][A-Za-z0-9_']*#*")

Key = tuple[int, int, str, str, bool, str]


def run(argv: list[str]) -> str:
    proc = subprocess.run(argv, capture_output=True, text=True)
    if proc.returncode != 0:
        sys.exit(f"{' '.join(argv)} failed:\n{proc.stderr}")
    return proc.stdout


def series_of(ghc: Path) -> tuple[str, str]:
    """The series and the full version of the compiler."""
    version = run([str(ghc), "--numeric-version"]).strip()
    major, minor = version.split(".")[:2]
    return f"{major}{int(minor):02d}", version


def dump(ghc: Path) -> tuple[list[Key], str, list[tuple[str, str]]]:
    """Every key the compiler knows with the name it stands for, the module
    of primitive operations, and the names it exports with their
    namespaces."""
    with tempfile.TemporaryDirectory() as tmp:
        source = Path(tmp) / "Dump.hs"
        source.write_text(DUMPER)
        program = Path(tmp) / "dump"
        run(
            [
                str(ghc),
                "-O0",
                "-hide-all-packages",
                "-package",
                "base",
                "-package",
                "ghc",
                "-outputdir",
                tmp,
                "-o",
                str(program),
                str(source),
            ]
        )
        out = run([str(program)])
    keys = set()
    prim_module = ""
    prim = []
    for row in out.splitlines():
        fields = row.split("\t")
        if fields[0] == "key":
            _, tag, index, module, namespace, qualified, name = fields
            keys.add((int(tag), int(index), module, namespace, qualified == "q", name))
        elif fields[0] == "prim":
            _, prim_module, namespace, name = fields
            prim.append((namespace, name))
    seen: dict[tuple[int, int], Key] = {}
    for entry in keys:
        known = seen.setdefault(entry[:2], entry)
        if known != entry:
            sys.exit(f"key {chr(entry[0])} {entry[1]} stands for both {known} and {entry}")
    return sorted(keys), prim_module, sorted(prim)


def prim_fixities(ghc: Path, module: str, names: list[str]) -> list[tuple[str, str, int]]:
    """The fixities GHCi reports for the names of the module of primitive
    operations, which has no interface file to read them out of."""
    ghci = ghc.with_name(ghc.name.replace("ghc", "ghci", 1))
    script = f":module {module}\n" + "".join(
        f":info {name if IDENT.fullmatch(name) else '(' + name + ')'}\n" for name in names
    )
    proc = subprocess.run(
        [
            str(ghci),
            "-v0",
            "-ignore-dot-ghci",
            "-XNoImplicitPrelude",
            "-XMagicHash",
            "-XUnboxedTuples",
            "-package",
            "ghc-prim",
            "-package",
            "ghc-internal",
        ],
        input=script,
        capture_output=True,
        text=True,
    )
    wanted = set(names)
    found = {}
    for line in proc.stdout.splitlines():
        match = FIXITY.match(line)
        if match and match.group(3) in wanted:
            found[match.group(3)] = (match.group(1), int(match.group(2)))
    return sorted((name, direction, precedence) for name, (direction, precedence) in found.items())


def escaped(s: str) -> str:
    return s.replace("\\", "\\\\").replace('"', '\\"')


def haskell_string(s: str) -> str:
    return '"' + escaped(s) + '"'


def haskell_lines(rows: list[str], indent: str) -> str:
    """The rows as the lines of one string literal, each on a line of its
    own."""
    return "\n".join(
        indent + ('"' if i == 0 else "\\") + escaped(row) + ("\\n\\" if i < len(rows) - 1 else '\\n"')
        for i, row in enumerate(rows)
    )


DIRECTION = {"l": "LeftAssoc", "r": "RightAssoc", "": "NoAssoc"}


def render(
    series: str,
    version: str,
    entries: list[Key],
    prim_module: str,
    prim: list[tuple[str, str]],
    fixities: list[tuple[str, str, int]],
) -> str:
    body = haskell_lines(
        [
            " ".join([chr(tag), str(index), namespace, *([module] if qualified else []), name])
            for tag, index, module, namespace, qualified, name in entries
        ],
        "  ",
    )
    exported = haskell_lines([f"{namespace} {name}" for namespace, name in prim], "    ")
    declared = "\n".join(
        ("    [ " if i == 0 else "      ")
        + f"({haskell_string(name)}, Fixity {DIRECTION[direction]} {precedence})"
        + ("" if i == len(fixities) - 1 else ",")
        for i, (name, direction, precedence) in enumerate(fixities)
    )
    dotted = f"{series[0]}.{int(series[1:])}"
    return f"""{{-# LANGUAGE OverloadedStrings #-}}

-- | The names GHC {dotted} writes into interface files as keys, and the
-- exports and fixities of the module of its primitive operations.
--
-- Generated by @generate-known-keys.py@ in the root of the repository, from
-- GHC {version}. Run that script again to update this table.
module Tilia.Fixity.Interface.KnownKeys.Ghc{series}
  ( knownKeys,
    primops,
  )
where

import Data.Text (Text)

import Tilia.Fixity (Direction (..), Fixity (..))

-- | Every name a key stands for, one a line: the tag and index of its key,
-- its namespace, @t@ or @v@, the module GHC prints it with, if it prints
-- one, and the name.
knownKeys :: Text
knownKeys =
{body}

-- | The module GHC keeps the primitive operations in, which has no
-- interface file, the names it exports, one a line after its namespace,
-- @t@ or @v@, and the fixities declared there.
primops :: (Text, Text, [(Text, Fixity)])
primops =
  ( {haskell_string(prim_module)},
{exported},
{declared}
    ]
  )
"""


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--ghc", default="ghc", help="the compiler (default: ghc on PATH)")
    args = parser.parse_args()
    # Not resolved: a wrapper around the compiler is what carries its
    # package environment, under Nix in particular.
    ghc = Path(shutil.which(args.ghc) or args.ghc)
    series, version = series_of(ghc)
    entries, prim_module, prim = dump(ghc)
    fixities = prim_fixities(ghc, prim_module, [name for namespace, name in prim if namespace == "v"])
    target = Path(__file__).resolve().parent / "src" / "Tilia" / "Fixity" / "Interface" / "KnownKeys" / f"Ghc{series}.hs"
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(render(series, version, entries, prim_module, prim, fixities))
    print(f"wrote {len(entries)} names and {len(fixities)} fixities for GHC {version} to {target}")


if __name__ == "__main__":
    main()
