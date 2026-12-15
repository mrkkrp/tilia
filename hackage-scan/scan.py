#!/usr/bin/env python3
"""Run formatters over the packages of the Hackage scan and compare what
they do with each module.

Usage:

    hackage-scan/scan.py fetch
    hackage-scan/scan.py run [FORMATTER] [--name NAME] [--only PACKAGE...]
    hackage-scan/scan.py compare RUN [BASE] [--diff] [--page [PAGE]]
    hackage-scan/scan.py record RUN
    hackage-scan/scan.py versus RUN OTHER
    hackage-scan/scan.py repro RUN [--count N] [--seed N] [MODULE...]

Run it in the development shell. README.md beside it says what each
command does and what the categories mean.
"""

from __future__ import annotations

import argparse
import collections
import concurrent.futures
import dataclasses
import datetime
import difflib
import hashlib
import json
import os
import random
import re
import shutil
import signal
import subprocess
import sys
import tarfile
import tempfile
import threading
import time
from pathlib import Path
from typing import Callable

ROOT = Path(__file__).resolve().parent.parent
HERE = ROOT / "hackage-scan"
PACKAGES = HERE / "packages"
VIEWER = ROOT / "corpus-diff-viewer" / "view.py"
PAGE = ROOT / "dist-newstyle" / "hackage-scan-comparison.html"
CATEGORIES = ["formatted", "declined", "error", "broken", "not-idempotent"]
SUFFIXES = (".hs", ".hs-boot", ".hsig")
LIMIT = 2400
TIMED_OUT = 124
# The exit codes of a Tilia run that got to its modules: success, and the
# codes of what kept single modules from being formatted.
PER_MODULE = {0} | set(range(6, 30))
NO_BUILD_PLAN = 3


@dataclasses.dataclass(frozen=True)
class Settings:
    """Settings a run formats with: their name, as Tilia's settingsName has
    it, their record, and their tilia.toml."""

    name: str
    record: Path
    toml: str

    @property
    def label(self) -> str:
        return f"the {self.name} settings"


DEFAULT = Settings("default", HERE / "record", "")
# Tilia's alternativeSettings, which differ from the defaults in every one
# but the column limit.
ALTERNATIVE = Settings(
    "alternative",
    HERE / "record'",
    "indentation = 4\nleading-commas = true\nleading-arrows = true\n",
)

RECORD_HEADER = """\
# What Tilia did with each module of the packages in `packages`, with
# {}, the last time it was recorded. Overwrite it with
# `scan.py record RUN`.
#
# formatter  The formatter and its version.
# revision   The revision of Tilia it was built from.
# ghc        The compiler on the run's PATH, whose packages Tilia sees.
# processor  The processor the run took its time on.
# jobs       How many packages it formatted at a time.
# wall       Its wall time in seconds, with both settings, or - where it
#            was resumed.
# cpu        The CPU time of everything it ran with these settings, in
#            seconds.
#
# Every other line is a module: its category, as README.md says, a digest
# of what was written in it or - where nothing was, and the module. A line
# naming a package alone is a run over the package that failed as a whole.
"""


def fail(message: str) -> None:
    sys.exit(f"scan.py: {message}")


def read(path: Path) -> str:
    try:
        return path.read_text(encoding="utf-8", errors="replace")
    except FileNotFoundError:
        return ""


def write_json(path: Path, value: object) -> None:
    # Written whole or not at all, so that an interrupted run redoes it.
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_name(path.name + ".tmp")
    tmp.write_text(json.dumps(value))
    tmp.replace(path)


def digest(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()[:12]


def git(*args: str, cwd: Path = ROOT) -> str:
    return subprocess.run(
        ["git", *args], cwd=cwd, check=True, capture_output=True, text=True
    ).stdout.strip()


def packages() -> tuple[str, list[str]]:
    """The state of Hackage's index the scan is taken at, and its packages."""
    state, names = "", []
    for line in PACKAGES.read_text().splitlines():
        if line and not line.startswith("#"):
            key, _, value = line.partition(" ")
            if key == "index-state":
                state = value
            else:
                names.append(line)
    return state, names


##########################################################################
# Processes


live: set[int] = set()
live_lock = threading.Lock()
stopping = threading.Event()


@dataclasses.dataclass
class Timed:
    """How a process ended and what it took."""

    code: int
    wall: float
    cpu: float


def timed(
    args: list[str], cwd: Path, env: dict[str, str], log: Path, limit: float
) -> Timed:
    """Run a process with its output in a log, killing it and whatever it
    started once it runs past the limit."""
    if stopping.is_set():
        raise KeyboardInterrupt
    log.parent.mkdir(parents=True, exist_ok=True)
    if limit <= 0:
        log.write_text("out of time\n")
        return Timed(TIMED_OUT, 0, 0)
    start = time.monotonic()
    with open(log, "wb") as out:
        p = subprocess.Popen(
            args,
            cwd=cwd,
            env=env,
            stdin=subprocess.DEVNULL,
            stdout=out,
            stderr=subprocess.STDOUT,
            start_new_session=True,
        )
    with live_lock:
        live.add(p.pid)
    expired = threading.Event()

    def kill() -> None:
        expired.set()
        try:
            os.killpg(p.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass

    timer = threading.Timer(limit, kill)
    timer.start()
    _, status, usage = os.wait4(p.pid, 0)
    timer.cancel()
    with live_lock:
        live.discard(p.pid)
    p.returncode = os.waitstatus_to_exitcode(status)
    return Timed(
        TIMED_OUT if expired.is_set() else p.returncode,
        time.monotonic() - start,
        usage.ru_utime + usage.ru_stime,
    )


def parallel(items: list, work: Callable, jobs: int, label: str) -> list:
    """Apply work to every item, jobs at a time, saying how far it got."""
    results, shown = [], -1
    tty = sys.stderr.isatty()
    with concurrent.futures.ThreadPoolExecutor(jobs) as pool:
        futures = [pool.submit(work, item) for item in items]
        try:
            for future in concurrent.futures.as_completed(futures):
                results.append(future.result())
                percent = 100 * len(results) // len(items)
                if tty:
                    print(
                        f"\r{label}: {len(results)} of {len(items)}",
                        end="",
                        file=sys.stderr,
                    )
                elif percent // 10 != shown // 10:
                    print(f"{label}: {percent}%", file=sys.stderr)
                shown = percent
        except BaseException:
            stopping.set()
            for future in futures:
                future.cancel()
            with live_lock:
                for pid in live:
                    try:
                        os.killpg(pid, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
            raise
    if tty and items:
        print(file=sys.stderr)
    return results


##########################################################################
# The scan's directory


class Scan:
    """The directory a scan keeps its packages, builds and runs in."""

    def __init__(self, root: Path, jobs: int) -> None:
        self.root = root
        self.jobs = jobs
        self.cabal = root / "cabal"
        self.sources = root / "sources"
        self.builds = root / "builds"
        self.runs = root / "runs"
        self.toolchain: Path | None = None

    def bin(self) -> Path:
        """Where the compiler and Cabal the formatters see are."""
        if self.toolchain is None:
            out = subprocess.run(
                [
                    "nix",
                    "build",
                    "--no-link",
                    "--print-out-paths",
                    f"{ROOT}#scan-environment",
                ],
                check=True,
                capture_output=True,
                text=True,
            ).stdout.strip()
            self.toolchain = Path(out) / "bin"
        return self.toolchain

    def environment(self, cache: Path, cabal: Path | None = None) -> dict[str, str]:
        """What a formatter runs with: nothing but the compiler and Cabal on
        PATH, and a home, a Cabal directory and a cache of the scan's own.
        """
        home = self.root / "home"
        home.mkdir(parents=True, exist_ok=True)
        return {
            "HOME": str(home),
            "PATH": str(self.bin()),
            "CABAL_DIR": str(cabal or self.cabal),
            "XDG_CACHE_HOME": str(cache),
            "XDG_CONFIG_HOME": str(home / ".config"),
            "LANG": "C.UTF-8",
        }

    def ghc(self) -> str:
        return subprocess.run(
            ["ghc", "--numeric-version"],
            env=self.environment(self.root / "home" / ".cache"),
            check=True,
            capture_output=True,
            text=True,
        ).stdout.strip()


def processor() -> str:
    for line in read(Path("/proc/cpuinfo")).splitlines():
        if line.startswith("model name"):
            return line.split(":", 1)[1].strip()
    return "unknown"


##########################################################################
# Fetching


def cabal_config(cabal: Path) -> None:
    cabal.mkdir(parents=True, exist_ok=True)
    (cabal / "config").write_text(
        "repository hackage.haskell.org\n"
        "  url: http://hackage.haskell.org/\n"
        f"remote-repo-cache: {cabal / 'packages'}\n"
        f"build-summary: {cabal / 'logs' / 'build.log'}\n"
        "remote-build-reporting: none\n"
        "jobs: $ncpus\n"
    )


def cut_index(repository: Path, state: str) -> None:
    """Cut the archive of Hackage's index at the index state, which Cabal
    honours and Tilia does not, and tabulate it again."""
    cutoff = datetime.datetime.fromisoformat(state).timestamp()
    archive = repository / "01-index.tar"
    end = None
    with tarfile.open(archive) as tar:
        while (member := tar.next()) is not None:
            tar.members.clear()
            if member.mtime > cutoff:
                end = member.offset
                break
    if end is None:
        return
    with open(archive, "r+b") as f:
        f.truncate(end)
        f.seek(end)
        f.write(bytes(1024))
    table = repository / "01-index.tar.idx"
    subprocess.run(
        ["runghc", str(HERE / "IndexTable.hs"), str(archive), str(table)], check=True
    )
    # Only `cabal update` writes Cabal's own table of the index, which
    # honours the index state, so it is kept, newer than the archive.
    (repository / "01-index.cache").touch()


def fetch(scan: Scan) -> None:
    state, names = packages()
    env = scan.environment(scan.root / "home" / ".cache")
    repository = scan.cabal / "packages" / "hackage.haskell.org"
    if not (repository / "01-index.tar").exists():
        cabal_config(scan.cabal)
        subprocess.run(
            ["cabal", "update", f"hackage.haskell.org,{state}"], env=env, check=True
        )
    cut_index(repository, state)
    scan.sources.mkdir(parents=True, exist_ok=True)
    missing = [p for p in names if not (scan.sources / p).is_dir()]

    def get(package: str) -> str | None:
        r = subprocess.run(
            ["cabal", "get", "-v0", package],
            cwd=scan.sources,
            env=env,
            capture_output=True,
            text=True,
        )
        return None if r.returncode == 0 else f"{package}: {r.stderr.strip()}"

    failed = [x for x in parallel(missing, get, scan.jobs, "fetch") if x]
    for x in failed:
        print(x, file=sys.stderr)
    if failed:
        fail(f"could not fetch {len(failed)} packages")


##########################################################################
# Formatters


@dataclasses.dataclass
class Formatter:
    """A formatter a run uses: its name, version and binary, and for Tilia
    the revision it was built from."""

    name: str
    version: str
    binary: Path
    revision: str | None = None
    changed: bool = False


def build_tilia(scan: Scan, spec: str | None) -> Formatter:
    """Build Tilia from the working tree, from a revision, or take a binary."""
    if spec is not None and Path(spec).is_file():
        return tilia_formatter(Path(spec).resolve(), None, False)
    if spec is None:
        built = cabal_build(ROOT, "exe:tilia")
        revision = git("rev-parse", "HEAD")
        built_from = ["src", "app", "tilia.cabal", "cabal.project"]
        changed = bool(git("status", "--porcelain", "--", *built_from))
        return tilia_formatter(built, revision, changed)
    try:
        revision = git("rev-parse", "--verify", f"{spec}^{{commit}}")
    except subprocess.CalledProcessError:
        fail(f"{spec} is neither a binary, a formatter nor a revision")
    binary = scan.builds / f"tilia-{revision}" / "tilia"
    if not binary.exists():
        clone = scan.builds / "tilia-clone"
        if not clone.is_dir():
            git("clone", "--quiet", "--shared", "--no-checkout", str(ROOT), str(clone))
        git("checkout", "--quiet", "--force", "--detach", revision, cwd=clone)
        print(f"Building Tilia at {revision[:8]}", file=sys.stderr)
        built = cabal_build(clone, "exe:tilia")
        binary.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(built, binary)
    return tilia_formatter(binary, revision, False)


def cabal_build(tree: Path, target: str) -> Path:
    """Build an executable in the development shell and say where it is."""
    subprocess.run(["cabal", "build", "-v0", target], cwd=tree, check=True)
    return Path(
        subprocess.run(
            ["cabal", "list-bin", "-v0", target],
            cwd=tree,
            check=True,
            capture_output=True,
            text=True,
        ).stdout.strip()
    )


def tilia_formatter(binary: Path, revision: str | None, changed: bool) -> Formatter:
    said = subprocess.run(
        [binary, "--version"], check=True, capture_output=True, text=True
    ).stdout.split()
    return Formatter("tilia", said[1], binary, revision, changed)


def build_other(scan: Scan, name: str, version: str) -> Formatter:
    """Build Fourmolu or Ormolu from Hackage with the scan's compiler."""
    binary = scan.builds / f"{name}-{version}" / name
    if not binary.exists():
        cabal = scan.builds / "cabal"
        env = scan.environment(scan.builds / "cache", cabal)
        if not (cabal / "config").exists():
            cabal_config(cabal)
            subprocess.run(["cabal", "update"], env=env, check=True)
        print(f"Building {name}-{version}", file=sys.stderr)
        subprocess.run(
            [
                "cabal",
                "install",
                f"{name}-{version}",
                f"--installdir={binary.parent}",
                "--install-method=copy",
                "--overwrite-policy=always",
            ],
            cwd=scan.builds,
            env=env,
            check=True,
        )
    return Formatter(name, version, binary)


def formatter_of(scan: Scan, spec: str | None) -> Formatter:
    m = re.fullmatch(r"(fourmolu|ormolu)-(\d+(?:\.\d+)*)", spec or "")
    if m:
        return build_other(scan, m[1], m[2])
    return build_tilia(scan, spec)


##########################################################################
# Runs


class Run:
    """One formatter over the packages of the scan, or some of them."""

    def __init__(self, scan: Scan, name: str) -> None:
        self.scan = scan
        self.name = name
        self.dir = scan.runs / name
        self.results = self.dir / "results"
        self.cache = self.dir / "cache"

    def meta(self) -> dict:
        path = self.dir / "run.json"
        if not path.exists():
            fail(f"there is no run {self.name} in {self.scan.runs}")
        return json.loads(path.read_text())

    def settings(self) -> list[Settings]:
        """Tilia formats with both settings, and another formatter with its
        own."""
        return [DEFAULT, ALTERNATIVE] if self.tilia() else [DEFAULT]

    def tilia(self) -> bool:
        return self.meta()["formatter"] == "tilia"

    def packages(self, settings: Settings) -> Path:
        return self.dir / settings.name / "packages"

    def logs(self, settings: Settings) -> Path:
        return self.dir / settings.name / "logs"

    def result(self, package: str) -> dict:
        return json.loads((self.results / f"{package}.json").read_text())

    def done(self) -> list[str]:
        return sorted(p.stem for p in self.results.glob("*.json"))

    def modules(self) -> dict[str, list[str]]:
        """What another formatter is given: what the record says Tilia
        attempted."""
        return json.loads((self.dir / "modules.json").read_text())


def fresh_copy(scan: Scan, package: str, work: Path, settings: Settings) -> list[str]:
    """Copy a package for a formatter, with the settings, and pad each of its
    modules with two empty lines, which a formatter that writes a module
    takes off."""
    shutil.rmtree(work, ignore_errors=True)
    shutil.copytree(scan.sources / package, work, symlinks=True)
    (work / "cabal.project").unlink(missing_ok=True)
    (work / "tilia.toml").unlink(missing_ok=True)
    if settings.toml:
        (work / "tilia.toml").write_text(settings.toml)
    found = sorted(
        str(p.relative_to(work))
        for p in work.rglob("*")
        if p.name.endswith(SUFFIXES) and p.is_file() and not p.is_symlink()
    )
    for f in found:
        with open(work / f, "ab") as out:
            out.write(b"\n\n")
    return found


def written(work: Path, f: str) -> bool:
    with open(work / f, "rb") as text:
        text.seek(0, os.SEEK_END)
        if text.tell() < 2:
            return True
        text.seek(-2, os.SEEK_END)
        return text.read() != b"\n\n"


def put_back(scan: Scan, package: str, work: Path, files: list[str]) -> None:
    for f in files:
        shutil.copyfile(scan.sources / package / f, work / f)


def format_with_tilia(
    run: Run, formatter: Formatter, package: str, settings: Settings
) -> dict:
    """Format a package with `tilia inplace`, then check what it wrote with
    `tilia check`."""
    scan = run.scan
    work = run.packages(settings) / package
    found = fresh_copy(scan, package, work, settings)
    env = scan.environment(run.cache)
    first = run.logs(settings) / f"{package}.inplace"
    project = work / "cabal.project"
    passes = []
    plan = "allow-newer"
    project.write_text("packages: .\nallow-newer: all\n")
    checks = ["--check-ast", "--check-idempotence", "all"]
    inplace = [str(formatter.binary), "inplace", *checks]
    passes.append(timed(inplace, work, env, first, LIMIT))
    # Releases before 0.3 ask Cabal for a build plan, which can be refused.
    if passes[-1].code == NO_BUILD_PLAN:
        plan = "plain"
        project.write_text("packages: .\n")
        passes.append(timed(inplace, work, env, first, LIMIT))
        if passes[-1].code == NO_BUILD_PLAN:
            plan = None
    code = passes[-1].code
    wrote = [f for f in found if written(work, f)]
    put_back(scan, package, work, [f for f in found if f not in wrote])
    check = None
    if plan and code in PER_MODULE:
        args = [str(formatter.binary), "check", *checks]
        second = run.logs(settings) / f"{package}.check"
        passes.append(timed(args, work, env, second, LIMIT))
        check = passes[-1].code
    return {
        "plan": plan,
        "inplace": code,
        "check": check,
        "found": len(found),
        "written": {f: digest(work / f) for f in wrote},
        "wall": sum(p.wall for p in passes),
        "cpu": sum(p.cpu for p in passes),
    }


def format_with_other(
    run: Run, formatter: Formatter, package: str, modules: list[str]
) -> dict:
    """Format each module of a package with Fourmolu or Ormolu, one process
    per module on one core, then check what it wrote."""
    scan = run.scan
    work = run.packages(DEFAULT) / package
    fresh_copy(scan, package, work, DEFAULT)
    env = scan.environment(run.cache)
    logs = run.logs(DEFAULT) / package
    shutil.rmtree(logs, ignore_errors=True)

    def each(mode: str, i: int, f: str, deadline: float) -> Timed:
        args = [str(formatter.binary), "--mode", mode, f, "+RTS", "-N1", "-RTS"]
        return timed(args, work, env, logs / f"{i}.{mode}", deadline - time.monotonic())

    deadline = time.monotonic() + LIMIT
    firsts = [each("inplace", i, f, deadline) for i, f in enumerate(modules)]
    wrote = [written(work, f) for f in modules]
    put_back(scan, package, work, [f for f in modules if not written(work, f)])
    deadline = time.monotonic() + LIMIT
    rows = []
    for i, f in enumerate(modules):
        second = each("check", i, f, deadline) if wrote[i] else None
        rows.append(
            {
                "file": f,
                "inplace": firsts[i].code,
                "check": second.code if second else None,
                "digest": digest(work / f) if wrote[i] else None,
                "wall": firsts[i].wall,
                "cpu": firsts[i].cpu + (second.cpu if second else 0),
            }
        )
    return {
        "modules": rows,
        "wall": sum(r["wall"] for r in rows),
        "cpu": sum(r["cpu"] for r in rows),
    }


def size(scan: Scan, package: str) -> int:
    return sum(
        p.stat().st_size
        for p in (scan.sources / package).rglob("*")
        if p.name.endswith(SUFFIXES) and p.is_file()
    )


def execute(scan: Scan, formatter: Formatter, name: str, only: list[str] | None) -> Run:
    """Run a formatter over the packages it has not formatted yet."""
    _, names = packages()
    if only:
        unknown = sorted(set(only) - set(names))
        if unknown:
            fail(f"not packages of the scan: {', '.join(unknown)}")
        names = only
    missing = [p for p in names if not (scan.sources / p).is_dir()]
    if missing:
        fail(f"{len(missing)} packages are not fetched: run scan.py fetch")
    run = Run(scan, name)
    identity = {
        "formatter": formatter.name,
        "version": formatter.version,
        "revision": formatter.revision,
        "changed": formatter.changed,
    }
    if formatter.name == "tilia" and (formatter.changed or not formatter.revision):
        identity["binary"] = hashlib.sha256(formatter.binary.read_bytes()).hexdigest()
    if (run.dir / "run.json").exists():
        meta = run.meta()
        if {k: meta.get(k) for k in identity} != identity:
            print(f"Starting {name} over: its formatter changed", file=sys.stderr)
            shutil.rmtree(run.dir)
    if not (run.dir / "run.json").exists():
        run.dir.mkdir(parents=True)
        shutil.copy2(formatter.binary, run.dir / formatter.name)
        meta = {**identity, "ghc": scan.ghc(), "wall": None}
        write_json(run.dir / "run.json", meta)
        if formatter.name != "tilia":
            reference = read_record(DEFAULT.record)
            modules: dict[str, list[str]] = collections.defaultdict(list)
            for key in reference.entries:
                package, _, f = key.partition("/")
                if f:
                    modules[package].append(f)
            (run.dir / "modules.json").write_text(json.dumps(modules))
    binary = run.dir / formatter.name
    formatter = dataclasses.replace(formatter, binary=binary)
    done = set(run.done())
    todo = sorted(
        (p for p in names if p not in done), key=lambda p: size(scan, p), reverse=True
    )
    if formatter.name == "tilia":
        work = lambda p, s: format_with_tilia(run, formatter, p, s)
    else:
        given = run.modules()
        work = lambda p, _: format_with_other(run, formatter, p, given.get(p, []))

    def one(package: str) -> None:
        result = {s.name: work(package, s) for s in run.settings()}
        write_json(run.results / f"{package}.json", result)
        if any(r.get("inplace") == TIMED_OUT for r in result.values()):
            print(f"\n{package}: out of time", file=sys.stderr)

    if todo:
        start = time.monotonic()
        parallel(todo, one, scan.jobs, name)
        meta.update(
            processor=processor(),
            jobs=scan.jobs,
            wall=(time.monotonic() - start if not done and not only else None),
        )
        write_json(run.dir / "run.json", meta)
    return run


##########################################################################
# What became of each module


@dataclasses.dataclass
class Module:
    """What a formatter did with a module: its category, the cause where it
    is not formatted, what the formatter said, and a digest of what it
    wrote."""

    category: str
    cause: str = ""
    detail: str = ""
    digest: str | None = None


BULLET = re.compile(r"^    · (.*)$")
NAMED = re.compile(
    r"^(?:formatting|cannot parse|cannot read|cannot write|will not format"
    r"|cannot tell what) (\S+?\.(?:hs-boot|hsig|hs))(?=[:\s]|$)"
)
DIFF = re.compile(r"^diff --git a/(\S+) b/")
# What Tilia's own check reports about comments alone, as opposed to the
# program and the flags of the header.
COMMENT_ONLY = re.compile(
    r"^(?:in one configuration, )?(?:lost `|gained `|`.*` became `|"
    r"the module's \d+ documentation comments became)"
)
# Given files, both Fourmolu and Ormolu exit with 100 or 102 whatever went
# wrong, so what went wrong is read from what they print, alike in both.
MESSAGES = [
    ("The GHC parser (in Haddock mode) failed", "error", "cannot parse"),
    ("Parsing of formatted code failed", "broken",
     "its own check: the output does not parse"),
    ("AST of input and AST of formatted code differ", "broken",
     "its own check: the AST differs"),
    ("The comments of the output do not correspond", "error",
     "its own comment check failed"),
    ("Formatting is not idempotent", "not-idempotent", "its own idempotence check"),
    ("The following GHC options were not recognized", "error",
     "unrecognised GHC options"),
    ("Parsing this .cabal file failed", "error", "the .cabal file does not parse"),
    ("Failed to load", "error", "its configuration does not load"),
    ("out of time", "error", "out of time"),
]
MAGIC = re.compile(r"\{-\s*(FOURMOLU|ORMOLU)_DISABLE\s*-\}")


def generic(text: str) -> str:
    """A message with file names, positions and quoted code taken out."""
    t = re.sub(r"\S+\.hs(:\(?\d+[,:]?\d*\)?(-\(?\d+,?\d*\)?)?)?", "<file>", text)
    t = re.sub(r"\b(line|lines|column) \d+\b", r"\1 N", t)
    t = re.sub(r"`[^`']*'", "`…'", t)
    t = re.sub(r"`[^`]*`", "`…`", t)
    t = re.sub(r"\d+", "N", t)
    return t[:140]


def squashed(text: str) -> str:
    return " ".join(text.split())[:300]


def bullets(text: str) -> list[str]:
    """The bullet items of a Tilia report, each joined to one line."""
    out, cur = [], None
    for line in text.splitlines():
        m = BULLET.match(line)
        if m:
            if cur:
                out.append(cur)
            cur = m[1]
        elif cur is not None and line.startswith("      "):
            cur += " " + line.strip()
        else:
            if cur:
                out.append(cur)
            cur = None
    if cur:
        out.append(cur)
    return out


def tilia_category(item: str) -> tuple[str, str]:
    """The category of a module Tilia's report names, and its cause."""
    if item.startswith("will not format"):
        return "declined", generic(re.sub(r"^will not format \S+?: ", "", item))
    if " changed the program: " in item:
        why = item.split(" changed the program: ", 1)[1]
        if COMMENT_ONLY.match(why):
            return "error", "its own comment check failed"
        return "broken", "its own check: " + generic(why)
    if " is not idempotent: " in item:
        return "not-idempotent", "its own idempotence check"
    if item.startswith("cannot parse"):
        return "error", "cannot parse: " + generic(item.split(": ", 1)[-1])
    return "error", generic(item)


def tilia_modules(
    run: Run, settings: Settings, package: str, result: dict
) -> dict[str, Module]:
    """What Tilia did with each module of a package it was run over, keyed
    by the module's path, or by the empty path where the run failed."""
    out = {}
    code = result["inplace"]
    if code not in PER_MODULE:
        why = "out of time" if code == TIMED_OUT else f"exit {code}"
        out[""] = Module("error", f"the run over the package failed: {why}")
    second = {}
    check = result["check"]
    said = read(run.logs(settings) / f"{package}.check")
    for line in said.splitlines():
        m = DIFF.match(line)
        if m:
            second.setdefault(m[1], "its output would be reformatted")
    for item in bullets(said):
        m = NAMED.match(item)
        if m:
            second.setdefault(m[1], "the second pass: " + generic(item))
    for f, d in result["written"].items():
        if check not in {None, 1} | PER_MODULE:
            out[f] = Module("not-idempotent", f"the second pass failed: {check}")
        elif f in second:
            out[f] = Module("not-idempotent", second[f])
        else:
            out[f] = Module("formatted")
        out[f].digest = d
    for item in bullets(read(run.logs(settings) / f"{package}.inplace")):
        m = NAMED.match(item)
        if m and m[1] not in out:
            out[m[1]] = Module(*tilia_category(item), item[:300])
    return out


def failure(text: str) -> tuple[str, str]:
    """The category and the cause of a failure, from what Fourmolu or
    Ormolu printed."""
    for needle, category, cause in MESSAGES:
        if needle in text:
            if cause == "cannot parse":
                lines = [l.strip() for l in text.splitlines() if l.strip()]
                rest = " ".join(lines[2:])
                rest = re.sub(
                    r"\{?Resolved: |ErrorWithoutFlag|\[GHC-\d+\]|[{}]", " ", rest
                )
                cause = "cannot parse: " + generic(" ".join(rest.split()))
            return category, cause
    first = next((l.strip() for l in text.splitlines() if l.strip()), "")
    return "error", "an exception: " + generic(first)


def other_modules(
    run: Run, settings: Settings, package: str, result: dict
) -> dict[str, Module]:
    """What Fourmolu or Ormolu did with each module of a package."""
    out = {}
    logs = run.logs(settings) / package
    for i, r in enumerate(result["modules"]):
        if r["digest"]:
            if r["check"] == 0:
                m = Module("formatted")
            elif r["check"] == 100:
                m = Module("not-idempotent", "its output would be reformatted")
            else:
                said = read(logs / f"{i}.check")
                cause = "the second pass: " + failure(said)[1]
                m = Module("not-idempotent", cause, squashed(said))
            m.digest = r["digest"]
        else:
            said = read(logs / f"{i}.inplace")
            if r["inplace"] == 0:
                off = MAGIC.search(read(run.scan.sources / package / r["file"]))
                cause = "a magic comment turns formatting off" if off else ""
                m = Module("formatted", cause or "already formatted")
            else:
                m = Module(*failure(said), squashed(said))
        out[r["file"]] = m
    return out


def modules_of(run: Run, settings: Settings) -> dict[str, Module]:
    """What the run's formatter did with each module with the settings,
    keyed by the package and the module's path in it."""
    classify = tilia_modules if run.tilia() else other_modules
    out = {}
    for package in run.done():
        result = run.result(package)[settings.name]
        for f, m in classify(run, settings, package, result).items():
            out[f"{package}/{f}" if f else package] = m
    return out


##########################################################################
# Records


@dataclasses.dataclass
class Record:
    """What a run did, as the record keeps it: how it was made, and each
    module's category and the digest of what was written in it."""

    header: dict[str, str]
    entries: dict[str, tuple[str, str | None]]


def record_of(
    run: Run, settings: Settings, modules: dict[str, Module] | None = None
) -> Record:
    """What a run did with the settings, as the record keeps it."""
    meta = run.meta()
    revision = meta["revision"]
    if revision and meta["changed"]:
        revision += " with changes"
    cpu = sum(run.result(p)[settings.name]["cpu"] for p in run.done())
    header = {
        "formatter": f"{meta['formatter']} {meta['version']}",
        "revision": revision,
        "ghc": meta["ghc"],
        "processor": meta.get("processor"),
        "jobs": str(meta.get("jobs")),
        "wall": "-" if meta["wall"] is None else str(round(meta["wall"])),
        "cpu": str(round(cpu)),
    }
    if modules is None:
        modules = modules_of(run, settings)
    entries = {k: (m.category, m.digest) for k, m in modules.items()}
    return Record({k: v for k, v in header.items() if v}, entries)


def read_record(path: Path) -> Record:
    if not path.exists():
        fail(f"there is no record at {path}: record a run first")
    header, entries = {}, {}
    for line in path.read_text().splitlines():
        if not line or line.startswith("#"):
            continue
        words = line.split(maxsplit=2)
        if words[0] in CATEGORIES and len(words) == 3:
            entries[words[2]] = (words[0], None if words[1] == "-" else words[1])
        else:
            key, _, value = line.partition(" ")
            header[key] = value
    return Record(header, entries)


def write_record(settings: Settings, record: Record) -> None:
    width = max(map(len, CATEGORIES)) + 2
    lines = [RECORD_HEADER.format(settings.label)]
    lines += [f"{k} {v}" for k, v in record.header.items()]
    lines.append("")
    lines += [
        f"{c:<{width}}{d or '-':<14}{k}" for k, (c, d) in sorted(record.entries.items())
    ]
    settings.record.write_text("\n".join(lines) + "\n")


def record(scan: Scan, name: str) -> None:
    run = Run(scan, name)
    meta = run.meta()
    if not run.tilia():
        fail("only a run of Tilia is recorded")
    if not meta["revision"] or meta["changed"]:
        fail("record a run of a commit, so that it can be built again")
    _, names = packages()
    left = set(names) - set(run.done())
    if left:
        fail(f"{name} has not formatted {len(left)} packages")
    for settings in run.settings():
        write_record(settings, record_of(run, settings))
        print(f"Recorded {name} in {settings.record.relative_to(ROOT)}")


##########################################################################
# Comparing two runs


def tally(entries: dict[str, tuple[str, str | None]]) -> collections.Counter:
    return collections.Counter(c for k, (c, _) in entries.items() if "/" in k)


def hours(seconds: str | None) -> str:
    if not seconds or seconds == "-":
        return "-"
    s = int(seconds)
    return f"{s / 60:.1f} min" if s < 3600 else f"{s / 3600:.2f} h"


def short(revision: str | None) -> str:
    return revision[:12] + revision[40:] if revision else "-"


def compare(
    scan: Scan, name: str, base: str | None, diff: bool, page: Path | None
) -> int:
    """Compare a run with another or with the record under each settings
    both have, and say whether they differ."""
    run = Run(scan, name)
    other = Run(scan, base) if base else None
    label = base or "the record"
    _, names = packages()
    shared = set(run.done()) & set(other.done() if other else names)
    sides = []
    for settings in run.settings():
        if other and settings not in other.settings():
            continue
        modules = modules_of(run, settings)
        ours = record_of(run, settings, modules)
        if other:
            theirs = record_of(other, settings)
        else:
            theirs = read_record(settings.record)
        for r in (ours, theirs):
            r.entries = {
                k: v for k, v in r.entries.items() if k.split("/")[0] in shared
            }
        sides.append((settings, theirs, ours, modules))
    shown = {"revision": short, "wall": hours}
    print(f"{'':12}{label:<40}{name}")
    for key in ("formatter", "revision", "ghc", "processor", "jobs", "wall"):
        show = shown.get(key, lambda v: v or "-")
        x, y = (sides[0][i].header.get(key) for i in (1, 2))
        print(f"{key:12}{show(x):<40}{show(y)}")
    for settings, theirs, ours, _ in sides:
        x, y = (hours(r.header.get("cpu")) for r in (theirs, ours))
        print(f"{'cpu':12}{x:<40}{y}    ({settings.label})")
    if sides[0][1].header.get("ghc") != sides[0][2].header.get("ghc"):
        print("\nThe two ran with different compilers, so Tilia saw other packages.")
    if len(shared) < len(names):
        print(f"\nOver the {len(shared)} packages both formatted.")
    changed, differ = {}, False
    for settings, theirs, ours, modules in sides:
        print(f"\nWith {settings.label}:")
        a, b = tally(theirs.entries), tally(ours.entries)
        total = sum(b.values()) or 1
        print(f"\n{'':16}{'before':>10}{'after':>10}")
        for c in CATEGORIES:
            print(f"{c:16}{a[c]:>10}{b[c]:>10}{100 * b[c] / total:>9.2f}%")
        moved = collections.defaultdict(list)
        rewritten, gone, new = [], [], []
        for k in sorted(theirs.entries.keys() | ours.entries.keys()):
            x, y = theirs.entries.get(k), ours.entries.get(k)
            if y is None:
                gone.append(k)
            elif x is None:
                new.append(k)
            elif x[0] != y[0]:
                moved[(x[0], y[0])].append(k)
            elif x[1] != y[1]:
                rewritten.append(k)
        for (x, y), ks in sorted(moved.items()):
            print(f"\n{x} → {y} ({len(ks)}):")
            for k in ks:
                print(f"  {k}")
                said = modules[k].detail or modules[k].cause
                if said:
                    print(f"      {said}")
        for title, ks in [
            ("Written differently", rewritten),
            (f"Only in {label}", gone),
            (f"Only in {name}", new),
        ]:
            if ks:
                print(f"\n{title} ({len(ks)}):")
                for k in ks:
                    cause = modules[k].cause if k in modules else ""
                    print(f"  {k}" + (f": {cause}" if cause else ""))
        keys = [k for ks in [*moved.values(), rewritten, gone, new] for k in ks]
        keys = [k for k in keys if "/" in k]
        if keys:
            changed[settings] = keys
        differ = differ or bool(keys or gone or new)
    if changed and (diff or page):
        if other is None:
            other = recorded_run(scan, changed)
        if diff:
            show_diffs(scan, run, other, changed)
        if page:
            revisions = [short(sides[0][i].header.get("revision")) for i in (1, 2)]
            write_page(run, other, [label, name], revisions, changed, page)
    return int(differ)


def recorded_run(scan: Scan, changed: dict[Settings, list[str]]) -> Run:
    """A run of the recorded revision over the packages of some modules,
    saying which come out of it other than the record says."""
    revision = read_record(DEFAULT.record).header.get("revision", "")
    if not revision or " " in revision:
        fail("the record names no revision to build")
    involved = sorted({k.split("/")[0] for ks in changed.values() for k in ks})
    run = Run(scan, f"tilia-{revision[:8]}")
    if not (run.dir / "run.json").exists() or set(involved) - set(run.done()):
        run = execute(scan, build_tilia(scan, revision), run.name, involved)
    for settings, keys in changed.items():
        again = record_of(run, settings).entries
        recorded = read_record(settings.record).entries
        drifted = [k for k in keys if again.get(k) != recorded.get(k)]
        if drifted:
            print(
                f"\nWith {settings.label}, {len(drifted)} modules come out of "
                f"{revision[:8]} other than the record says, so they are "
                "compared with what it writes now."
            )
    return run


def text(run: Run, settings: Settings, key: str) -> Path:
    """What a run left in a module: what it wrote, or the module as it was."""
    out = run.packages(settings) / key
    return out if out.exists() else run.scan.sources / key


def show_diffs(
    scan: Scan, run: Run, other: Run, changed: dict[Settings, list[str]]
) -> None:
    """Print how the two runs wrote each module that changed."""
    for settings, keys in changed.items():
        print(f"\n# With {settings.label}\n")
        for k in keys:
            a, b = (read(text(r, settings, k)).splitlines(True) for r in (other, run))
            sys.stdout.writelines(difflib.unified_diff(a, b, f"a/{k}", f"b/{k}"))


def dump(run: Run, changed: dict[Settings, list[str]], into: Path) -> Path:
    """Lay what a run made of the modules that changed out as
    corpus-diff-viewer/view.py reads a dump."""
    for settings, keys in changed.items():
        modules = modules_of(run, settings)
        for k in keys:
            m = modules.get(k) or modules.get(k.split("/")[0])
            out = into / settings.name / k
            source = into / "input" / k
            for path in (out, source):
                path.parent.mkdir(parents=True, exist_ok=True)
            if not source.exists():
                source.symlink_to(run.scan.sources / k)
            if m and (m.digest or m.category == "formatted"):
                out.symlink_to(text(run, settings, k))
            elif m:
                out.with_name(out.name + ".err").write_text(m.detail or m.cause)
    return into


def write_page(
    run: Run,
    other: Run,
    names: list[str],
    revisions: list[str],
    changed: dict[Settings, list[str]],
    page: Path,
) -> None:
    """Write a page of how the two runs wrote each module that changed."""
    sys.stdout.flush()
    with tempfile.TemporaryDirectory(prefix="hackage-scan-") as tmp:
        subprocess.run(
            [
                VIEWER,
                dump(other, changed, Path(tmp) / "base"),
                dump(run, changed, Path(tmp) / "head"),
                "--base",
                names[0],
                revisions[0],
                "--head",
                names[1],
                revisions[1],
                "--title",
                "Hackage scan",
                "--output",
                page,
            ],
            check=True,
        )


##########################################################################
# Judging runs with the oracle


def build_oracle(scan: Scan) -> Path:
    built = cabal_build(HERE / "oracle", "exe:oracle")
    binary = scan.builds / "oracle"
    binary.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(built, binary)
    return binary


def verdicts(run: Run, oracle: Path, ghc: str, written: set[str]) -> dict:
    """The oracle's verdict on each module the run wrote."""
    scan = run.scan
    out_dir = run.dir / "verdicts"
    stamp = hashlib.sha256(oracle.read_bytes()).hexdigest()
    if read(out_dir / "oracle") != stamp:
        shutil.rmtree(out_dir, ignore_errors=True)
        out_dir.mkdir(parents=True)
        (out_dir / "oracle").write_text(stamp)
    by_package = collections.defaultdict(list)
    for k in written:
        package, f = k.split("/", 1)
        by_package[package].append(f)

    def judge(package: str) -> None:
        result = out_dir / f"{package}.jsonl"
        if result.exists():
            return
        jobs = out_dir / f"{package}.jobs"
        src = scan.sources / package
        jobs.write_text(
            "".join(
                f"{src}\t{f}\t{src / f}\t{run.packages(DEFAULT) / package / f}\n"
                for f in sorted(by_package[package])
            )
        )
        tmp = result.with_suffix(".tmp")
        with open(tmp, "wb") as out, open(out_dir / f"{package}.err", "wb") as err:
            subprocess.run(
                [str(oracle), ghc, str(jobs), "+RTS", "-M4g", "-RTS"],
                stdout=out,
                stderr=err,
                env={**os.environ, "LANG": "C.UTF-8"},
            )
        tmp.replace(result)

    parallel(sorted(by_package), judge, scan.jobs, f"judging {run.name}")
    found = {}
    for package in by_package:
        for line in read(out_dir / f"{package}.jsonl").splitlines():
            v = json.loads(line)
            found[f"{package}/{v['file']}"] = v
    return found


def pair_altered(lost: list[str], gained: list[str]) -> tuple[int, int, int]:
    """Pair lost and gained comments that are one comment changed: alike
    texts, or one split into or merged from several in a row."""
    lost, gained = list(lost), list(gained)
    altered = 0
    for a, b in [(lost, gained), (gained, lost)]:
        for t in list(a):
            for i in range(len(b)):
                for j in range(i + 2, min(len(b), i + 6) + 1):
                    if " ".join(b[i:j]) == t:
                        a.remove(t)
                        del b[i:j]
                        altered += 1
                        break
                else:
                    continue
                break
    for t in list(lost):
        best, score = None, 0.6
        for g in gained:
            s = difflib.SequenceMatcher(None, t, g, autojunk=False).ratio()
            if s >= score:
                best, score = g, s
        if best is not None:
            lost.remove(t)
            gained.remove(best)
            altered += 1
    return len(lost), len(gained), altered


COMMENT_KINDS = ["lost", "gained", "altered", "reordered"]


def comment_kinds(c: dict | None) -> dict | None:
    if not c or c.get("verdict") != "judged":
        return None
    lost, gained, altered = pair_altered(c["lost"], c["gained"])
    lost += c["lostCount"] - len(c["lost"])
    gained += c["gainedCount"] - len(c["gained"])
    kinds = {"lost": lost, "gained": gained, "altered": altered}
    return {**kinds, "reordered": c["reordered"]}


def oracle_cause(why: str) -> str:
    """The kind of difference the oracle found."""
    w = why.split("]: ", 1)[1] if why.startswith("in the configuration [") else why
    w = w.removeprefix("with macros expanded, ")
    if w.startswith("documentation only: "):
        return "documentation only: " + oracle_cause(
            w.removeprefix("documentation only: ")
        )
    if w.startswith("the output does not parse"):
        return "the output does not parse"
    if w.startswith("the header's flags changed"):
        return "the header's flags changed"
    if w.startswith("the imports of"):
        return "the imports bring different names into scope"
    if w.startswith("the directive") or w.startswith("the output's conditionals"):
        return "the CPP directives changed"
    if "documentation comment" in w:
        return "a Haddock changed"
    return "the syntax tree changed: " + generic(w.split(" > ")[-1])


CONDITIONAL = re.compile(r"^\s*#\s*(if|ifdef|ifndef)\b", re.M)


def judged(run: Run, oracle: Path, ghc: str, keys: list[str]) -> list[dict]:
    """Each module of the scan in its category for a run, by what its
    formatter said and by the oracle's verdict on what it wrote."""
    tilia = run.tilia()
    own = modules_of(run, DEFAULT)
    written = {k for k in keys if k in own and own[k].digest}
    found = verdicts(run, oracle, ghc, written)
    records = []
    for k in keys:
        package, f = k.split("/", 1)
        m = own.get(k)
        if m is None:
            failed = own.get(package)
            m = failed or Module("error", "not attempted" if tilia else "not run")
        rec = {
            "module": k,
            "category": m.category,
            "cause": m.cause,
            "detail": m.detail,
            "written": bool(m.digest),
            "cpp": bool(CONDITIONAL.search(read(run.scan.sources / k))),
        }
        if m.category == "broken":
            rec["broken_by"] = "own check"
        if m.digest:
            v = found.get(k) or {}
            program = v.get("program") or {}
            if program.get("verdict") == "differs":
                why = program["why"]
                rec.update(
                    category="broken",
                    cause=oracle_cause(why),
                    detail=why[:300],
                    broken_by="oracle",
                    documentation_only="documentation only: " in why,
                )
            rec["program"] = program.get("verdict", "missing")
            rec["comments"] = comment_kinds(v.get("comments"))
        records.append(rec)
    return records


def summary(records: list[dict]) -> dict:
    cats = collections.Counter(r["category"] for r in records)
    causes = {
        c: collections.Counter(
            r["cause"] for r in records if r["category"] == c
        ).most_common(12)
        for c in CATEGORIES
    }
    written = [r for r in records if r["written"]]
    kinds = collections.Counter()
    defects = unjudged = 0
    for r in written:
        k = r.get("comments")
        if k is None:
            unjudged += 1
            continue
        hit = [kind for kind in COMMENT_KINDS if k[kind]]
        kinds.update(hit)
        defects += bool(hit)
    broken = [r for r in records if r["category"] == "broken"]
    return {
        "modules": len(records),
        "categories": {c: cats[c] for c in CATEGORIES},
        "with_cpp": {
            c: sum(1 for r in records if r["cpp"] and r["category"] == c)
            for c in CATEGORIES
        },
        "broken": {
            "by its own check": sum(1 for r in broken if r["broken_by"] == "own check"),
            "by the oracle, in the code": sum(
                1
                for r in broken
                if r["broken_by"] == "oracle" and not r["documentation_only"]
            ),
            "by the oracle, in Haddocks alone": sum(
                1
                for r in broken
                if r["broken_by"] == "oracle" and r["documentation_only"]
            ),
        },
        "causes": causes,
        "written": len(written),
        "program": dict(collections.Counter(r["program"] for r in written)),
        "comment_defects": {
            "any": defects,
            **{k: kinds[k] for k in COMMENT_KINDS},
            "unjudged": unjudged,
        },
    }


def versus(scan: Scan, a: str, b: str) -> None:
    runs = [Run(scan, a), Run(scan, b)]
    metas = [r.meta() for r in runs]
    if metas[0]["ghc"] != metas[1]["ghc"]:
        print("The two ran with different compilers.", file=sys.stderr)
    both = set(runs[0].done()) & set(runs[1].done())
    keys = sorted(
        k
        for k in read_record(DEFAULT.record).entries
        if "/" in k and k.split("/", 1)[0] in both
    )
    oracle = build_oracle(scan)
    summaries = []
    for run, meta in zip(runs, metas, strict=True):
        records = judged(run, oracle, meta["ghc"], keys)
        write_json(run.dir / "judged.json", records)
        summaries.append(summary(records))
    names = [f"{m['formatter']} {m['version']}" for m in metas]
    total = len(keys)
    print(f"modules: {total}")
    print(f"{'':16}{names[0]:>22}{names[1]:>22}")
    rows = [(c, [s["categories"][c] for s in summaries]) for c in CATEGORIES]
    rows.append(("comment defects", [s["comment_defects"]["any"] for s in summaries]))
    for title, ns in rows:
        print(f"{title:16}" + "".join(f"{n:>13} {100 * n / total:6.2f}%" for n in ns))
    for name, s in zip(names, summaries, strict=True):
        print(f"\n{name}: wrote {s['written']}, oracle {s['program']}")
        print(f"  broken: {s['broken']}")
        print(f"  comments: {s['comment_defects']}")
        print(f"  with CPP: {s['with_cpp']}")
        for c in CATEGORIES[1:]:
            if s["causes"][c]:
                print(f"  {c}:")
                for cause, n in s["causes"][c]:
                    print(f"    {n:6}  {cause}")


##########################################################################
# Reproductions


def describe(oracle: Path, ghc: str, src: Path, f: str) -> dict | None:
    out = subprocess.run(
        [str(oracle), "--describe", ghc, str(src), f], capture_output=True, text=True
    ).stdout
    return json.loads(out or "null")


def module_name(rel: str) -> str:
    return rel.rsplit(".", 1)[0].replace("/", ".")


def one_module_package(
    scan: Scan, oracle: Path, ghc: str, key: str, where: Path, settings: Settings
) -> str:
    """Make a package of the module alone, with its component's edition,
    extensions and dependencies and the settings, and return its path
    there."""
    package, f = key.split("/", 1)
    d = describe(oracle, ghc, scan.sources / package, f)
    rel = f
    if d:
        for s in sorted(d["directories"], key=len, reverse=True):
            s = os.path.normpath(s)
            if s != "." and f.startswith(s + "/"):
                rel = f[len(s) + 1 :]
                break
    shutil.rmtree(where, ignore_errors=True)
    (where / rel).parent.mkdir(parents=True, exist_ok=True)
    src = (scan.sources / key).read_bytes()
    (where / "input").write_bytes(src + b"\n\n")
    own = package.rsplit("-", 1)[0]
    deps = [x for x in (d or {}).get("depends", ["base"]) if x != own]
    if d is None or d["main"]:
        stanza = f"executable repro\n  main-is: {rel}\n"
    else:
        stanza = f"library\n  exposed-modules: {module_name(rel)}\n"
    body = (
        f"cabal-version: 3.0\nname: repro\nversion: 0\n\n{stanza}"
        f"  hs-source-dirs: .\n"
        f"  default-language: {(d or {}).get('language', 'Haskell2010')}\n"
    )
    exts = (d or {}).get("extensions", [])
    if exts:
        body += "  default-extensions: " + ", ".join(exts) + "\n"
    body += "  build-depends: " + ", ".join(deps or ["base"]) + "\n"
    (where / "repro.cabal").write_text(body)
    (where / "cabal.project").write_text("packages: .\nallow-newer: all\n")
    if settings.toml:
        (where / "tilia.toml").write_text(settings.toml)
    return rel


def reproduce(
    scan: Scan, meta: dict, binary: Path, oracle: Path, where: Path, rel: str
) -> dict:
    """Format a module where it was put, as its run did, with a fresh cache,
    and judge what comes out."""
    inp = (where / "input").read_bytes()
    (where / rel).write_bytes(inp)
    env = scan.environment(where / ".cache")

    def bare(args: list[str], stdin: bytes | None = None) -> tuple:
        try:
            p = subprocess.run(
                [str(binary), *args],
                cwd=where,
                env=env,
                input=stdin,
                capture_output=True,
                timeout=600,
            )
            return (p.returncode, p.stdout, p.stderr.decode("utf-8", "replace"))
        except subprocess.TimeoutExpired:
            return TIMED_OUT, b"", "out of time"

    if meta["formatter"] == "tilia":
        args = ["for-editor", "--check-ast", "--check-idempotence", rel]
        code, out, said = bare(args, inp)
        res = {"exit": code, "said": said[-600:]}
        if code != 0 or "will not format" in said:
            if "will not format" in said:
                res["category"] = "declined"
            elif "changed the program" in said:
                why = squashed(said.split("changed the program: ", 1)[-1])
                res["category"] = "error" if COMMENT_ONLY.match(why) else "broken"
            elif "is not idempotent" in said:
                res["category"] = "not-idempotent"
            else:
                res["category"] = "error"
            return res
        (where / "output").write_bytes(out)
        again, out2, _ = bare(args, out)
        stable = again == 0 and out2 == out
    else:
        code, _, said = bare(["--mode", "inplace", rel])
        res = {"exit": code, "said": said[-600:]}
        if code != 0:
            res["category"] = failure(said)[0]
            return res
        shutil.copy(where / rel, where / "output")
        stable = bare(["--mode", "check", rel])[0] == 0
    jobs = where / "oracle.jobs"
    jobs.write_text(f"{where}\t{rel}\t{where / 'input'}\t{where / 'output'}\n")
    judged = subprocess.run(
        [str(oracle), meta["ghc"], str(jobs)], capture_output=True, text=True
    ).stdout
    v = res["oracle"] = json.loads(judged) if judged.strip() else None
    if v and v["program"]["verdict"] == "differs":
        res["category"] = "broken"
    elif not stable:
        res["category"] = "not-idempotent"
    else:
        res["category"] = "formatted"
    return res


def repro(scan: Scan, name: str, count: int, seed: int, quoted: list[str]) -> None:
    """Reproduce a seeded sample of each kind of failure of a run under each
    settings, each in a package of the module alone, or in a copy of its
    whole package where what it imports from its package decides the
    outcome."""
    run = Run(scan, name)
    meta = run.meta()
    oracle = build_oracle(scan)
    binary = run.dir / meta["formatter"]
    rng = random.Random(seed)
    groups: list[tuple[str, Settings, list[dict]]] = []
    for settings in run.settings():
        path = run.dir / "judged.json"
        if settings is DEFAULT and path.exists():
            records = json.loads(path.read_text())
        else:
            records = [
                {"module": k, "category": m.category, "cause": m.cause}
                for k, m in modules_of(run, settings).items()
                if "/" in k
            ]
        for c in CATEGORIES[1:]:
            pool = [
                r
                for r in records
                if r["category"] == c and not r["cause"].startswith("the run over")
            ]
            groups.append((c, settings, rng.sample(pool, min(count, len(pool)))))
        for k in COMMENT_KINDS:
            pool = [r for r in records if (r.get("comments") or {}).get(k)]
            sample = rng.sample(pool, min(count, len(pool)))
            groups.append(("comments " + k, settings, sample))
        if quoted:
            chosen = [r for r in records if r["module"] in set(quoted)]
            groups.append(("quoted", settings, chosen))

    def matches(group: str, rec: dict, res: dict) -> bool:
        if group.startswith("comments "):
            kinds = comment_kinds((res.get("oracle") or {}).get("comments"))
            return bool(kinds and kinds[group.split()[1]])
        if group == "quoted":
            return res["category"] == rec["category"]
        return res["category"] == group

    results = []
    for group, settings, recs in groups:
        for i, rec in enumerate(recs):
            key = rec["module"]
            here = run.dir / "repro" / settings.name
            where = here / group.replace(" ", "-") / str(i)
            rel = one_module_package(scan, oracle, meta["ghc"], key, where, settings)
            res = reproduce(scan, meta, binary, oracle, where, rel)
            res["where"] = "a package of its own"
            if not matches(group, rec, res):
                package, f = key.split("/", 1)
                where = here / "packages" / package
                if not where.is_dir():
                    fresh_copy(scan, package, where, settings)
                    (where / "cabal.project").write_text(
                        "packages: .\nallow-newer: all\n"
                    )
                (where / "input").write_bytes(
                    (scan.sources / key).read_bytes() + b"\n\n"
                )
                res = reproduce(scan, meta, binary, oracle, where, f)
                res["where"] = "its own package"
            ok = matches(group, rec, res)
            results.append(
                {
                    "group": group,
                    "settings": settings.label,
                    "module": key,
                    "dir": str(where),
                    "recorded": rec["category"],
                    "cause": rec.get("cause"),
                    "reproduced": res["category"],
                    "ok": ok,
                    "where": res["where"],
                    "exit": res["exit"],
                    "said": res["said"],
                }
            )
            print(
                f"{group:20} {'ok ' if ok else 'NO '} {res['category']:15}"
                f" {key} ({res['where']}, {settings.label})",
                flush=True,
            )
    write_json(run.dir / "repro.json", results)
    for group, settings, recs in groups:
        if recs:
            ok = sum(
                r["ok"]
                for r in results
                if r["group"] == group and r["settings"] == settings.label
            )
            print(f"{group}, {settings.label}: reproduced {ok} of {len(recs)}")


##########################################################################
# The command line


def main() -> int:
    cache = Path(os.environ.get("XDG_CACHE_HOME") or Path.home() / ".cache")
    parser = argparse.ArgumentParser(
        description="Run formatters over the packages of the Hackage scan."
    )
    parser.add_argument(
        "--dir",
        type=Path,
        default=cache / "tilia" / "hackage-scan",
        help="where the scan keeps its packages, builds and runs",
    )
    parser.add_argument(
        "--jobs",
        type=int,
        default=max(1, (os.cpu_count() or 3) * 2 // 3),
        help="how many packages to work on at a time",
    )
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("fetch", help="fetch the packages")
    p = commands.add_parser("run", help="run a formatter over the packages")
    p.add_argument(
        "formatter",
        nargs="?",
        help="a revision of Tilia, a tilia binary, fourmolu-VERSION or "
        "ormolu-VERSION; Tilia in the working tree by default",
    )
    p.add_argument("--name", help="the run's name")
    p.add_argument("--only", nargs="+", metavar="PACKAGE")
    p = commands.add_parser("compare", help="compare a run with another")
    p.add_argument("run")
    p.add_argument("base", nargs="?", help="a run; the record by default")
    p.add_argument("--diff", action="store_true", help="print what changed")
    p.add_argument(
        "--page",
        type=Path,
        nargs="?",
        const=PAGE,
        help="write a page of what changed, by default to "
        "dist-newstyle/hackage-scan-comparison.html",
    )
    p = commands.add_parser("record", help="record a run of Tilia")
    p.add_argument("run")
    p = commands.add_parser("versus", help="judge two runs with the oracle")
    p.add_argument("run")
    p.add_argument("other")
    p = commands.add_parser("repro", help="reproduce failures of a run")
    p.add_argument("run")
    p.add_argument("modules", nargs="*", metavar="MODULE")
    p.add_argument("--count", type=int, default=10)
    p.add_argument("--seed", type=int, default=1)
    args = parser.parse_args()
    scan = Scan(args.dir.resolve(), args.jobs)
    if scan.root.is_relative_to(ROOT):
        fail("the scan's directory must be outside the repository")
    match args.command:
        case "fetch":
            fetch(scan)
        case "run":
            formatter = formatter_of(scan, args.formatter)
            name = args.name
            if not name and formatter.name == "tilia" and formatter.revision:
                name = "tilia-" + formatter.revision[:8]
                name += "-changed" if formatter.changed else ""
            name = name or f"{formatter.name}-{formatter.version}"
            run = execute(scan, formatter, name, args.only)
            for settings in run.settings():
                tallied = tally(record_of(run, settings).entries)
                counts = ", ".join(f"{tallied[c]} {c}" for c in CATEGORIES)
                print(f"{name}, {settings.label}: {counts}")
        case "compare":
            return compare(scan, args.run, args.base, args.diff, args.page)
        case "record":
            record(scan, args.run)
        case "versus":
            versus(scan, args.run, args.other)
        case "repro":
            repro(scan, args.run, args.count, args.seed, args.modules)
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except KeyboardInterrupt:
        sys.exit(130)
