"""Shared runner for Python AoC solutions, called by run.sh in a day dir.

    run.sh                  run input.txt
    run.sh -s|--sample      run every sample* entry of `expected` (default: sample.txt)
    run.sh -t|--test        run the unittest.TestCase classes of aoc.py
    run.sh -v|--visualize   pass visualize=True (combines with -s and FILENAME)
    run.sh FILENAME         run FILENAME (answers from `expected` by file stem)

What aoc.py (in the current dir) provides:

    parse(text)             optional; receives the file content, result is
                            passed to the parts (default: the text itself)
    part1(data), part2(data)
      or solve(data)        solve returns (p1, p2) for a shared computation
    expected                {"sample": (p1, p2), "input": (p1, p2), ...}
                            None: answer unknown yet, printed unchecked (🤔);
                            missing parts/files/expected are like None
                            ...: part not printed (part1/part2 not called)
                            a known answer without a part function fails

Any of these functions may take a `sample` parameter; it then receives
True/False, depending on whether the file name starts with "sample".
Likewise, a `visualize` parameter receives whether -v was given.
"""

import importlib
import inspect
import os
import sys
import unittest
from pathlib import Path

sys.path.insert(0, os.getcwd())
import aoc  # noqa: E402


def call(fn, arg, options):
    params = inspect.signature(fn).parameters
    return fn(arg, **{k: v for k, v in options.items() if k in params})


def answers(text, options):
    """One thunk per part; part1/part2 each get freshly parsed data."""

    def parse():
        if hasattr(aoc, "parse"):
            return call(aoc.parse, text, options)
        return text

    if hasattr(aoc, "solve"):
        if hasattr(aoc, "part1") or hasattr(aoc, "part2"):
            sys.exit(
                "aoc.py: define either solve or part1/part2, not both "
                "(solve is reserved for computing both parts at once)"
            )
        result = call(aoc.solve, parse(), options)
        results = result if isinstance(result, tuple) else (result,)
        return [lambda r=r: r for r in results]

    parts = (getattr(aoc, "part1", None), getattr(aoc, "part2", None))
    return [
        (lambda fn=fn: call(fn, parse(), options)) if fn else None
        for fn in parts
    ]


def check(part, label, actual, expected):
    suffix = "" if label == "input" else f" ({label})"
    if expected is None:
        print(f"🤔 Part {part}{suffix}: {actual}")
        return 0
    if actual == expected:
        print(f"✅ Part {part}{suffix}: {actual}")
        return 0
    print(f"❌ Part {part}{suffix}: {actual} ≠ {expected}")
    return 1


def run(path, visualize):
    # fresh module per file, so globals and caches don't leak between files
    importlib.reload(aoc)
    label = path.stem
    options = {"sample": label.startswith("sample"), "visualize": visualize}
    expected = getattr(aoc, "expected", {}).get(label, ())
    results = answers(path.read_text(), options)

    failures = 0
    for part in range(1, max(len(results), len(expected)) + 1):
        exp = expected[part - 1] if part <= len(expected) else None
        result = results[part - 1] if part <= len(results) else None
        if exp is ...:
            continue
        if result is None:
            if exp is not None:
                suffix = "" if label == "input" else f" ({label})"
                print(f"❌ Part {part}{suffix}: no result, expected {exp}")
                failures += 1
            continue
        failures += check(part, label, result(), exp)
    return failures


def run_tests():
    suite = unittest.defaultTestLoader.loadTestsFromModule(aoc)
    if suite.countTestCases() == 0:
        print("🤷 No unit tests")
        return 0
    return 0 if unittest.TextTestRunner().run(suite).wasSuccessful() else 1


def sample_files():
    names = [k for k in getattr(aoc, "expected", {}) if k.startswith("sample")]
    if names:
        return [Path(f"{name}.txt") for name in names]
    return [Path("sample.txt")] if Path("sample.txt").exists() else []


def check_expected_keys():
    files = {path.stem for path in Path().glob("*.txt")}  # exact, even on macOS
    for key in getattr(aoc, "expected", {}):
        if key != "input" and not key.startswith("sample") and key not in files:
            sys.exit(f"aoc.py: expected[{key!r}] has no {key}.txt")


def main():
    flags = {arg for arg in sys.argv[1:] if arg.startswith("-")}
    args = [arg for arg in sys.argv[1:] if not arg.startswith("-")]

    known = {"-t", "--test", "-s", "--sample", "-v", "--visualize"}
    if unknown := flags - known:
        usage = __doc__.split("\n\n")[1]
        sys.exit(f"unknown flag(s): {' '.join(sorted(unknown))}\n\n{usage}")

    if flags & {"-t", "--test"}:
        sys.exit(run_tests())

    check_expected_keys()

    if args:
        files = [Path(arg) for arg in args]
    elif flags & {"-s", "--sample"}:
        files = sample_files()
        if not files:
            print("🤷 No sample")
    else:
        files = [Path("input.txt")]

    visualize = bool(flags & {"-v", "--visualize"})
    sys.exit(sum(run(file, visualize) for file in files))


if __name__ == "__main__":
    main()
