import sys
from collections import Counter
from math import prod


def solve(part):
    ranks = Counter(map(int, open(filename).read().split())).most_common()
    return prod(n for n, _ in (ranks[:3] if part == 1 else ranks[-3:]))


def main():
    failures = 0
    failures += check(1, solve(1), 186276 if is_sample else 129518750)
    failures += check(2, solve(2), 193050 if is_sample else 284756420)

    exit(failures)


def check(part, actual, expected=None):
    failure = 0

    if expected is None:
        symbol = "🤔"
        result = f"{actual}"
    elif actual == expected:
        symbol = "✅"
        result = f"{actual}"
    else:
        symbol = "❌"
        result = f"{actual} ≠ {expected}"
        failure = 1

    print(f"{symbol} Part {part}{' (sample)' if is_sample else ''}: {result}")
    return failure


if __name__ == "__main__":
    flags = set(arg for arg in sys.argv[1:] if arg.startswith("-"))
    args = [arg for arg in sys.argv[1:] if not arg.startswith("-")]

    is_sample = "-s" in flags or "--sample" in flags

    filename = "sample.txt" if is_sample else "input.txt"
    filename = args[0] if args else filename

    main()
