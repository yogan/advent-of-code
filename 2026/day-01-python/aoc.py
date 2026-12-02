import sys
from collections import Counter


def part1(ns):
    return mult(list(map(first, ns[:3])))

def part2(ns):
    return mult(list(map(first, ns[-3:])))

def first(tpl):
    return tpl[0]

def mult(lst):
    return lst[0] * lst[1] * lst[2]

def parse():
    nums = [int(line) for line in open(filename).readlines()]
    return Counter(nums).most_common()


def main():
    failures = 0
    failures += check(1, part1(parse()), 186276 if is_sample else 129518750)
    failures += check(2, part2(parse()), 193050 if is_sample else 284756420)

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
