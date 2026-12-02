from collections import Counter
from math import prod


def solve(text):
    ranks = [n for n, _ in Counter(map(int, text.split())).most_common()]
    return prod(ranks[:3]), prod(ranks[-3:])


expected = {
    "sample": (186276, 193050),
    "input": (129518750, 284756420),
}
