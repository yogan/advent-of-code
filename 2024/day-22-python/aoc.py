import unittest
from collections import defaultdict

ROUNDS = 2000


def part1(numbers):
    return sum(simulate(n, ROUNDS) for n in numbers)


def part2(numbers):
    prices = []
    diffs = []

    for n in numbers:
        p, d = prices_and_diffs(n, ROUNDS)
        prices.append(p)
        diffs.append(d)

    window = 4
    bananas = defaultdict(int)

    for ps, ds in zip(prices, diffs):
        seen = set()
        for i in range(len(ps) - window + 1):
            diff_seq = tuple(ds[i : i + window])
            if diff_seq in seen:
                continue
            seen.add(diff_seq)
            bananas[diff_seq] += ps[i + window - 1]

    best_seq = max(bananas, key=lambda k: bananas[k])
    return bananas[best_seq]


def simulate(n, rounds):
    for _ in range(rounds):
        n = evolve(n)
    return n


def evolve(n):
    n ^= n << 6
    n = n % 16777216
    n ^= n >> 5
    n = n % 16777216
    n ^= n << 11
    return n % 16777216


def prices_and_diffs(n, rounds):
    prev = n % 10
    prices = []
    diffs = []

    for _ in range(rounds):
        n = evolve(n)
        d = n % 10
        prices.append(d)
        diffs.append(d - prev)
        prev = d

    return prices, diffs


class Tests(unittest.TestCase):
    def test_simulate(self):
        self.assertEqual(simulate(123, 1), 15887950)
        self.assertEqual(simulate(123, 2), 16495136)
        self.assertEqual(simulate(123, 3), 527345)
        self.assertEqual(simulate(123, 4), 704524)
        self.assertEqual(simulate(123, 5), 1553684)
        self.assertEqual(simulate(123, 6), 12683156)
        self.assertEqual(simulate(123, 7), 11100544)
        self.assertEqual(simulate(123, 8), 12249484)
        self.assertEqual(simulate(123, 9), 7753432)
        self.assertEqual(simulate(123, 10), 5908254)

    def test_prices_and_diffs(self):
        p, d = prices_and_diffs(123, 9)
        self.assertEqual(p, [+0, +6, +5, +4, +4, +6, +4, +4, +2])
        self.assertEqual(d, [-3, +6, -1, -1, +0, +2, -2, +0, -2])


def parse(text):
    return [int(line.strip()) for line in text.splitlines()]


expected = {
    "sample": (37327623, ...),
    "sample2": (..., 23),
    "input": (17163502021, 1938),
}
