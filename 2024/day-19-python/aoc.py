import unittest


def parse(text):
    patterns, designs = text.strip().split("\n\n")
    patterns = patterns.split(", ")
    designs = designs.split("\n")
    return patterns, designs


def part1(towels):
    patterns, designs = towels
    return sum(1 for design in designs if combinations(patterns, design))


def part2(towels):
    patterns, designs = towels
    return sum(combinations(patterns, design) for design in designs)


def combinations(patterns, design, cache={}):
    if design in cache:
        return cache[design]

    if not design:
        cache[design] = 1
        return 1

    rests = []

    for pattern in patterns:
        if design.startswith(pattern):
            rests.append(design[len(pattern) :])

    count = sum(combinations(patterns, rest) for rest in rests)
    cache[design] = count
    return count


class Tests(unittest.TestCase):
    def test_combinations(self):
        patterns = ["r", "wr", "b", "g", "bwu", "rb", "gb", "br"]
        self.assertEqual(combinations(patterns, "brwrr"), 2)
        self.assertEqual(combinations(patterns, "bggr"), 1)
        self.assertEqual(combinations(patterns, "gbbr"), 4)
        self.assertEqual(combinations(patterns, "rrbgbr"), 6)
        self.assertEqual(combinations(patterns, "ubwu"), 0)
        self.assertEqual(combinations(patterns, "bwurrg"), 1)
        self.assertEqual(combinations(patterns, "brgr"), 2)
        self.assertEqual(combinations(patterns, "bbrgwb"), 0)


expected = {
    "sample": (6, 16),
    "input": (276, 681226908011510),
}
