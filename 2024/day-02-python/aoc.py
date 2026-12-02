import unittest


def parse(text):
    return [
        [int(num) for num in line.strip().split()]
        for line in text.splitlines()
    ]


def part1(reports):
    return sum(is_safe(report) for report in reports)


def part2(reports):
    return sum(is_safe_enough(report) for report in reports)


def is_safe(levels):
    diffs = [a - b for a, b in zip(levels, levels[1:])]
    return all([1 <= d <= 3 for d in diffs]) or all([-3 <= d <= -1 for d in diffs])


def is_safe_enough(levels):
    return any(is_safe(levels[:i] + levels[i + 1 :]) for i in range(len(levels)))


class Tests(unittest.TestCase):
    def test_is_safe(self):
        self.assertEqual(is_safe([7, 6, 4, 2, 1]), True)
        self.assertEqual(is_safe([1, 2, 7, 8, 9]), False)
        self.assertEqual(is_safe([9, 7, 6, 2, 1]), False)
        self.assertEqual(is_safe([1, 3, 2, 4, 5]), False)
        self.assertEqual(is_safe([8, 6, 4, 4, 1]), False)
        self.assertEqual(is_safe([1, 3, 6, 7, 9]), True)

    def test_is_safe_enough(self):
        self.assertEqual(is_safe_enough([7, 6, 4, 2, 1]), True)
        self.assertEqual(is_safe_enough([1, 2, 7, 8, 9]), False)
        self.assertEqual(is_safe_enough([9, 7, 6, 2, 1]), False)
        self.assertEqual(is_safe_enough([1, 3, 2, 4, 5]), True)
        self.assertEqual(is_safe_enough([8, 6, 4, 4, 1]), True)
        self.assertEqual(is_safe_enough([1, 3, 6, 7, 9]), True)


expected = {
    "sample": (2, 4),
    "input": (252, 324),
}
