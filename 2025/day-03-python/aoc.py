import unittest


def part1(banks):
    return joltage(banks, 2)


def part2(banks):
    return joltage(banks, 12)


def joltage(banks, digits):
    return sum(int(largest(batteries, digits)) for batteries in banks)


def largest(batteries, digits):
    if digits == 1:
        return max(batteries)

    offset = 1 - digits
    digit = max(batteries[:offset])
    i = batteries.index(digit)

    return digit + largest(batteries[i + 1 :], digits - 1)


def parse(text):
    return [line.strip() for line in text.splitlines()]


class Tests(unittest.TestCase):
    def test_largest(self):
        self.assertEqual(largest("987654321111111", 2), "98")
        self.assertEqual(largest("811111111111119", 2), "89")
        self.assertEqual(largest("234234234234278", 2), "78")
        self.assertEqual(largest("818181911112111", 2), "92")

        self.assertEqual(largest("987654321111111", 12), "987654321111")
        self.assertEqual(largest("811111111111119", 12), "811111111119")
        self.assertEqual(largest("234234234234278", 12), "434234234278")
        self.assertEqual(largest("818181911112111", 12), "888911112111")


expected = {
    "sample": (357, 3121910778619),
    "input": (16973, 168027167146027),
}
