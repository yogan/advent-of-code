import unittest
from itertools import product


def parse(text):
    return [parse_line(line) for line in text.splitlines()]


def parse_line(line):
    target, values = line.split(": ")
    return int(target), list(map(int, values.split(" ")))


def possible(target, values, concat=False):
    blanks = len(values) - 1

    for ops in op_combinations(blanks, concat=concat):
        result = values[0]

        for op, num in zip(ops, values[1:]):
            if op == "+":
                result += num
            elif op == "*":
                result *= num
            elif op == "|":
                result = int(str(result) + str(num))

        if result == target:
            return True

    return False


def op_combinations(blanks, concat=False):
    return product("+*|" if concat else "+*", repeat=blanks)


def part1(lines):
    return sum(target for target, values in lines if possible(target, values))


def part2(lines):
    return sum(
        target for target, values in lines if possible(target, values, concat=True)
    )


class Tests(unittest.TestCase):
    def test_parse_line(self):
        self.assertEqual(parse_line("21037: 9 7 18 13"), (21037, [9, 7, 18, 13]))

    def test_op_combinations(self):
        self.assertEqual(set(op_combinations(1)), {("+",), ("*",)})
        self.assertEqual(
            set(op_combinations(2)), {("+", "+"), ("+", "*"), ("*", "+"), ("*", "*")}
        )
        self.assertEqual(
            set(op_combinations(3)),
            {
                ("+", "+", "+"),
                ("+", "+", "*"),
                ("+", "*", "+"),
                ("+", "*", "*"),
                ("*", "+", "+"),
                ("*", "+", "*"),
                ("*", "*", "+"),
                ("*", "*", "*"),
            },
        )

    def test_op_combincations_concat(self):
        concat = True
        self.assertEqual(
            set(op_combinations(1, concat=concat)), {("+",), ("*",), ("|",)}
        )
        self.assertEqual(
            set(op_combinations(2, concat=concat)),
            {
                ("+", "+"),
                ("+", "*"),
                ("+", "|"),
                ("*", "+"),
                ("*", "*"),
                ("*", "|"),
                ("|", "+"),
                ("|", "*"),
                ("|", "|"),
            },
        )

    def test_possible(self):
        self.assertTrue(possible(190, [10, 19]))
        self.assertTrue(possible(3267, [81, 40, 27]))
        self.assertFalse(possible(83, [17, 5]))
        self.assertFalse(possible(156, [15, 6]))
        self.assertFalse(possible(7290, [6, 8, 6, 15]))
        self.assertFalse(possible(161011, [16, 10, 13]))
        self.assertFalse(possible(192, [17, 8, 14]))
        self.assertFalse(possible(21037, [9, 7, 18, 13]))
        self.assertTrue(possible(292, [11, 6, 16, 20]))

    def test_possible_with_concat(self):
        self.assertTrue(possible(190, [10, 19], concat=True))
        self.assertTrue(possible(3267, [81, 40, 27], concat=True))
        self.assertFalse(possible(83, [17, 5], concat=True))
        self.assertTrue(possible(156, [15, 6], concat=True))
        self.assertTrue(possible(7290, [6, 8, 6, 15], concat=True))
        self.assertFalse(possible(161011, [16, 10, 13], concat=True))
        self.assertTrue(possible(192, [17, 8, 14], concat=True))
        self.assertFalse(possible(21037, [9, 7, 18, 13], concat=True))
        self.assertTrue(possible(292, [11, 6, 16, 20], concat=True))


expected = {
    "sample": (3749, 11387),
    "input": (663613490587, 110365987435001),
}
