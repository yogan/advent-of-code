import re
import unittest


def parse(text):
    return text.splitlines()


def part1(lines):
    return scan(lines)


def part2(lines):
    return scan(lines, part2=True)


def scan(lines, part2=False):
    all_lines_combined = "".join(lines).replace("\n", "")
    if part2:
        all_lines_combined = strip_dont_ranges(all_lines_combined)
    return eval_muls(all_lines_combined)


def strip_dont_ranges(line):
    stripped_line = ""

    while "don't()" in line:
        parts = line.split("don't()", maxsplit=1)
        stripped_line += parts[0]
        parts = parts[1].split("do()", maxsplit=1)
        if len(parts) > 1:
            line = parts[1]
        else:
            line = ""

    return stripped_line + line


def eval_muls(line):
    return sum(
        int(x) * int(y) for x, y in re.findall(r"mul\((\d{1,3}),(\d{1,3})\)", line)
    )


class Tests(unittest.TestCase):
    def test_strip_dont_ranges(self):
        self.assertEqual(
            strip_dont_ranges(
                "xmul(2,4)&mul[3,7]!^don't()_mul(5,5)+mul(32,64](mul(11,8)undo()?mul(8,5))"
            ),
            "xmul(2,4)&mul[3,7]!^?mul(8,5))",
        )

    def test_eval_muls(self):
        self.assertEqual(
            eval_muls(
                "xmul(2,4)%&mul[3,7]!@^do_not_mul(5,5)+mul(32,64]then(mul(11,8)mul(8,5))"
            ),
            2 * 4 + 5 * 5 + 11 * 8 + 8 * 5,
        )


expected = {
    "sample": (161 + 161, 161 + 48),
    "input": (187194524, 127092535),
}
