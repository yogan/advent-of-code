import unittest


def part1(schematics):
    locks, keys, height = schematics
    result = 0
    for lock in locks:
        for key in keys:
            result += all(l + k <= height for l, k in zip(lock, key))
    return result


def parse(text):
    blocks = text.split("\n\n")
    height = blocks[0].count("\n") - 1
    empty, full = "." * height, "#" * height
    locks, keys = [], []

    for block in blocks:
        lines = block.strip().split("\n")
        if lines[0] == full and lines[-1] == empty:
            locks.append(heights(lines[1:]))
        elif lines[0] == empty and lines[-1] == full:
            keys.append(heights(lines[:-1]))
        else:
            raise ValueError("Invalid block", block)

    return locks, keys, height


def heights(lines):
    rotated = ["".join(row) for row in zip(*lines)]
    return [row.count("#") for row in rotated]


class Tests(unittest.TestCase):
    def test_parse(self):
        locks, keys, _ = parse(open("sample.txt").read())
        self.assertEqual(
            locks,
            [
                [0, 5, 3, 4, 3],
                [1, 2, 0, 5, 3],
            ],
        )
        self.assertEqual(
            keys,
            [
                [5, 0, 2, 1, 3],
                [4, 3, 4, 0, 2],
                [3, 0, 2, 0, 1],
            ],
        )


expected = {
    "sample": (3,),
    "input": (3287,),
}
