import unittest


def parse(text):
    return [[int(num) for num in line.split("x")] for line in text.splitlines()]


def part1(boxes):
    return sum(volume(box) for box in boxes)


def part2(boxes):
    return sum(surface(box) for box in boxes)


# Alternative to part1/part2 (keep only one), when both parts share the work.
# The name solve is reserved for this, so don't use it for a helper function.
#
# def solve(boxes):
#     volumes, surfaces = zip(*((volume(box), surface(box)) for box in boxes))
#     return sum(volumes), sum(surfaces)
#
# parse, part1, part2 and solve can take a `sample` parameter (True/False),
# e.g. `def part1(boxes, sample):` for a grid size that differs for the sample.


def volume(box):
    l, w, h = box
    return l * w * h


def surface(box):
    l, w, h = box
    return 2 * (l * w + w * h + h * l)


class Tests(unittest.TestCase):
    def test_volume(self):
        self.assertEqual(volume([2, 3, 4]), 24)


# None or left out: answer not known yet, result is printed unchecked
# ...: part is not printed for this file (part1/part2 are not even called)
expected = {
    "sample": (9876, 21756),
    "input": (None, None),
}
