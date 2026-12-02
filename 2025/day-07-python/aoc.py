import unittest
from collections import Counter


def solve(rows):
    splits = 0
    beams = Counter({c: 1 for c in rows[0]})

    for splitters in rows[1:]:
        collisions = set()
        next_beams = Counter()

        for c, tl in beams.items():
            if c in splitters:
                collisions.add(c)
                next_beams[c - 1] += tl
                next_beams[c + 1] += tl
            else:
                next_beams[c] += tl

        splits += len(collisions)
        beams = next_beams

    return splits, sum(beams.values())


def parse(text):
    return columns(text.splitlines())


def columns(lines):
    return [
        [c for c, ch in enumerate(line.strip()) if ch != "."]
        for line in lines
        if line.replace(".", "")
    ]


class Tests(unittest.TestCase):
    def test_columns(self):
        self.assertEqual(
            columns(
                [
                    ".......S.......",
                    "...............",
                    ".......^.......",
                    "...............",
                    "......^.^......",
                ]
            ),
            [[7], [7], [6, 8]],
        )


expected = {
    "sample": (21, 40),
    "input": (1507, 1537373473728),
}
