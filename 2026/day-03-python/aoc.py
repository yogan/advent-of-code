import unittest


def part1(grid):
    return sum(dr == 0 for dr, _ in squares(grid))


def part2(grid):
    return sum(1 for _ in squares(grid))


def squares(grid):
    for r, c in grid:
        for rr, cc in grid:
            # (r, c) and (rr, cc) are one side of a possible square
            dr, dc = rr - r, cc - c
            # Of a square's 4 sides (taken in rotation order), exactly one
            # points into this quadrant, so each square is yielded once.
            if (
                dr >= 0
                and dc > 0
                # extension of (r, c) with a 90 deg turned side
                and (r - dc, c + dr) in grid
                # extension of (rr, cc) with a 90 deg turned side
                and (rr - dc, cc + dr) in grid
            ):
                yield dr, dc


def parse(text):
    return {
        (r, c)
        for r, row in enumerate(text.splitlines())
        for c, char in enumerate(row)
        if char == "#"
    }


class Tests(unittest.TestCase):
    def test_part1(self):
        samples = [
            # one square each
            (
                ("#...#\n" ".....\n" ".....\n" ".....\n" "#...#\n"),
                1,
            ),
            (
                (".#..#\n" ".....\n" ".....\n" ".#..#\n" ".....\n"),
                1,
            ),
            (
                (".....\n" ".....\n" ".##..\n" ".##..\n" ".....\n"),
                1,
            ),
            (
                ("#.###\n" ".##.#\n" "##.##\n" ".#.#.\n" ".##.#\n"),
                1,
            ),
            # two squares each
            (
                ("#..#\n" ".##.\n" ".##.\n" "#..#\n"),
                2,
            ),
            (
                ("#...#\n" ".....\n" "..#.#\n" ".....\n" "#.#.#\n"),
                2,
            ),
            (
                (
                    "#...#..\n"
                    ".......\n"
                    "..#...#\n"
                    ".......\n"
                    "#...#..\n"
                    ".......\n"
                    "..#...#\n"
                ),
                2,
            ),
            (
                (".##..\n" ".##.#\n" ".....\n" "#.##.\n" "..##.\n"),
                2,
            ),
            # four small and one large
            (
                ("#.#.#\n" ".....\n" "#.#.#\n" ".....\n" "#.#.#\n"),
                5,
            ),
            (
                ("#####\n" "#####\n" "#####\n" "#####\n" "#####\n"),
                30,
            ),
        ]
        for i, (grid, expected) in enumerate(samples):
            with self.subTest(sample=i):
                self.assertEqual(part1(parse(grid)), expected, "\n" + grid)

    def test_part2(self):
        samples = [
            # one square each
            (
                ("#...#\n" ".....\n" ".....\n" ".....\n" "#...#\n"),
                1,
            ),
            (
                (".#...\n" "....#\n" ".....\n" "#....\n" "...#.\n"),
                1,
            ),
            (
                ("..#..\n" ".....\n" "#...#\n" ".....\n" "..#..\n"),
                1,
            ),
            (
                (
                    "....#..\n"
                    ".......\n"
                    "#......\n"
                    ".......\n"
                    "......#\n"
                    ".......\n"
                    "..#....\n"
                ),
                1,
            ),
            # four small, one medium, one large each
            (
                (
                    "#..#..#\n"
                    ".......\n"
                    ".......\n"
                    "#..#..#\n"
                    ".......\n"
                    ".......\n"
                    "#..#..#\n"
                ),
                6,
            ),
            (
                (
                    "..#....\n"
                    "....#..\n"
                    ".#....#\n"
                    "...#...\n"
                    "#....#.\n"
                    "..#....\n"
                    "....#..\n"
                ),
                6,
            ),
            (
                ("#.###\n" ".##.#\n" "##.##\n" ".#.#.\n" ".##.#\n"),
                5,
            ),
            (
                (
                    "#######\n"
                    "#######\n"
                    "#######\n"
                    "#######\n"
                    "#######\n"
                    "#######\n"
                    "#######\n"
                ),
                196,
            ),
        ]
        for i, (grid, expected) in enumerate(samples):
            with self.subTest(sample=i):
                self.assertEqual(part2(parse(grid)), expected, "\n" + grid)


expected = {"input": (325, 1252)}
