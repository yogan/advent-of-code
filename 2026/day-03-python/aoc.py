import unittest


def parse(text):
    return {
        (r, c)
        for r, row in enumerate(text.splitlines())
        for c, char in enumerate(row)
        if char == "#"
    }


def part1(grid):
    total = 0
    for r, c in grid:
        for d in {cc - c for rr, cc in grid if rr == r and cc > c}:
            if {(r + d, c), (r, c + d), (r + d, c + d)} <= grid:
                total += 1
    return total


def part2(grid):
    total = 0

    for r, c in grid:
        for dr, dc in candidates(r, c, grid):
            A = (r, c)
            B = (r + dr, c + dc)
            C = (r - dc, c + dr)
            D = (r + dr - dc, c + dc + dr)
            if {A, B, C, D} <= grid:
                total += 1

    return total


# Find trees in quadrant right/below, return as set of distance vectors
def candidates(r, c, grid):
    return {
        (dr, dc)
        for rr, cc in grid
        for dr, dc in [(rr - r, cc - c)]
        if (r, c) != (rr, cc) and cc > c and rr >= r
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
