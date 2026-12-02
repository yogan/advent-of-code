import unittest


def parse(text):
    return [line.strip() for line in text.splitlines()]


def solve(letters):
    return count_xmas(letters), count_x_mas(letters)


def count_xmas(letters):
    n = 0

    for i in range(len(letters)):
        for j in range(len(letters[i])):
            if letters[i][j] != "X":
                continue

            # check north
            if (
                i >= 3
                and letters[i - 1][j] == "M"
                and letters[i - 2][j] == "A"
                and letters[i - 3][j] == "S"
            ):
                n += 1

            # check north-east
            if (
                i >= 3
                and j <= len(letters[i]) - 4
                and letters[i - 1][j + 1] == "M"
                and letters[i - 2][j + 2] == "A"
                and letters[i - 3][j + 3] == "S"
            ):
                n += 1

            # check east
            if (
                j <= len(letters[i]) - 4
                and letters[i][j + 1] == "M"
                and letters[i][j + 2] == "A"
                and letters[i][j + 3] == "S"
            ):
                n += 1

            # check south-east
            if (
                i <= len(letters) - 4
                and j <= len(letters[i]) - 4
                and letters[i + 1][j + 1] == "M"
                and letters[i + 2][j + 2] == "A"
                and letters[i + 3][j + 3] == "S"
            ):
                n += 1

            # check south
            if (
                i <= len(letters) - 4
                and letters[i + 1][j] == "M"
                and letters[i + 2][j] == "A"
                and letters[i + 3][j] == "S"
            ):
                n += 1

            # check south-west
            if (
                i <= len(letters) - 4
                and j >= 3
                and letters[i + 1][j - 1] == "M"
                and letters[i + 2][j - 2] == "A"
                and letters[i + 3][j - 3] == "S"
            ):
                n += 1

            # check west
            if (
                j >= 3
                and letters[i][j - 1] == "M"
                and letters[i][j - 2] == "A"
                and letters[i][j - 3] == "S"
            ):
                n += 1

            # check north-west
            if (
                i >= 3
                and j >= 3
                and letters[i - 1][j - 1] == "M"
                and letters[i - 2][j - 2] == "A"
                and letters[i - 3][j - 3] == "S"
            ):
                n += 1

    return n


def count_x_mas(letters):
    # // Checking corners clockwise like this:
    # // 0 . 1      M . M      M . S      S . M      S . S
    # // . A .  ->  . A .  or  . A .  or  . A .  or  . A .
    # // 3 . 2      S . S      M . S      S . M      M . M
    valid_corners = ["MMSS", "MSSM", "SMMS", "SSMM"]

    n = 0

    for i in range(1, len(letters) - 1):
        for j in range(1, len(letters[i]) - 1):
            if letters[i][j] != "A":
                continue

            corners = (
                letters[i - 1][j - 1]
                + letters[i - 1][j + 1]
                + letters[i + 1][j + 1]
                + letters[i + 1][j - 1]
            )

            if corners in valid_corners:
                n += 1
                continue

    return n


class Tests(unittest.TestCase):
    sample = [
        list("MMMSXXMASM"),
        list("MSAMXMSMSA"),
        list("AMXSXMAAMM"),
        list("MSAMASMSMX"),
        list("XMASAMXAMM"),
        list("XXAMMXXAMA"),
        list("SMSMSASXSS"),
        list("SAXAMASAAA"),
        list("MAMMMXMMMM"),
        list("MXMXAXMASX"),
    ]

    def test_count_xmas(self):
        self.assertEqual(count_xmas(self.sample), 18)

    def test_count_x_mas(self):
        self.assertEqual(count_x_mas(self.sample), 9)


expected = {
    "sample": (18, 9),
    "input": (2583, 1978),
}
