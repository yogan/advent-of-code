import unittest


def part1(ranges):
    return sum_invalid_ids(ranges, repeated_once)


def part2(ranges):
    return sum_invalid_ids(ranges, repeated_seqs)


def sum_invalid_ids(ranges, is_invalid):
    total = 0

    for lo, hi in ranges:
        for id in range(lo, hi + 1):
            if is_invalid(str(id)):
                total += id

    return total


def repeated_once(id):
    m = len(id) // 2
    return id[m:] == id[:m]


def repeated_seqs(id):
    l = len(id)

    for i in range(1, l // 2 + 1):
        seq = id[:i]
        if id == seq * (l // len(seq)):
            return True

    return False


def parse(text):
    return [
        tuple(map(int, id_range.split("-")))
        for line in text.splitlines()
        for id_range in line.strip().split(",")
    ]


class Tests(unittest.TestCase):
    def test_repeated_once(self):
        self.assertTrue(repeated_once("11"))
        self.assertTrue(repeated_once("1010"))
        self.assertTrue(repeated_once("1188511885"))

        self.assertFalse(repeated_once("10"))
        self.assertFalse(repeated_once("101"))
        self.assertFalse(repeated_once("1188511858"))

    def test_repeated_seqs(self):
        self.assertTrue(repeated_seqs("11"))
        self.assertTrue(repeated_seqs("999"))
        self.assertTrue(repeated_seqs("1010"))
        self.assertTrue(repeated_seqs("1188511885"))

        self.assertFalse(repeated_seqs("12"))
        self.assertFalse(repeated_seqs("998"))
        self.assertFalse(repeated_seqs("10101"))
        self.assertFalse(repeated_seqs("118851188"))


expected = {
    "sample": (1227775554, 4174379265),
    "input": (41294979841, 66500947346),
}
