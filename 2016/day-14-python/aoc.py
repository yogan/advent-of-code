import hashlib
import unittest
from functools import lru_cache


def parse(text):
    return text.strip()


def part1(salt):
    return find_index_64(salt)


def part2(salt):
    return find_index_64(salt, extra_rounds=2016)


def find_index_64(salt, extra_rounds=0):
    index = 0
    keys = 0

    while True:
        t = triplet(hash(salt, index, extra_rounds))
        if t:
            for i in range(index + 1, index + 1001):
                if t * 5 in hash(salt, i, extra_rounds):
                    keys += 1
                    # print(f"Found key #{keys} at index {index}")
                    if keys == 64:
                        return index
        index += 1


# Stats (w/o extra rounds):
# - no caching:              hashcount: 2330805, runtime: 5.5 s
# - lru_cache(maxsize=999):  hashcount: 2330805, runtime: 6.7 s
# - lru_cache(maxsize=1000): hashcount:   23721, runtime: 0.5 s
# - lru_cache(maxsize=1001): hashcount:   23721, runtime: 0.5 s
@lru_cache(maxsize=1000)
def hash(salt, index, extra_rounds=0):
    h = hashlib.md5(f"{salt}{index}".encode()).hexdigest()
    for _ in range(extra_rounds):
        h = hashlib.md5(h.encode()).hexdigest()
    return h


def triplet(s):
    for i in range(len(s) - 2):
        if s[i] == s[i + 1] == s[i + 2]:
            return s[i]
    return None


class Tests(unittest.TestCase):
    def test_hash(self):
        self.assertIn("cc38887a5", hash("abc", 18))

    def test_extra_secure_hash(self):
        self.assertIn("a107ff", hash("abc", 0, extra_rounds=2016))

    def test_triplet(self):
        self.assertEqual(triplet("abc"), None)
        self.assertEqual(triplet("aaabc"), "a")
        self.assertEqual(triplet("baaac"), "a")
        self.assertEqual(triplet("bcaaa"), "a")
        self.assertEqual(triplet("aaaaaa"), "a")
        self.assertEqual(triplet("baaacaaa"), "a")
        self.assertEqual(triplet("bbbacaaa"), "b")
        self.assertEqual(triplet("xbbbaxxcccccaaa"), "b")


expected = {
    "sample": (22728, 22551),
    "input": (15035, 19968),
}
