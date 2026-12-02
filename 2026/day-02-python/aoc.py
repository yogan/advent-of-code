import collections
import unittest
from collections import Counter


def part1(waypoints):
    total = 0
    cur = "r"
    for way in waypoints:
        total += distance(cur, way)
        cur = way
    return total


def part2(waypoints):
    total = 0
    cur = "r"
    points = Counter(waypoints)

    while points:
        move, dist = best_move(cur, points.keys())
        total += dist + (points[move] - 1) * 6
        del points[move]
        cur = move

    return total


def distance(a, b):
    field = "roygbv"
    dist = field.index(b) - field.index(a)
    if dist <= 0:
        dist += 6
    return dist


def best_move(cur, candidates):
    best = (None, -1)
    for c in candidates:
        d = distance(cur, c)
        if d > best[1]:
            best = (c, d)
    return best


def parse(text):
    return list(text.strip())


class Tests(unittest.TestCase):
    def test_part1(self):
        self.assertEqual(part1("obbvb"), 16)
        self.assertEqual(part1("roygbv"), 11)
        self.assertEqual(part1("vbgyor"), 30)
        self.assertEqual(part1("vvvvvv"), 35)

    def test_part2(self):
        self.assertEqual(part2("rybryb"), 32)
        self.assertEqual(part2("vrvbvg"), 33)
        self.assertEqual(part2("groovyyoyo"), 55)
        self.assertEqual(part2("roygbvroygbvroygbv"), 103)


expected = {"input": (3582, 5695)}
