import unittest


def parse(text):
    dict = {}
    for num_str in text.split():
        num = int(num_str)
        if num in dict:
            dict[num] += 1
        else:
            dict[num] = 1
    return dict


def part1(stones):
    return blinkblink(stones, 25)


def part2(stones):
    return blinkblink(stones, 75)


def blinkblink(stones, times):
    for _ in range(times):
        stones = blink(stones)
    return sum(stones.values())


def blink(stones):
    new_stones = {}

    for stone, factor in stones.items():
        for new_stone in evolve(stone):
            if new_stone in new_stones:
                new_stones[new_stone] += factor
            else:
                new_stones[new_stone] = factor

    return new_stones


def evolve(stone):
    if stone == 0:
        return [1]

    stone_str = str(stone)
    if len(stone_str) % 2 == 0:
        mid = len(stone_str) // 2
        return [int(stone_str[:mid]), int(stone_str[mid:])]

    return [stone * 2024]


class Tests(unittest.TestCase):
    def test_blink(self):
        self.assertEqual(
            blink({0: 1, 1: 1, 10: 1, 99: 1, 999: 1}),
            {1: 2, 2024: 1, 0: 1, 9: 2, 2021976: 1},
        )


expected = {
    "sample": (55312, 65601038650482),
    "input": (233050, 276661131175807),
}
