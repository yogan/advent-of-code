import unittest


def parse(text):
    robots = []
    for line in text.splitlines():
        p, v = line.strip().split()
        px, py = p[2:].split(",")
        vx, vy = v[2:].split(",")
        robots.append({"p": (int(px), int(py)), "v": (int(vx), int(vy))})
    return robots


def dimensions(sample):
    return (11, 7) if sample else (101, 103)


def simulate(robots, seconds, max_x, max_y):
    positions = []
    for robot in robots:
        px, py = robot["p"]
        vx, vy = robot["v"]
        xx, yy = px + vx * seconds, py + vy * seconds
        positions.append((xx % max_x, yy % max_y))
    return positions


def count_quadrants(positions, max_x, max_y):
    x_mid = max_x // 2
    y_mid = max_y // 2
    top_left = top_right = bottom_left = bottom_right = 0
    for x, y in positions:
        if x < x_mid and y < y_mid:
            top_left += 1
        elif x > x_mid and y < y_mid:
            top_right += 1
        elif x < x_mid and y > y_mid:
            bottom_left += 1
        elif x > x_mid and y > y_mid:
            bottom_right += 1
    return (top_left, top_right, bottom_left, bottom_right)


def print_grid(positions, max_x, max_y):
    for y in range(max_y):
        line = ""
        for x in range(max_x):
            if (x, y) in positions:
                line += "█"
            else:
                line += " "
        print(line)


def part1(robots, sample):
    max_x, max_y = dimensions(sample)
    positions = simulate(robots, 100, max_x, max_y)
    tl, tr, bl, br = count_quadrants(positions, max_x, max_y)
    return tl * tr * bl * br


def part2(robots, sample, visualize):
    max_x, max_y = dimensions(sample)
    max_unique_positions = 0
    easter_egg_second = None

    for second in range(1, max_x * max_y):
        positions = simulate(robots, second, max_x, max_y)
        unique_positions = set(positions)
        if len(unique_positions) > max_unique_positions:
            max_unique_positions = len(unique_positions)
            easter_egg_second = second
            if visualize:
                print_grid(positions, max_x, max_y)

    return easter_egg_second


class Tests(unittest.TestCase):
    def test_simulate(self):
        max_x, max_y = 11, 7
        self.assertEqual(
            simulate([{"p": (2, 4), "v": (2, -3)}], 1, max_x, max_y), [(4, 1)]
        )
        self.assertEqual(
            simulate([{"p": (2, 4), "v": (2, -3)}], 2, max_x, max_y), [(6, 5)]
        )
        self.assertEqual(
            simulate([{"p": (2, 4), "v": (2, -3)}], 3, max_x, max_y), [(8, 2)]
        )
        self.assertEqual(
            simulate([{"p": (2, 4), "v": (2, -3)}], 4, max_x, max_y), [(10, 6)]
        )
        self.assertEqual(
            simulate([{"p": (2, 4), "v": (2, -3)}], 5, max_x, max_y), [(1, 3)]
        )

    def test_count_quadrants(self):
        max_x, max_y = 11, 7
        positions = [
            (3, 5),
            (5, 4),
            (9, 0),
            (4, 5),
            (1, 6),
            (1, 3),
            (6, 0),
            (2, 3),
            (0, 2),
            (6, 0),
            (4, 5),
            (6, 6),
        ]
        self.assertEqual(count_quadrants(positions, max_x, max_y), (1, 3, 4, 1))


expected = {
    "sample": (12, ...),
    "input": (222208000, 7623),
}
