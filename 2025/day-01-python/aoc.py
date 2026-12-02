def parse(text):
    return [
        int(line.replace("L", "-").replace("R", ""))
        for line in text.splitlines()
    ]


def part1(moves):
    return count_zeros(moves, part=1)


def part2(moves):
    return count_zeros(moves, part=2)


def count_zeros(moves, part):
    total, dial = 0, 50

    for move in moves:
        if part == 1:
            inc = int(dial == 0)
            turn = move
        else:
            if move > 0:
                div, turn = divmod(move, 100)
                inc = div + int(dial + turn >= 100)
            else:
                div, turn = divmod(move, -100)
                inc = div + int(dial != 0 and dial + turn <= 0)

        dial = (dial + turn) % 100
        total += inc

    return total


expected = {
    "sample": (3, 6),
    "input": (1064, 6122),
}
