def parse(text):
    return [
        tuple(int(num) for num in line.strip().split(","))
        for line in text.splitlines()
    ]


def part1(memory, sample):
    take, size = dimensions(sample)
    return shortest_path(memory, take, size)


def part2(memory, sample):
    take, size = dimensions(sample)
    return find_first_blocking_byte(memory, take, size)


def dimensions(sample):
    return (12, 6) if sample else (1024, 70)


def shortest_path(memory, bytes, size):
    corrupted = memory[:bytes]
    queue = [((0, 0), 0)]
    seen = set()

    while queue:
        pos, steps = queue.pop(0)
        if pos == (size, size):
            return steps
        if pos in seen:
            continue
        seen.add(pos)
        x, y = pos
        for dx, dy in [(0, 1), (1, 0), (0, -1), (-1, 0)]:
            xx = x + dx
            yy = y + dy
            if xx < 0 or yy < 0 or xx > size or yy > size or (xx, yy) in corrupted:
                continue
            queue.append(((xx, yy), steps + 1))


def find_first_blocking_byte(memory, start, size):
    # Binary search in range [start, len(memory)], run time ~ 150 ms.
    # Going linearly through the range takes a whopping 50 seconds.
    left, right = start, len(memory)
    while left < right:
        mid = (left + right) // 2
        if shortest_path(memory, mid, size):
            left = mid + 1
        else:
            right = mid
    return f"{memory[left-1][0]},{memory[left-1][1]}"


expected = {
    "sample": (22, "6,1"),
    "input": (312, "28,26"),
}
