OFFSETS = [(-1, -1), (-1, 0), (-1, 1), (0, -1), (0, 1), (1, -1), (1, 0), (1, 1)]


def solve(grid):
    rows, cols = len(grid), len(grid[0])
    dirty = {(r, c) for r in range(rows) for c in range(cols) if grid[r][c] == "@"}
    p1, p2 = 0, 0

    while dirty:
        liftable = []

        for r, c in dirty:
            if grid[r][c] == "@":
                neighbors = 0
                for dr, dc in OFFSETS:
                    nr, nc = r + dr, c + dc
                    if 0 <= nr < rows and 0 <= nc < cols and grid[nr][nc] == "@":
                        neighbors += 1

                if neighbors < 4:
                    liftable.append((r, c))

        if not liftable:
            return p1, p2

        count = len(liftable)
        p1 = p1 or count
        p2 += count

        for r, c in liftable:
            grid[r][c] = "."

        dirty = {
            (r + dr, c + dc)
            for r, c in liftable
            for dr, dc in OFFSETS
            if 0 <= r + dr < rows and 0 <= c + dc < cols
        }


def parse(text):
    return [list(line.strip()) for line in text.splitlines()]


expected = {
    "sample": (13, 43),
    "input": (1551, 9784),
}
