def part1(inventory):
    ranges, ids = inventory
    return sum(any(lo <= id <= hi for lo, hi in ranges) for id in ids)


def part2(inventory):
    ranges, _ = inventory
    merged = set()

    for lo, hi in ranges:
        overlaps = {
            (c_lo, c_hi)
            for c_lo, c_hi in merged
            if lo <= c_hi and c_lo <= hi or c_lo <= hi and lo <= c_hi
        }

        if overlaps:
            ids = overlaps | {(lo, hi)}
            lo, hi = min(l for l, _ in ids), max(r for _, r in ids)
            merged -= overlaps

        merged.add((lo, hi))

    return sum(hi - lo + 1 for lo, hi in merged)


def parse(text):
    ranges, ids = text.split("\n\n")
    ranges = [
        tuple(map(int, rg.strip().split("-"))) for rg in ranges.strip().split("\n")
    ]
    ids = list(map(int, ids.strip().split("\n")))

    return ranges, ids


expected = {
    "sample": (3, 14),
    "input": (509, 336790092076620),
}
