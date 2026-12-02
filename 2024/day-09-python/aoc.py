import unittest


def parse(text):
    return gen_blocks(text.strip())


def part1(blocks):
    defrag(blocks)
    return checksum(blocks)


def part2(blocks):
    defrag_files(blocks)
    return checksum(blocks)


def gen_blocks(disk_map):
    blocks = []
    is_file = True
    id = 0
    for c in disk_map:
        for _ in range(int(c)):
            blocks.append(str(id) if is_file else ".")
        if is_file:
            id += 1
        is_file = not is_file
    return blocks


def defrag(blocks):
    target = blocks.index(".")
    source = len(blocks) - 1
    while target < source:
        blocks[target], blocks[source] = blocks[source], blocks[target]
        target += 1
        while blocks[target] != ".":
            target += 1
        source -= 1
        while blocks[source] == ".":
            source -= 1


def defrag_files(blocks):
    source_end = len(blocks) - 1
    id = int(blocks[source_end])

    while id > 0:
        source_start = source_end
        while source_start > 0:
            if blocks[source_start] != str(id):
                source_start = source_start + 1
                break
            source_start = source_start - 1
        source_len = source_end - source_start + 1

        target_start = find_free_range(blocks, source_len)
        if target_start >= 0 and target_start < source_start:
            target_end = target_start + source_len - 1
            for t in range(target_start, target_end + 1):
                blocks[t] = str(id)
            for s in range(source_start, source_end + 1):
                blocks[s] = "."

        id = id - 1

        source_end = source_start - 1
        while source_end >= 0 and blocks[source_end] != str(id):
            source_end = source_end - 1


def find_free_range(blocks, size):
    pattern = "." * size
    blocks_id_stripped = [b if b == "." else "X" for b in blocks]
    return "".join(blocks_id_stripped).find(pattern)


def checksum(blocks):
    result = 0
    for pos, id in enumerate(blocks):
        if id == ".":
            continue
        result += pos * int(id)
    return result


class Tests(unittest.TestCase):
    def test_gen_blocks(self):
        self.assertEqual(gen_blocks("12345"), list("0..111....22222"))
        self.assertEqual(
            gen_blocks("2333133121414131402"),
            list("00...111...2...333.44.5555.6666.777.888899"),
        )

    def test_defrag(self):
        blocks = list("0..111....22222")
        defrag(blocks)
        self.assertEqual(blocks, list("022111222......"))

        blocks = list("00...111...2...333.44.5555.6666.777.888899")
        defrag(blocks)
        self.assertEqual(blocks, list("0099811188827773336446555566.............."))

    def test_defrag_files(self):
        blocks = list("00...111...2...333.44.5555.6666.777.888899")
        defrag_files(blocks)
        self.assertEqual(blocks, list("00992111777.44.333....5555.6666.....8888.."))

    def test_checksum(self):
        self.assertEqual(
            checksum(list("0099811188827773336446555566..............")), 1928
        )

    def test_find_free_range(self):
        blocks = list("00...111...2...333.44.5555.6666.777.888899")
        self.assertEqual(find_free_range(blocks, 1), 2)
        self.assertEqual(find_free_range(blocks, 2), 2)
        self.assertEqual(find_free_range(blocks, 3), 2)
        self.assertEqual(find_free_range(blocks, 4), -1)


expected = {
    "sample": (1928, 2858),
    "input": (6448989155953, 6476642796832),
}
