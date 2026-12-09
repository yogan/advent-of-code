import unittest


def part1(barcodes):
    return sum(len(min_sequence(bc)) for bc in barcodes)


def part2(barcode):
    return len(min_sequence("".join(barcode)))


def min_sequence(barcode):
    for i in range(1, len(barcode)):
        if patched := produces(barcode[:i], barcode):
            return patched

    # edge case: no repeating pattern at all -> full barcode
    return barcode


def produces(seq, barcode):
    for i in range(len(barcode)):
        j = i % len(seq)
        if barcode[i] == "?":
            continue
        if seq[j] == "?":
            seq = seq[:j] + barcode[i] + seq[j + 1 :]
            continue
        if seq[j] != barcode[i]:
            return None

    return seq


def parse(text):
    return text.splitlines()


class Tests(unittest.TestCase):
    def test_min_sequence(self):
        self.assertEqual(min_sequence("rgbrgbr"), "rgb")
        self.assertEqual(min_sequence("?rv"), "vr")
        self.assertEqual(min_sequence("o??v???y"), "o?yv?")
        self.assertEqual(min_sequence("??bg?v??"), "?vbg")
        self.assertEqual(min_sequence("??b?????"), "b")
        self.assertEqual(min_sequence("???"), "?")

        # edge case: no repeating pattern at all -> full barcode
        self.assertEqual(min_sequence("ry?o?vg"), "ry?o?vg")

        # part 2 sample
        self.assertEqual(
            min_sequence(
                "rro???g?g?????r???????g???yy?v?o???"
                "vb?g???y??v?or????r?o????????r??v?r"
            ),
            "rrovbrgog?yy?vro",
        )

    def test_produces(self):
        self.assertEqual(produces("rgb", "rgbrgbr"), "rgb")
        self.assertEqual(produces("rgb", "rgbr?br"), "rgb")
        self.assertEqual(produces("rg?", "rgbr?br"), "rgb")
        self.assertIsNone(produces("rg?", "rgbrrbr"))

        self.assertIsNone(produces("?", "?rv"))
        self.assertEqual(produces("vr", "?rv"), "vr")
        self.assertEqual(produces("?r", "?rv"), "vr")


expected = {"sample": (16, 29), "input": (7918, 1738)}
