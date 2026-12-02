import unittest


def parse(text):
    rules, updates = text.strip().split("\n\n")
    return (
        [line.split("|") for line in rules.split("\n")],
        [line.split(",") for line in updates.split("\n")],
    )


def is_ok(update, rules):
    for left, right in rules:
        if left not in update or right not in update:
            continue
        if update.index(left) > update.index(right):
            return False

    return True


def fix(update, rules):
    pages = [update[0]]

    for page in update[1:]:
        for i in range(len(pages) + 1):
            candidate = pages[:i] + [page] + pages[i:]
            if is_ok(candidate, rules):
                pages = candidate
                break

    return pages


def sum_updates(updates):
    res = 0
    for update in updates:
        middle = int(update[len(update) // 2])
        res += middle
    return res


def part1(manual):
    rules, updates = manual
    return sum_updates([update for update in updates if is_ok(update, rules)])


def part2(manual):
    rules, updates = manual
    incorrect = [update for update in updates if not is_ok(update, rules)]
    fixed = [fix(update, rules) for update in incorrect]

    return sum_updates(fixed)


class Tests(unittest.TestCase):
    rules, updates = parse(open("sample.txt").read())

    def test_is_ok(self):
        self.assertEqual(is_ok(self.updates[0], self.rules), True)
        self.assertEqual(is_ok(self.updates[1], self.rules), True)
        self.assertEqual(is_ok(self.updates[2], self.rules), True)
        self.assertEqual(is_ok(self.updates[3], self.rules), False)
        self.assertEqual(is_ok(self.updates[4], self.rules), False)
        self.assertEqual(is_ok(self.updates[5], self.rules), False)

    def test_fix(self):
        self.assertEqual(
            fix(["75", "97", "47", "61", "53"], self.rules),
            ["97", "75", "47", "61", "53"],
        )


expected = {
    "sample": (143, 123),
    "input": (7074, 4828),
}
