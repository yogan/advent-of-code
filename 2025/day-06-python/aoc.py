def part1(lines):
    *rows, ops = (line.strip().split() for line in lines)
    return sum(calc(op, nums) for op, nums in zip(ops, rotate(rows)))


def part2(lines):
    total, op, nums = 0, None, []

    for new_op, *digits in rotate(lines):
        if "".join(digits).strip() == "":
            total += calc(op, nums)
            nums = []
        else:
            op = new_op if new_op != " " else op
            nums.append("".join(reversed(digits)))

    return total


def calc(op, nums):
    return eval(op.join(nums))


def rotate(grid):
    return zip(*grid[::-1])


def parse(text):
    return text.splitlines(keepends=True)


expected = {
    "sample": (4277556, 3263827),
    "input": (8108520669952, 11708563470209),
}
