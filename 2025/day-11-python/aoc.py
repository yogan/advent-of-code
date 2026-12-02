from collections import deque


def part1(graph):
    return count_paths(graph, "you", "out")


def part2(graph):
    svr_to_fft = count_paths(graph, "svr", "fft")
    fft_to_dac = count_paths(graph, "fft", "dac")
    dac_to_out = count_paths(graph, "dac", "out")

    return svr_to_fft * fft_to_dac * dac_to_out


def count_paths(graph, start, end, memo=None):
    if memo is None:
        memo = {}

    if start in memo:
        return memo[start]

    if start == end:
        return 1

    paths = 0
    if start in graph:
        for neighbor in graph[start]:
            paths += count_paths(graph, neighbor, end, memo)

    memo[start] = paths
    return paths


def parse(text):
    graph = dict()
    for line in text.splitlines():
        source, targets = line.strip().split(": ")
        graph[source] = targets.split()
    return graph


expected = {
    "sample1": (5, ...),
    "sample2": (..., 2),
    "input": (749, 420257875695750),
}
