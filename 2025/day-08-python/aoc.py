import math
import sys


def solve(nodes, sample):
    n = len(nodes)
    edges = sorted(
        (dist(nodes[i], nodes[j]), i, j) for i in range(n) for j in range(i + 1, n)
    )

    p1, p2, components = None, None, []

    for connections, (_, i, j) in enumerate(edges):
        i_comp = next((comp for comp in components if i in comp), None)
        j_comp = next((comp for comp in components if j in comp), None)

        if not i_comp and not j_comp:
            components.append({i, j})
        elif i_comp and j_comp:
            if i_comp is j_comp:
                continue
            components.remove(i_comp)
            components.remove(j_comp)
            components.append(i_comp | j_comp)
        elif i_comp:
            i_comp.add(j)
        elif j_comp:
            j_comp.add(i)

        if connections == (9 if sample else 999):
            p1 = math.prod(map(len, sorted(components, key=len)[-3:]))
        elif len(components[0]) == n:
            (x1, _, _), (x2, _, _) = nodes[i], nodes[j]
            p2 = x1 * x2
            break

    return p1, p2


def dist(a, b):
    return sum((a - b) ** 2 for a, b in zip(a, b))


def parse(text):
    return [tuple(map(int, l.strip().split(","))) for l in text.splitlines()]


expected = {
    "sample": (40, 25272),
    "input": (62186, 8420405530),
}
