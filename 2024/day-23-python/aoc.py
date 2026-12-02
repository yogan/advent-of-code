from collections import defaultdict


def parse(text):
    G = defaultdict(set)
    for line in text.splitlines():
        a, b = line.strip().split("-")
        G[a].add(b)
        G[b].add(a)
    return G


def solve(G):
    three_cliques, max_cliques = [], []

    def bron_kerbosch(R, P, X):
        if len(R) == 3:
            three_cliques.append(R)

        if not P and not X:
            max_cliques.append(R)
            return

        for v in P.copy():
            N = G[v]
            bron_kerbosch(R | {v}, P & N, X & N)
            P.remove(v)
            X.add(v)

    bron_kerbosch(set(), set(G), set())

    p1 = sum(any(node.startswith("t") for node in c) for c in three_cliques)
    p2 = ",".join(sorted(max(max_cliques, key=len)))

    return p1, p2


expected = {
    "sample": (7, "co,de,ka,ta"),
    "input": (1227, "cl,df,ft,ir,iy,ny,qp,rb,sh,sl,sw,wm,wy"),
}
