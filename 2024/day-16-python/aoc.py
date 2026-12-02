from queue import PriorityQueue


def parse(text):
    maze = [line.strip() for line in text.splitlines()]
    rows, cols = len(maze), len(maze[0])
    start, end = None, None
    nodes = set()
    for r in range(1, rows):
        for c in range(1, cols):
            if maze[r][c] == "S":
                start = (r, c)
            elif maze[r][c] == "E":
                end = (r, c)
            if maze[r][c] != "#":
                nodes.add((r, c))
    return nodes, start, end


def solve(maze):
    return shortest_path(*maze)


def shortest_path(nodes, start, end):
    rotations = {
        "E": ["N", "S"],
        "S": ["E", "W"],
        "W": ["N", "S"],
        "N": ["E", "W"],
    }

    moves = {
        "E": (0, 1),
        "S": (1, 0),
        "W": (0, -1),
        "N": (-1, 0),
    }

    dist = None
    prev = {}

    distances = {}
    for node in nodes:
        for dir in "ESWN":
            distances[(node, dir)] = float("inf")
    distances[(start, "E")] = 0

    queue = PriorityQueue()
    queue.put((0, start, "E"))

    while not queue.empty():
        dist, cur, dir = queue.get()

        if cur == end:
            break

        dr, dc = moves[dir]
        next = (cur[0] + dr, cur[1] + dc)
        if next in nodes:
            new_dist = dist + 1
            key = (next, dir)
            if new_dist <= distances[key]:
                distances[key] = new_dist
                if key in prev:
                    prev[key].add((cur, dir))
                else:
                    prev[key] = {(cur, dir)}
                queue.put((new_dist, next, dir))

        for new_dir in rotations[dir]:
            new_dist = dist + 1000
            key = (cur, new_dir)
            if new_dist <= distances[key]:
                distances[key] = new_dist
                if key in prev:
                    prev[key].add((cur, dir))
                else:
                    prev[key] = {(cur, dir)}
                queue.put((new_dist, cur, new_dir))

    nodes_on_path = set()
    Q = [(end, "E"), (end, "S"), (end, "W"), (end, "N")]
    while Q:
        cur, dir = Q.pop(0)
        nodes_on_path.add(cur)
        if cur == start:
            break
        if (cur, dir) not in prev:
            continue
        for prev_node, prev_dir in prev[(cur, dir)]:
            Q.append((prev_node, prev_dir))

    return dist, len(nodes_on_path)


expected = {
    "sample": (7036, 45),
    "input": (72400, 435),
}
