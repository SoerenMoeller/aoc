from collections import defaultdict, deque


def parse(data: str):
    graph = defaultdict(set)
    for line in data.splitlines():
        front, backs = line.split("-")
        for b in backs.split(","):
            graph[front].add(b)
            graph[b].add(front)
    return graph


def part1(data: str):
    graph = parse(data)

    n = round(len(graph) ** 0.5)
    assert n * n == len(graph) and n % 2 == 1, "not my expected format"

    remaining = set(graph)
    deg = {v: len(graph[v]) for v in graph}
    layer = {v for v in graph if deg[v] < 4}  # outer ring

    while len(remaining) > 1:
        assert layer, "graph isn't a plain grid"
        remaining -= layer
        touched = set()
        for v in layer:
            for w in graph[v]:
                if w in remaining:
                    deg[w] -= 1
                    touched.add(w)
        layer = {w for w in touched if deg[w] < 4}  # next ring

    return remaining.pop()


# the 8 rotations/mirrors of a square grid
SYMMETRIES = [
    lambda x, y: (x, y),
    lambda x, y: (-y, x),
    lambda x, y: (-x, -y),
    lambda x, y: (y, -x),
    lambda x, y: (-x, y),
    lambda x, y: (y, x),
    lambda x, y: (x, -y),
    lambda x, y: (-y, -x),
]

ANCHORS = {"1": (47, 30), "2": (29, 59), "3": (56, 35)}


def part2(data: str, anchors=ANCHORS, target="2026"):
    graph = parse(data)
    n = round(len(graph) ** 0.5)
    assert n * n == len(graph), "not a square grid"

    corners = [v for v in graph if len(graph[v]) == 2]
    a = corners[0]
    dist_a = bfs(graph, a)
    b = [v for v in corners if dist_a[v] == n - 1][0]
    dist_b = bfs(graph, b)

    coords = {}
    for v in graph:
        sx = dist_a[v] - dist_b[v] + (n - 1)
        sy = dist_a[v] + dist_b[v] - (n - 1)
        assert sx % 2 == 0 and sy % 2 == 0, "not a full grid"
        coords[v] = (sx // 2, sy // 2)

    # try each orientation; light 1 fixes the shift, 2 and 3 verify it
    (ref, (rx, ry)), *checks = anchors.items()
    results = []
    for sym in SYMMETRIES:
        fx, fy = sym(*coords[ref])
        dx, dy = rx - fx, ry - fy

        def place(v):
            px, py = sym(*coords[v])
            return (px + dx, py + dy)

        if all(place(k) == t for k, t in checks):
            results.append(place(target))

    assert len(results) >= 1, "no orientation fits the anchors"
    assert len(set(results)) == 1, "anchors are ambiguous"
    x, y = results[0]
    return f"{x},{y}"


def bfs(graph, start):
    dist = {start: 0}
    queue = deque([start])
    while queue:
        u = queue.popleft()
        for w in graph[u]:
            if w not in dist:
                dist[w] = dist[u] + 1
                queue.append(w)
    return dist
