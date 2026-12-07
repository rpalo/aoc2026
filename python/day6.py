"""
Day 6 part 2: transforming locations to match known points
"""

from dataclasses import dataclass


def parse(filename):
    graph = {}
    with open(filename) as f:
        for line in f:
            left, right = line.strip().split("-")
            for right_node in right.split(","):
                if left not in graph:
                    graph[left] = []
                if right_node not in graph:
                    graph[right_node] = []

                graph[left].append(right_node)
                graph[right_node].append(left)
    return graph


def find_corners(graph):
    return [k for k, v in graph.items() if len(v) == 2]


graph = parse("../data/day6.txt")
corners = find_corners(graph)


@dataclass
class Point:
    x: int
    y: int


def annotate_edge(graph, point, positions, dx, dy):
    neighbors = graph[point]
    this_pos = positions[point]
    for n in neighbors:
        if len(graph[n]) == 3 and n not in positions:
            positions[n] = Point(this_pos.x + dx, this_pos.y + dy)
            annotate_edge(graph, n, positions, dx, dy)


def annotate_row(graph, positions):
    frontier = list(positions.items())
    for point, loc in frontier:
        for neighbor in graph[point]:
            if neighbor not in positions:
                positions[neighbor] = Point(loc.x, loc.y + 1)


def annotate_graph(graph):
    positions = {}
    corners = find_corners(graph)
    current = corners[0]
    positions[current] = Point(0, 0)

    neighbors = graph[current]
    positions[neighbors[0]] = Point(1, 0)
    annotate_edge(graph, neighbors[0], positions, 1, 0)

    while len(positions) < len(graph):
        annotate_row(graph, positions)
    return positions


positions = annotate_graph(graph)


def det2(m):
    return m[0][0] * m[1][1] - m[1][0] * m[0][1]


def det3(m):
    return (
        det2([[m[0][1], m[0][2]], [m[1][1], m[1][2]]])
        - det2([[m[0][0], m[0][2]], [m[1][0], m[1][2]]])
        + det2([[m[0][0], m[0][1]], [m[1][0], m[1][1]]])
    )


def adj(m):
    a = [
        [
            det2([[m[1][1], m[1][2]], [m[2][1], m[2][2]]]),
            -det2([[m[1][0], m[1][2]], [m[2][0], m[2][2]]]),
            det2([[m[1][0], m[1][1]], [m[2][0], m[2][1]]]),
        ],
        [
            -det2([[m[0][1], m[0][2]], [m[2][1], m[2][2]]]),
            det2([[m[0][0], m[0][2]], [m[2][0], m[2][2]]]),
            -det2([[m[0][0], m[0][1]], [m[2][0], m[2][1]]]),
        ],
        [
            det2([[m[0][1], m[0][2]], [m[1][1], m[1][2]]]),
            -det2([[m[0][0], m[0][2]], [m[1][0], m[1][2]]]),
            det2([[m[0][0], m[0][1]], [m[1][0], m[1][1]]]),
        ],
    ]
    result = [
        [a[0][0], a[1][0], a[2][0]],
        [a[0][1], a[1][1], a[2][1]],
        [a[0][2], a[1][2], a[2][2]],
    ]
    return result


def inv(m):
    det = det3(m)
    a = adj(m)
    return [
        [a[0][0] / det, a[0][1] / det, a[0][2] / det],
        [a[1][0] / det, a[1][1] / det, a[1][2] / det],
        [a[2][0] / det, a[2][1] / det, a[2][2] / det],
    ]


def mat_mul_3x3(a, b):
    return [
        [
            a[0][0] * b[0][0] + a[0][1] * b[1][0] + a[0][2] * b[2][0],
            a[0][0] * b[0][1] + a[0][1] * b[1][1] + a[0][2] * b[2][1],
            a[0][0] * b[0][2] + a[0][1] * b[1][2] + a[0][2] * b[2][2],
        ],
        [
            a[1][0] * b[0][0] + a[1][1] * b[1][0] + a[1][2] * b[2][0],
            a[1][0] * b[0][1] + a[1][1] * b[1][1] + a[1][2] * b[2][1],
            a[1][0] * b[0][2] + a[1][1] * b[1][2] + a[1][2] * b[2][2],
        ],
        [
            a[2][0] * b[0][0] + a[2][1] * b[1][0] + a[2][2] * b[2][0],
            a[2][0] * b[0][1] + a[2][1] * b[1][1] + a[2][2] * b[2][1],
            a[2][0] * b[0][2] + a[2][1] * b[1][2] + a[2][2] * b[2][2],
        ],
    ]


def transform(m, point):
    return Point(
        m[0][0] * point.x + m[0][1] * point.y + m[0][2],
        m[1][0] * point.x + m[1][1] * point.y + m[1][2],
    )


pos1 = positions["1"]
pos2 = positions["2"]
pos3 = positions["3"]

global_points = [[pos1.x, pos2.x, pos3.x], [pos1.y, pos2.y, pos3.y], [1, 1, 1]]

oriented_points = [
    [47, 29, 56],
    [30, 59, 35],
    [1, 1, 1],
]

global_inv = inv(global_points)
transform_matrix = mat_mul_3x3(oriented_points, global_inv)


def round_mat(m):
    return [[round(i) for i in row] for row in m]


transform_matrix = round_mat(transform_matrix)
print(transform(transform_matrix, positions["2026"]))
