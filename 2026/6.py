from aoc import read_input
from collections import defaultdict, deque

sample = """
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
"""

data = read_input(splitter=["\n", "-"])
grid = defaultdict(list)
for k, neighbors in data:
    for v in neighbors.split(","):
        grid[k] += [v]
        grid[v] += [k]


def distances_from(start):
    dists = {start: 0}
    queue = deque([start])
    while queue:
        light = queue.popleft()
        for neighbor in grid[light]:
            if neighbor not in dists:
                dists[neighbor] = dists[light] + 1
                queue.append(neighbor)
    return dists


corner_dists = [
    distances_from(light) for light, neighbors in grid.items() if len(neighbors) == 2
]


def solve1():
    for light in grid:
        if len({dists[light] for dists in corner_dists}) == 1:
            return light


def solve2():
    x1, y1 = 47, 30
    x2, y2 = 29, 59
    dx, dy = x2 - x1, y2 - y1

    by_delta = {dists["2"] - dists["1"]: dists for dists in corner_dists}
    top_left = by_delta[dy + dx]
    top_right = by_delta[dy - dx]

    left_delta = top_left["2026"] - top_left["1"]
    right_delta = top_right["2026"] - top_right["1"]
    x = x1 + (left_delta - right_delta) // 2
    y = y1 + (left_delta + right_delta) // 2
    return f"{x},{y}"


print(solve1())
print(solve2())
