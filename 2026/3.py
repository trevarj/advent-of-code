from aoc import read_input
from collections import defaultdict


def nodes(grid):
    d = defaultdict(lambda: None)
    for i, row in enumerate(grid):
        for j, ch in enumerate(row):
            if ch == "#":
                d[(i, j)] = ch
    return d


def solve(part2):
    data = read_input(mapper=list)
    size = len(data)
    up_size = size if part2 else 1
    trees = nodes(data)
    count = 0
    for x, y in list(trees.keys()):
        for over in range(1, size):
            for up in range(0, up_size):
                corner_1 = (x + over, y + up)
                corner_2 = (x - up, y + over)
                corner_3 = (x + over - up, y + up + over)
                if all(trees[t] for t in [corner_1, corner_2, corner_3]):
                    count += 1
    return count


print(solve(None))
print(solve(True))
