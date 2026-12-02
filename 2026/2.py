from aoc import read_input
from itertools import cycle
from collections import Counter

pattern = "roygbv"


def solve1():
    prog = read_input(mapper=list)[0]
    curr = prog.pop(0)
    dist = 0
    for x in cycle(pattern):
        if curr == x:
            if not prog:
                break
            curr = prog.pop(0)
        dist = dist + 1
    return dist


def solve2():
    prog = read_input(mapper=list)[0]
    counts = Counter(prog)
    total = 0
    pointer = 0
    while counts.total() > 0:
        for n in reversed(range(6)):
            index = (pointer + n + 1) % 6
            target = pattern[index]
            if counts[target] > 0:
                total = total + n + 1
                counts[target] = counts[target] - 1
                pointer = index
                break

    return total


print(solve1())
print(solve2())
