from aoc import read_input, int_parser
from collections import Counter
from math import prod

counts = Counter(read_input(mapper=int)).most_common()


def solve(freq):
    return prod([x for x, _ in freq])


def solve1():
    return solve(counts[:3])


def solve2():
    return solve(counts[-3:])


print(solve1())
print(solve2())
