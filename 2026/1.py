from aoc import read_input, int_parser
from collections import Counter
from functools import reduce

counts = Counter(read_input(mapper=int))


def solve(freq):
    return reduce(lambda x, y: x * y, [x[0] for x in freq])


def solve1():
    return solve(counts.most_common(3))


def solve2():
    return solve(counts.most_common()[-3:])


print(solve1())
print(solve2())
