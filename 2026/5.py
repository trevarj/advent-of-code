from aoc import read_input
from itertools import product
from collections import deque


def eval(state, command):
    cmd = command.strip("[]")
    match list(cmd):
        case ["*", val] if state != "0" and state.isnumeric():
            state = str(int(state) * int(val))
        case ["/", val] if state != "0" and state.isnumeric():
            state = str(int(state) // int(val))
        case [a, "-", ">", b]:
            state = state.replace(a, b)
        case ["o", *_] if state.isnumeric():
            state = f"{int(state):o}"
        case ["b", *_]:
            state = state[:-1] if len(state) > 1 else "0"
        case [val]:
            state = val if state == "0" else state + val
    return state


def solve1():
    buttons = read_input(splitter=" ")
    nums = set()
    for r in range(4):
        for combo in product(buttons, repeat=r):
            state = "0"
            for cmd in combo:
                state = eval(state, cmd)
            nums.add(int(state))
    return sum(nums)


def solve2():
    buttons = read_input(splitter=" ")
    seen = {"0"}
    queue = deque(["0"])
    while queue:
        state = queue.popleft()
        for cmd in buttons:
            res = eval(state, cmd)
            if len(res) <= 4 and res not in seen:
                seen.add(res)
                queue.append(res)
    return sum({int(n) for n in seen})


print(solve1())
print(solve2())
