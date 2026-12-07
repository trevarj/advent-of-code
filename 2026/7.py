from aoc import read_input
from collections import defaultdict


data = read_input(splitter=["\n", " ", ","])
locations = {name: rule for name, *rule in data}


def find(loc):
    match locations[loc]:
        case ["is", "between", A, "and", B]:
            (A_X, A_Y), (B_X, B_Y) = find(A), find(B)
            return ((A_X + B_X) // 2, (A_Y + B_Y) // 2)
        case ["is", "at", [X, Y]]:
            xy = (int(X), int(Y))
            locations[loc] = xy
            return xy
        case ["is", [X_OFF, Y_OFF], "from", A]:
            A_X, A_Y = find(A)
            return (
                A_X + int(X_OFF),
                A_Y + int(Y_OFF),
            )


print(find("SHOVEL"))
print(find("X"))
