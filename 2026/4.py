from aoc import read_input


def solve(part2):
    data = read_input()
    total = 0
    data = ["".join(data)] if part2 else data
    for barcode in data:
        for n in range(1, len(barcode) + 1):
            if all((len(set(barcode[offset::n]) - {"?"}) <= 1 for offset in range(n))):
                total = total + n
                break
    return total


print(solve(False))
print(solve(True))
