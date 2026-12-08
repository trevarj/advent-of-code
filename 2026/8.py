from aoc import read_input
from bisect import bisect_right


def solve1():
    seed, start, length = [v[1] for v in read_input(splitter=["\n", ": "])]
    start, length = int(start) - 1, int(length)
    i, j = 0, 1
    password = seed
    while len(password) <= start + length:
        # print(password, password[i : i + j], i, j)
        password += password[i : i + j][::-1]
        i += 1
        j += 1
    return password[start : start + length]


def solve2():
    seed, start, length = [v[1] for v in read_input(splitter=["\n", ": "])]
    start, length = int(start) - 1 + 100_000_000_000_000, int(length)

    def length_after(j):
        # Start with the seed, then add 1 + 2 + ... + j letters.
        return len(seed) + j * (j + 1) // 2

    def letter_at(k):
        while k >= len(seed):
            # Find the first step whose length exceeds k. That step wrote index k.
            j = bisect_right(range(k + 2), k, key=length_after)
            i = j - 1
            chunk_start = length_after(j - 1)

            # Count from the left of the appended chunk, but from the right
            # of the source slice password[i : i + j] because it was reversed.
            offset = k - chunk_start
            k = i + j - 1 - offset

        # Once k reaches the seed, we can read the original letter.
        return seed[k]

    return "".join(letter_at(k) for k in range(start, start + length))


print(solve1())
print(solve2())
