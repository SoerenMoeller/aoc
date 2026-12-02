from aoc import lines, ints
from functools import cmp_to_key

pattern = "roygbv"
pattern2 = pattern + pattern

distance_map = {
    pattern[idx]: {to: pattern2.index(to, idx + 1) - idx for to in pattern}
    for idx in range(len(pattern))
}


def part1(data: str):
    count = 0
    old_letter = "r"

    for letter in data:
        count += distance_map[old_letter][letter]
        old_letter = letter

    return count


def part2(data: str):
    counts = dict()

    for letter in data:
        if letter not in counts:
            counts[letter] = 0
        counts[letter] += 1

    order = ["r", "v", "b", "g", "y", "o"]
    total = 6  # first red

    for l in order:
        total += (counts[l] - 1) * 6 if l in counts else 0

    for idx in range(len(order) - 1):
        e1 = order[idx]
        if e1 not in counts:
            continue

        # find next
        idx2 = -1
        for i in range(idx + 1, len(order)):
            if order[i] in counts:
                idx2 = i
                break

        if idx2 == -1:
            continue

        e2 = order[idx2]

        # add distance
        total += distance_map[e1][e2]

    return total
