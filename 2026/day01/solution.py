from aoc import lines, ints
from typing import Callable
import math


def solve(data: str, comparator: Callable[[int, int], bool], default):
    counts = dict()
    for line in data.split("\n"):
        num = int(line)

        if num not in counts:
            counts[num] = 0
        counts[num] += 1

    maxes = [default] * 3
    counts[default] = default
    for num in counts:
        for i in range(len(maxes)):
            val = maxes[i]
            if comparator(counts[num], counts[val]):
                maxes = maxes[:i] + [num] + maxes[i:2]
                break

    return maxes[0] * maxes[1] * maxes[2]


def part1(data: str):
    return solve(data, lambda a, b: a > b, -1)


def part2(data: str):
    return solve(data, lambda a, b: a < b, math.inf)
