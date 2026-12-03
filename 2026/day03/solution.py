from aoc import lines, ints
import math


def dist(i1, j1, i2, j2):
    # dist in a grid, so integer distance
    return math.sqrt((i1 - i2) ** 2 + (j1 - j2) ** 2)


def part1(data: str):
    lines = data.split("\n")
    assert len(lines) == len(lines[0]), "Input is not a square"

    length = len(lines)
    count = 0

    for i in range(length):
        for j in range(length):
            if lines[i][j] != "#":
                continue

            # go through all square ranges
            max_bound = length - max(i, j)
            for k in range(1, max_bound):
                if (
                    lines[i + k][j + k] == "#"
                    and lines[i][j + k] == "#"
                    and lines[i + k][j] == "#"
                ):
                    count += 1

    return count


def part2(data: str):
    grid = data.strip().splitlines()
    pts = {
        (i, j) for i, row in enumerate(grid) for j, ch in enumerate(row) if ch == "#"
    }
    count = 0
    for i1, j1 in pts:
        for i2, j2 in pts:
            if (i1, j1) == (i2, j2):
                continue
            di, dj = i2 - i1, j2 - j1

            # rotate
            if (i2 - dj, j2 + di) in pts and (i1 - dj, j1 + di) in pts:
                count += 1

    # each found once per edge
    return count // 4
