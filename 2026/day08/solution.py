from aoc import lines, ints
from math import isqrt


def part1(data: str):
    lines = data.splitlines()
    seed = lines[0].split(": ")[1]
    pw_start = int(lines[1].split(": ")[1])
    pw_length = int(lines[2].split(": ")[1])

    return solve(seed, pw_start, pw_length)


def solve(seed: str, pw_start: int, pw_length: int):
    N = 1
    while len(seed) < pw_start + pw_length:
        substring = seed[N - 1 : 2 * N - 1]
        seed += substring[::-1]
        N += 1

    return seed[pw_start - 1 : pw_start + pw_length - 1]


def orig_index(p: int, L: int) -> int:
    while p >= L:
        q = p - L
        N = (isqrt(8 * q + 1) + 1) // 2  # Block mit N(N-1)/2 <= q < N(N+1)/2
        while (N - 1) * N // 2 > q:
            N -= 1
        while N * (N + 1) // 2 <= q:
            N += 1
        j = q - (N - 1) * N // 2  # Versatz im Block
        p = 2 * N - 2 - j  # gespiegelte Quellposition
    return p


def part2(data: str):
    lines = data.splitlines()
    seed = lines[0].split(": ")[1]
    pw_start = int(lines[1].split(": ")[1]) + 100_000_000_000_000
    pw_length = int(lines[2].split(": ")[1])
    L = len(seed)
    return "".join(seed[orig_index(pw_start - 1 + k, L)] for k in range(pw_length))
