from aoc import lines, ints
from functools import cache
from collections import defaultdict
from fractions import Fraction
from fractions import Fraction
from z3 import Real, Solver, Or, sat


def parse(data: str):
    lines = data.splitlines()
    result = dict()
    for line in lines:
        if "is at" in line:
            split_line = line.split(" is at ")
            a = split_line[0]
            coords = tuple(int(x) for x in split_line[1].split(","))
            result[a] = coords
            continue
        if "is between" in line:
            split_line = line.split(" is between ")
            a = split_line[0]
            b_and_c = tuple(split_line[1].split(" and "))
            result[a] = b_and_c
            continue
        if "from" in line:
            split_line = line.split(" is ")
            a = split_line[0]
            split_back = split_line[1].split(" from ")
            coords = tuple(int(x) for x in split_back[0].split(","))
            b = split_back[1]
            result[a] = (coords, b)
            continue
        assert False, f"Unrecognized line: {line}"
    return result


def solve(config, current):
    @cache
    def solve_recur(current):
        entry = config[current]
        match entry:
            case (int(a), int(b)):
                return entry
            case ((int(x), int(y)), str(label)):
                res = solve_recur(label)
                return (res[0] + x, res[1] + y)
            case (str(s1), str(s2)):
                res1 = solve_recur(s1)
                res2 = solve_recur(s2)
                return (int((res1[0] + res2[0]) // 2), int((res1[1] + res2[1]) // 2))
            case _:
                assert False, f"Unrecognized entry: {current}"

    return solve_recur(current)


def part1(data: str):
    config = parse(data)

    return solve(config, "SHOVEL")


def parse_constraints(data: str):
    constraints = []
    for line in data.splitlines():
        if not line.strip():
            continue
        if " is at " in line:
            a, rest = line.split(" is at ")
            x, y = map(int, rest.split(","))
            constraints.append(("at", a, (x, y)))
        elif " is between " in line:
            z, rest = line.split(" is between ")
            x, y = rest.split(" and ")
            constraints.append(("between", z, x, y))
        elif " from " in line:
            a, rest = line.split(" is ", 1)
            off, b = rest.split(" from ")
            dx, dy = map(int, off.split(","))
            constraints.append(("offset", a, (dx, dy), b))
        else:
            raise ValueError(f"Unrecognized line: {line}")
    return constraints


def part2(data: str, target: str = "X"):
    s = Solver()
    coords = {}

    def var(name):
        if name not in coords:
            coords[name] = (Real(f"{name}_x"), Real(f"{name}_y"))
        return coords[name]

    for c in parse_constraints(data):
        match c:
            case ("at", a, (x, y)):
                ax, ay = var(a)
                s.add(ax == x, ay == y)
            case ("offset", a, (dx, dy), b):
                ax, ay = var(a)
                bx, by = var(b)
                s.add(ax == bx + dx, ay == by + dy)
            case ("between", z, x, y):
                for zc, xc, yc in zip(var(z), var(x), var(y)):
                    s.add(2 * zc == xc + yc)  # exact midpoint over the reals

    if s.check() != sat:
        raise ValueError("Instructions are contradictory")

    def value(m, v):
        r = m.eval(v, model_completion=True)
        return Fraction(r.numerator_as_long(), r.denominator_as_long())

    X = var(target)
    result = tuple(value(s.model(), c) for c in X)

    # make sure the answer is unique
    s.add(Or(X[0] != result[0], X[1] != result[1]))
    if s.check() == sat:
        other = tuple(value(s.model(), c) for c in X)
        raise ValueError(f"{target} is not unique, e.g. {result} and {other}")

    # print integers as plain ints, fractions as they are
    return tuple(int(v) if v.denominator == 1 else v for v in result)
