from aoc import lines, ints


def part1(data: str):
    lines = data.strip().splitlines()
    count = 0

    for code in lines:
        for pattern_length in range(1, len(code) + 1):
            amount = len(code) // pattern_length
            splits = [[] for _ in range(amount + 1)]

            for i in range(len(code)):
                splits[i // pattern_length].append(code[i])

            if check_splits(splits, pattern_length):
                count += pattern_length
                break

    return count


def check_splits(splits: list[list[str]], pattern_length: int):
    filter_lists = [
        [s[idx] for s in splits if idx < len(s)] for idx in range(pattern_length)
    ]

    return all(len(set(l for l in L if l != "?")) <= 1 for L in filter_lists)


def part2(data: str):
    data = "".join(data.strip().splitlines())
    return part1(data)
