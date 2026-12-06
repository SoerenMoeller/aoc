from aoc import lines, ints


def part1(data: str):
    data = data.strip().strip("\n")

    buttons = []
    for c in data:
        if c in ["]", " "]:
            continue
        if c == "[":  # ]
            buttons.append("")
            continue
        buttons[-1] += c

    button_fns = [str_to_fn(button) for button in buttons]
    result = set()
    dfs(button_fns, 0, 0, result)

    return sum({t[0] for t in result})


def dfs(button_fns, depth, input_num, result):
    if depth > 3 or any((input_num, d) in result for d in range(0, depth + 1)):
        return

    result.add((input_num, depth))
    for button in button_fns:
        new_input = button(input_num)
        dfs(button_fns, depth + 1, new_input, result)


def str_to_fn(s: str):
    def fn(input_num: int):
        if s == "oct":
            return int(oct(input_num)[2:])
        if s == "bksp":
            if input_num < 10:
                return 0
            return input_num // 10
        if s[0] == "*":
            return input_num * int(s[1:])
        if s[0] == "/":
            return input_num // int(s[1:])
        if "-" in s:
            front = s.split("-")[0]
            back = s.split(">")[1]
            return int(str(input_num).replace(front, back))
        if input_num == 0:
            return int(s)
        return int(str(input_num) + s)

    return fn


def part2(data: str):
    data = data.strip().strip("\n")

    buttons = []
    for c in data:
        if c in ["]", " "]:
            continue
        if c == "[":  # ]
            buttons.append("")
            continue
        buttons[-1] += c

    button_fns = [str_to_fn2(button) for button in buttons]
    result = dfs2(button_fns)

    return sum({t for t in result})


def dfs2(button_fns):
    seen = {0}
    stack = [0]
    while stack:
        n = stack.pop()
        for fn in button_fns:
            m = fn(n)
            if m not in seen:
                seen.add(m)
                stack.append(m)
    return seen


def str_to_fn2(s: str):
    def fn(input_num: int):
        if s == "oct":
            if len(oct(input_num)[2:]) > 4:
                return input_num
            return int(oct(input_num)[2:])
        if s == "bksp":
            if input_num < 10:
                return 0
            return input_num // 10
        if s[0] == "*":
            if input_num * int(s[1:]) >= 10_000:
                return input_num
            return input_num * int(s[1:])
        if s[0] == "/":
            return input_num // int(s[1:])
        if "-" in s:
            front = s.split("-")[0]
            back = s.split(">")[1]
            return int(str(input_num).replace(front, back))
        if input_num == 0:
            return int(s)
        if len(str(input_num)) + len(s) > 4:
            return input_num
        return int(str(input_num) + s)

    return fn
