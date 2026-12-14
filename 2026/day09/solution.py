from aoc import lines, ints

HORIZONTAL = "-"
VERTICAL = "|"
BOT_RIGHT = "F"
TOP_LEFT = "J"
TOP_RIGHT = "L"
BOT_LEFT = "7"
OBSTRUCTION = "#"
DAMAGED = "."

patterns = [
    (
        HORIZONTAL,
        (0, -1),
        (0, 1),
        {HORIZONTAL, BOT_RIGHT, TOP_RIGHT},
        {HORIZONTAL, BOT_LEFT, TOP_LEFT},
    ),
    (
        VERTICAL,
        (-1, 0),
        (1, 0),
        {VERTICAL, BOT_LEFT, BOT_RIGHT},
        {VERTICAL, TOP_LEFT, TOP_RIGHT},
    ),
]


def part1(data: str):
    board = [[val for val in row] for row in data.splitlines()]
    open = {(i, j) for i in range(len(board)) for j in range(len(board[0]))}

    while open:
        i, j = open.pop()
        if board[i][j] != DAMAGED:
            continue

        for value, (dx_a, dy_a), (dx_b, dy_b), allowed_a, allowed_b in patterns:
            if (
                0 <= i + dx_a < len(board)
                and 0 <= j + dy_a < len(board[0])
                and board[i + dx_a][j + dy_a] in allowed_a
                and 0 <= i + dx_b < len(board)
                and 0 <= j + dy_b < len(board[0])
                and board[i + dx_b][j + dy_b] in allowed_b
            ):
                board[i][j] = value

                print_board(board)
                break

    return len(lines(data))


def print_board(data: list[list[str]]):
    for line in data:
        for element in line:
            print(element, end="")
        print()
    print()


def part2(data: str):
    return None
