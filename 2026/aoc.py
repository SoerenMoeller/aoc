"""Shared helpers for all days."""
from pathlib import Path

ROOT = Path(__file__).parent


def read_input(day: int, example: bool = False) -> str:
    name = "example.txt" if example else "input.txt"
    return (ROOT / f"day{day:02d}" / name).read_text().rstrip("\n")


def lines(data: str) -> list[str]:
    return data.splitlines()


def ints(data: str) -> list[int]:
    import re
    return [int(x) for x in re.findall(r"-?\d+", data)]
