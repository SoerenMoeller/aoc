"""Run a day:  python run.py 1   |   python run.py 1 -e  (example input)"""
import argparse
import importlib
import time

from aoc import read_input

p = argparse.ArgumentParser()
p.add_argument("day", type=int)
p.add_argument("-e", "--example", action="store_true", help="use example.txt")
args = p.parse_args()

mod = importlib.import_module(f"day{args.day:02d}.solution")
data = read_input(args.day, args.example)

for part in ("part1", "part2"):
    t = time.perf_counter()
    result = getattr(mod, part)(data)
    print(f"{part}: {result}  ({(time.perf_counter() - t) * 1000:.1f} ms)")
