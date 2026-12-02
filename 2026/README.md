# Advent of Code 2026

```sh
uv run run.py 1        # day01/input.txt
uv run run.py 1 -e     # day01/example.txt
uv add numpy           # add a package for all days
```

Without uv: `python -m venv .venv`, activate it, `pip install <package>`, then `python run.py 1`.

- Write solutions in `dayNN/solution.py` (`part1`, `part2` get the input as a string).
- Shared helpers live in `aoc.py`.
- More days: just create another `dayNN/` folder – nothing else to register.
