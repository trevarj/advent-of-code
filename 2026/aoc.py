import argparse
import runpy
import sys
from contextlib import redirect_stdout
from pathlib import Path


def _positive_int(value):
    number = int(value)
    if number < 1:
        raise argparse.ArgumentTypeError("must be a positive integer")
    return number


def main():
    parser = argparse.ArgumentParser(description="Run an Advent of Code 2026 solution.")
    parser.add_argument("day", type=int, choices=range(1, 13))
    parser.add_argument("part", type=int, choices=(1, 2))
    parser.add_argument("--example", type=_positive_int, metavar="N")
    parser.add_argument("--expect", metavar="ANSWER")
    args = parser.parse_args()
    if (args.example is None) != (args.expect is None):
        parser.error("--example and --expect must be used together")

    root = Path(__file__).resolve().parent
    script = root / f"{args.day}.py"
    if not script.is_file():
        raise SystemExit(f"No solver file: {script}")

    suffix = "" if args.example is None else f"-example-{args.example}"
    input_path = root / "inputs" / f"{args.day}{suffix}.txt"
    try:
        text = input_path.read_bytes().decode("utf-8")
    except (OSError, UnicodeDecodeError) as error:
        raise SystemExit(f"Cannot read input {input_path}: {error}") from None

    name = f"solve{args.part}"
    with redirect_stdout(sys.stderr):
        solve = runpy.run_path(str(script)).get(name)
        if not callable(solve):
            raise SystemExit(f"{script.name} must define {name}(text)")
        result = solve(text)
        if result is None:
            raise SystemExit(f"{script.name}: {name}(text) returned None")
        answer = str(result)

    if args.example is not None:
        if answer != args.expect:
            raise SystemExit(
                f"Example {args.example} failed: expected {args.expect!r}, got {answer!r}"
            )
        print(f"Example {args.example} passed.")
    else:
        if "\n" in answer or "\r" in answer:
            raise SystemExit("The real answer must fit on one line")
        print(f"Answer: {answer}")


if __name__ == "__main__":
    main()
