"""Parse the input text passed to an Advent of Code solver."""

import re


def int_rows(text, sep=None):
    """Parse rows of integers, skipping blank lines; sep defaults to whitespace."""
    return [
        list(map(int, line.split(sep))) for line in text.splitlines() if line.strip()
    ]


def regex_rows(pattern, rows):
    """Return capture tuples, requiring a full match for every row."""
    regex = re.compile(pattern)
    result = []
    for row in rows:
        match = regex.fullmatch(row)
        if match is None:
            raise ValueError(f"row does not match {regex.pattern!r}: {row!r}")
        result.append(match.groups())
    return result


def split_nested(text, *separators):
    """Apply one str.split per level, preserving singleton lists and empty fields."""
    if not separators:
        return text
    sep, *rest = separators
    return [split_nested(part, *rest) for part in text.split(sep)]
