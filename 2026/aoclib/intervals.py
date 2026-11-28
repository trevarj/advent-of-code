"""Operations on closed intervals."""


def merge_ranges(ranges):
    """Merge overlapping inclusive (lo, hi) pairs without mutating the input."""
    merged = []
    for lo, hi in sorted((lo, hi) for lo, hi in ranges):
        if hi < lo:
            raise ValueError(f"reversed range: ({lo}, {hi})")
        if not merged or merged[-1][1] < lo:
            merged.append((lo, hi))
        elif hi > merged[-1][1]:
            merged[-1] = merged[-1][0], hi
    return merged
