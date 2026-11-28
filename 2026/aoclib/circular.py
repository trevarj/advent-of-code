"""Movement on a ring of integer positions."""


def advance(position, steps, size):
    """Return (new_position, zero_hits), not counting the starting position."""
    if not 0 <= position < size:
        raise ValueError("position must be in range(size)")
    end = position + steps
    if steps < 0:
        zero_hits = (position - 1) // size - (end - 1) // size
    else:
        zero_hits = end // size
    return end % size, zero_hits
