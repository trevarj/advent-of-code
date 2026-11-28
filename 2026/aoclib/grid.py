"""Grid coordinates are zero-based (row, column) pairs."""


def grid_dict(rows):
    """Map each cell to its coordinate, including for ragged rows."""
    return {
        (row, col): cell
        for row, cells in enumerate(rows)
        for col, cell in enumerate(cells)
    }


def neighbors8(pos):
    """Yield all eight adjacent coordinates, including diagonals, without bounds."""
    row, col = pos
    for dr in (-1, 0, 1):
        for dc in (-1, 0, 1):
            if dr or dc:
                yield row + dr, col + dc
