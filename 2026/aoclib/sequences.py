"""Repeated units and fixed-length subsequences."""


def is_repeated(text, times=None):
    """Test for repeated copies of a nonempty unit, optionally exactly times copies."""
    size = len(text)
    if times is not None:
        if times < 2 or not size or size % times:
            return False
        unit = text[: size // times]
        return text == unit * times
    # A nontrivial rotation equals the original only for periodic text.
    return bool(text) and (text + text).find(text, 1, 2 * size - 1) != -1


def max_subsequence(items, length):
    """Return the lexicographically largest subsequence of the given length as a list."""
    size = len(items)
    if not 0 <= length <= size:
        raise ValueError("length must be between zero and the number of items")
    if not length:
        return []
    result = []
    for index, item in enumerate(items):
        # Drop smaller prefixes only while enough items remain to fill the result.
        while result and result[-1] < item and len(result) + size - index > length:
            result.pop()
        if len(result) < length:
            result.append(item)
    return result
