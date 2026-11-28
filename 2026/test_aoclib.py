from graphlib import CycleError

from aoclib.circular import advance
from aoclib.graph import DisjointSet, count_dag_paths
from aoclib.grid import grid_dict, neighbors8
from aoclib.intervals import merge_ranges
from aoclib.parsing import int_rows, regex_rows, split_nested
from aoclib.sequences import is_repeated, max_subsequence


def test_helpers():
    assert int_rows(" 1 -2\r\n \r\n 0 3") == [[1, -2], [0, 3]]
    assert int_rows("4,5", sep=",") == [[4, 5]]
    assert regex_rows(r"([a-z])=(\d+)", ["x=0"]) == [("x", "0")]
    try:
        regex_rows(r"([a-z])=(\d+)", ["x=0!"])
    except ValueError:
        pass
    else:
        raise AssertionError("regex parser accepted unmatched trailing input")
    assert split_nested("x,,0", "\n", ",") == [["x", "", "0"]]

    grid = grid_dict(["ab", "c"])
    around = {p: grid.get(p) for p in neighbors8((0, 0))}
    assert len(around) == 8 and (0, 0) not in around
    assert {v for v in around.values() if v is not None} == {"b", "c"}
    assert grid == {(0, 0): "a", (0, 1): "b", (1, 0): "c"}

    ranges = [(8, 9), [4, 6], (2, 5), [3, 7]]
    assert merge_ranges(ranges) == [(2, 7), (8, 9)]
    assert ranges == [(8, 9), [4, 6], (2, 5), [3, 7]]
    assert advance(0, 0, 5) == (0, 0)
    assert advance(1, -7, 5) == (4, 2)
    assert advance(1, 9, 5) == (0, 2)
    assert is_repeated("abcabcabc") and not is_repeated("abcabcabc", times=2)
    assert not any(map(is_repeated, ("", "a", "abababa")))
    assert max_subsequence("92192", 3) == ["9", "9", "2"]
    assert max_subsequence("001", 3) == ["0", "0", "1"]

    groups = DisjointSet("abcd")
    groups.union("a", "b")
    groups.union("c", "d")
    assert groups.union("b", "d") and not groups.union("a", "c")
    assert groups.component_count == 1 and groups.component_sizes() == [4]
    graph = {"s": ("a", "b", "t"), "a": ("b", "t"), "b": ("t",)}
    assert count_dag_paths(graph, "s", "t") == 4
    assert count_dag_paths(graph, "s", "t", through=("b", "a")) == 1
    assert count_dag_paths(graph, "s", "t", through=("missing",)) == 0
    assert count_dag_paths({i: (i + 1,) for i in range(1200)}, 0, 1200) == 1
    try:
        count_dag_paths({"a": ("b",), "b": ("a",)}, "a", "b")
    except CycleError:
        pass
    else:
        raise AssertionError("path counter accepted a cycle")


if __name__ == "__main__":
    test_helpers()
