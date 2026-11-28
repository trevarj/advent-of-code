"""Disjoint sets and path counts in directed acyclic graphs."""

from graphlib import TopologicalSorter


class DisjointSet:
    """Track components of hashable nodes with path halving and union by size."""

    def __init__(self, nodes):
        self._parents = {node: node for node in nodes}
        self._sizes = dict.fromkeys(self._parents, 1)

    def _root(self, node):
        parents = self._parents
        while node not in self._sizes:
            parents[node] = parents[parents[node]]
            node = parents[node]
        return node

    def union(self, a, b):
        """Merge the components of a and b; return whether they were distinct."""
        a, b = self._root(a), self._root(b)
        if a is b or a == b:
            return False
        sizes = self._sizes
        if sizes[a] < sizes[b]:
            a, b = b, a
        self._parents[b] = a
        sizes[a] += sizes.pop(b)
        return True

    @property
    def component_count(self):
        """Return the current number of components."""
        return len(self._sizes)

    def component_sizes(self):
        """Return a snapshot of component sizes in unspecified order."""
        return list(self._sizes.values())


def count_dag_paths(graph, start, end, *, through=()):
    """Count paths in a successor mapping, visiting every node in through.

    Missing keys are sinks. Cycles raise graphlib.CycleError.
    """
    graph = {node: tuple(successors) for node, successors in graph.items()}
    # Making successors dependencies gives the order needed for backward DP.
    sorter = TopologicalSorter(graph)
    sorter.add(start)
    sorter.add(end)
    required = set(through) - {start, end}
    paths = {end: 1}
    for node in sorter.static_order():
        if node not in paths:
            paths[node] = sum(paths.get(child, 0) for child in graph.get(node, ()))
        if node in required:
            required.remove(node)
            # Predecessors must now reach end through this checkpoint.
            paths = {node: paths[node]}
    return paths.get(start, 0) if not required else 0
