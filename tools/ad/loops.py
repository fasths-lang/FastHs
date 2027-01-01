"""Checked loop-shaped reverse plans. The graph size is independent of the lane count."""
from dataclasses import dataclass
from math import prod, isfinite
import argparse
import json
from pathlib import Path

from graph import MAX_ARITY, MAX_STAGES, broadcast, require

MAX_WORDS = 1 << 20
MAX_VISITS = 1 << 27
MAX_SOURCE_BYTES = 65536
ARITY = {"input": 1, "parameter": 1, "const": 2, "slice": 3, "neg": 1,
         "add": 2, "sub": 2, "mul": 2, "matmul": 2, "sum": 1}
LEAVES = ("input", "parameter")


@dataclass(frozen=True)
class Node:
    op: str
    shape: tuple
    edges: tuple
    active: bool
    payload: int | float = 0


def shape_of(dims):
    require(type(dims) is list and len(dims) <= 2 and
            all(type(n) is int and 0 < n <= MAX_WORDS for n in dims)
            and prod(dims) <= MAX_WORDS, "invalid fixed shape")
    return tuple(dims)


def number(value):
    require(type(value) in (int, float) and abs(value) <= float.fromhex("0x1.fffffffffffffp1023")
            and isfinite(value), "invalid scalar")
    return float(value)


class Plan:
    """One reduction domain with optional dense product. No lane-level graph expansion."""

    def __init__(self, spec, policy="auto"):
        require(type(spec) is list and 1 < len(spec) <= MAX_STAGES, "invalid loop graph size")
        require(policy in ("auto", "store", "recompute"), "invalid storage policy")
        self.nodes = []
        self.inputs = []
        self.bases = {}
        self.words = 0
        self.matrix = None
        self.scale = 1.0
        for i, step in enumerate(spec):
            require(type(step) is list and step and type(step[0]) is str
                    and ARITY.get(step[0]) == len(step) - 1, f"bad stage {i}")
            op, args = step[0], step[1:]
            values = 0
            edges = args[:1] if op == "slice" else [] if op in (*LEAVES, "const") else args
            require(all(type(j) is int and 0 <= j < i for j in edges), f"invalid edge {i}")
            sources = [self.nodes[j] for j in edges]
            active = any(parent.active for parent in sources)
            if op in LEAVES:
                shape = shape_of(args[0])
                self.inputs.append(i)
                active = op == "input"
                if active:
                    self.bases[i] = self.words
                    self.words += prod(shape)
            elif op == "const":
                require(args[0] == [] and type(args[1]) is list and len(args[1]) == 1,
                        "loop constants must be scalar")
                shape, values = (), number(args[1][0])
            elif op == "slice":
                source, begin, length = args
                require(sources[0].op in LEAVES and len(sources[0].shape) == 1
                        and type(begin) is int and type(length) is int
                        and 0 <= begin < begin + length <= sources[0].shape[0], "bad slice")
                shape, values = (length,), begin
            elif op == "matmul":
                left, right = sources
                require(self.matrix is None and all(node.op in LEAVES and len(node.shape) == 2
                        for node in sources) and left.shape[1] == right.shape[0], "bad product")
                shape = shape_of([left.shape[0], right.shape[1]])
                self.matrix = i
            elif op == "sum":
                require(i in (len(spec)-1, len(spec)-2) and sources[0].shape, "expected final sum")
                self.loss = edges[0]
                shape = ()
            elif op == "neg":
                shape = sources[0].shape
            else:
                shape = shape_of(broadcast(*[list(node.shape) for node in sources]))
            self.nodes.append(Node(op, shape, tuple(edges), active, values))
        root = self.nodes[-1]
        sums = [i for i, node in enumerate(self.nodes) if node.op == "sum"]
        require(len(sums) == 1 and root.active, "expected one active scalar reduction")
        if root.op != "sum":
            require(root.op == "mul" and sums[0] in root.edges, "expected scaled sum")
            factor = self.nodes[root.edges[1 - root.edges.index(sums[0])]]
            require(factor.op == "const", "expected scalar loss scale")
            self.scale = factor.payload
        self.shape = self.nodes[self.loss].shape
        self.size = prod(self.shape)
        require(len(self.inputs) <= MAX_ARITY and
                sum(prod(self.nodes[i].shape) for i in self.inputs) <= MAX_WORDS,
                "loop input budget exceeded")
        visited = {len(spec)-1}
        self.operands = set()
        if self.matrix is not None:
            matrix = self.nodes[self.matrix]
            self.operands.update(matrix.edges)
            require(matrix.shape == self.shape, "cannot expand a matrix result")
        for i in reversed(range(len(spec))):
            node = self.nodes[i]
            require(i in visited, "unused expression")
            visited.update(node.edges)
            if node.op != "matmul":
                require(not self.operands.intersection(node.edges), "matrix source also used pointwise")
            if i <= self.loss and i not in self.operands and node.op not in LEAVES:
                require(node.shape in ((), self.shape), "broadcast only inputs or scalars")
        depth = self.nodes[self.nodes[self.matrix].edges[0]].shape[1] if self.matrix is not None else 0
        self.recompute = policy == "recompute" and bool(depth)
        visits = len(spec) + 3 * depth
        if self.recompute:
            visits += len(spec) + depth
        require(self.size * visits <= MAX_VISITS, "loop work limit exceeded")
        # Storage counts matrix and transpose payloads, excluding runtime headers and inputs.
        # Large products instead consume a single lane immediately and keep no saved tensor.
        self.saved = self._matrix_words()
        self.store = bool(self.saved and (policy == "store" or
                          (policy == "auto" and self.saved <= MAX_WORDS)))
        require(not self.store or self.saved <= MAX_WORDS, "checkpoint budget exceeded")

    def _matrix_words(self):
        if self.matrix is None:
            return 0
        left, right = (self.nodes[i] for i in self.nodes[self.matrix].edges)
        # Packed factors, product, seed, packed seed view, transposes and pullbacks.
        product = prod(left.shape) + prod(right.shape)
        return (product + self.size + (2 * self.size if left.active or right.active else 0)
                + product * (int(left.active) + int(right.active)))

    def manifest(self):
        return dict(shape=self.shape, inputs=self.inputs, gradient_offsets=self.bases,
                    gradient_words=self.words, active=[i for i, n in enumerate(self.nodes) if n.active],
                    saved_matrix_words=self.saved if self.store else 0,
                    stages=len(self.nodes),
                    policy="store" if self.store else "recompute" if self.recompute else "stream")


def main():
    from loop_emit import module_source
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("graph", type=Path)
    parser.add_argument("destination", type=Path)
    parser.add_argument("--policy", default="auto", choices=["auto", "store", "recompute"])
    args = parser.parse_args()
    with args.graph.open("rb") as source:
        data = source.read(MAX_SOURCE_BYTES + 1)
    require(0 < len(data) <= MAX_SOURCE_BYTES, "invalid graph file size")
    plan = Plan(json.loads(data), args.policy)
    source = module_source(plan)
    with args.destination.open("x", encoding="utf8") as output:
        output.write(source)
    print(json.dumps(plan.manifest(), sort_keys=True))


if __name__ == "__main__":
    main()
