"""Bounded, host-side staging of ordered binary64 programs and their derivatives."""
from collections import Counter
from dataclasses import dataclass
import math
import struct

MAX_NODES = 512
MAX_STAGES = 128
MAX_ARITY = 16
MAX_LANES = 64
MAX_RANK = 4
WORD = 8
INDEX_LIMIT = (1 << 63) - 1


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def bits(value):
    return struct.unpack("=q", struct.pack("=d", value))[0]


def volume(shape):
    require(type(shape) is list and len(shape) <= MAX_RANK, "invalid rank")
    count = 1
    for extent in shape:
        require(type(extent) is int and 0 <= extent <= INDEX_LIMIT, "expected fixed extent")
        require(extent == 0 or count <= INDEX_LIMIT // extent, "element count overflow")
        count *= extent
    require(count <= INDEX_LIMIT // WORD, "byte count overflow")
    require(count <= MAX_LANES, "outside the staging limit")
    return count


@dataclass(frozen=True)
class Node:
    op: str
    args: tuple
    payload: int = 0


class Program:
    """A topological list. Node identity, including each argument occurrence, is significant."""

    def __init__(self, limit=MAX_NODES):
        require(type(limit) is int and 0 < limit <= MAX_NODES, "invalid expansion limit")
        self.limit = limit
        self.nodes = []
        self.inputs = []
        self.outputs = []
        self.checked = []
        self.stages = []

    def emit(self, op, *args, payload=0):
        require(len(self.nodes) < self.limit, "derivative expansion limit exceeded")
        require(all(type(i) is int and 0 <= i < len(self.nodes) for i in args), "bad edge")
        index = len(self.nodes)
        self.nodes.append(Node(op, args, payload))
        return index

    def input(self):
        require(len(self.inputs) < MAX_ARITY, "too many scalar arguments")
        index = self.emit("input", payload=len(self.inputs))
        self.inputs.append(index)
        return index

    def literal(self, value):
        return self.emit("literal", payload=bits(value))

    def gradient(self, loss):
        """Append the VJP for seed one. Preserve reverse visit order, including duplicate edges."""
        # A read selects one lane. Other arguments supply storage only.
        # Keep primal nodes and all explicit validation roots intact.
        active = []
        for node in self.nodes[:loss + 1]:
            if node.op == "read":
                active.append(active[node.args[node.payload]])
            else:
                active.append(node.op == "input" or any(active[j] for j in node.args))
        derivatives = {loss: self.literal(1.0)}
        zero = self.literal(0.0)

        def add(parent, term):
            if parent in derivatives:
                term = self.emit("add", derivatives[parent], term)
            derivatives[parent] = term

        for i in range(loss, -1, -1):
            if not active[i] or i not in derivatives:
                continue
            node = self.nodes[i]
            weight = derivatives[i]
            if node.op == "mul":
                left, right = node.args
                if active[left]:
                    add(left, self.emit("mul", weight, right))
                if active[right]:
                    add(right, self.emit("mul", weight, left))
            elif node.op in ("add", "sub"):
                if active[node.args[0]]:
                    add(node.args[0], weight)
                if active[node.args[1]]:
                    add(node.args[1], weight if node.op == "add" else self.emit("neg", weight))
            elif node.op == "neg":
                add(node.args[0], self.emit("neg", weight))
            elif node.op == "read":
                add(node.args[node.payload], weight)
            else:
                require(node.op in ("literal", "input"), "missing pullback")
        self.outputs = [loss] + [derivatives.get(i, zero) for i in self.inputs]

    def jvp(self, loss):
        """Append one forward sweep with an explicit direction in the second input block."""
        seeds = [self.input() for _ in self.inputs.copy()]
        zero = self.literal(0.0)
        tangents = []
        for i in range(loss + 1):
            node = self.nodes[i]
            op = node.op
            if op == "input":
                tangent = seeds[node.payload]
            elif op == "literal":
                tangent = zero
            elif op == "mul":
                a, b = node.args
                tangent = self.emit("add", self.emit("mul", tangents[a], b),
                                    self.emit("mul", a, tangents[b]))
            elif op == "read":
                tangent = tangents[node.args[node.payload]]
            else:
                require(op in ("neg", "add", "sub"), "missing tangent rule")
                tangent = self.emit(op, *(tangents[j] for j in node.args))
            tangents.append(tangent)
        self.outputs = [loss, tangents[loss]]

    def plan(self):
        uses = Counter(self.outputs + self.checked)
        live = set(self.outputs + self.checked)
        for i in reversed(range(len(self.nodes))):
            if i in live:
                live.update(self.nodes[i].args)
                uses.update(self.nodes[i].args)
        buffers = {node.args for node in self.nodes if node.op == "read"}
        return dict(nodes=len(self.nodes), live=len(live), uses=[uses[i] for i in range(len(self.nodes))],
                    operations=dict(Counter(node.op for node in self.nodes)),
                    tensor_stores=len(buffers), payload_bytes=sum(len(b) * WORD for b in buffers),
                    stages=self.stages, outputs=self.outputs)

    def optimize(self):
        """One forward CSE/copy pass on the *differentiated* graph, then one backward liveness pass."""
        reduced = Program(self.limit)
        reduced.stages = self.stages
        aliases, seen = [], {}
        for node in self.nodes:
            if node.op == "read":
                aliases.append(aliases[node.args[node.payload]])
                continue
            key = Node(node.op, tuple(aliases[i] for i in node.args), node.payload)
            if key not in seen:
                seen[key] = reduced.emit(key.op, *key.args, payload=key.payload)
            aliases.append(seen[key])
        reduced.outputs = [aliases[i] for i in self.outputs]
        reduced.inputs = [aliases[i] for i in self.inputs]
        reduced.checked = list(dict.fromkeys(aliases[i] for i in self.checked))
        live = set(reduced.outputs + reduced.inputs + reduced.checked)
        for i in reversed(range(len(reduced.nodes))):
            if i in live:
                live.update(reduced.nodes[i].args)
        result = Program(self.limit)
        remap = {}
        for i, node in enumerate(reduced.nodes):
            if i in live:
                remap[i] = result.emit(node.op, *(remap[j] for j in node.args), payload=node.payload)
        result.inputs = [remap[i] for i in reduced.inputs]
        result.outputs = [remap[i] for i in reduced.outputs]
        result.checked = [remap[i] for i in reduced.checked]
        result.stages = [dict(s, store=False) for s in self.stages]
        return result


def broadcast(left, right):
    rank = max(len(left), len(right))
    a = [1] * (rank - len(left)) + left
    b = [1] * (rank - len(right)) + right
    require(all(x == y or 1 in (x, y) for x, y in zip(a, b)), "incompatible broadcast")
    return [y if x == 1 else x for x, y in zip(a, b)]


def offset(i, shape, source):
    result, stride = 0, 1
    for axis in range(1, len(source) + 1):
        if source[-axis] != 1:
            result += (i % shape[-axis]) * stride
        i //= shape[-axis]
        stride *= source[-axis]
    return result


def stage(spec, mode="grad"):
    """Fixed-shape subset of TensorOp. Validate all stages, even those with no consumers."""
    require(type(spec) is list and 0 < len(spec) <= MAX_STAGES, "invalid stage count")
    program = Program()
    values, shapes = [], []
    for i, step in enumerate(spec):
        require(type(step) is list and step and type(step[0]) is str, f"invalid stage {i}")
        op, operands = step[0], step[1:]
        require(op in ("input", "const", "add", "sub", "mul", "neg", "sum", "reshape"),
                f"unsupported operation at stage {i}")
        arity = 1 if op in ("input", "neg", "sum") else 2
        require(len(operands) == arity, f"wrong arity at stage {i}")
        edges = [] if op in ("input", "const") else operands[:1] if op == "reshape" else operands
        require(all(type(j) is int and 0 <= j < i for j in edges), f"bad edge at stage {i}")
        if op in ("input", "const"):
            shape = operands[0]
            count = volume(shape)
            if op == "input":
                lanes = [program.input() for _ in range(count)]
            else:
                data = operands[1]
                require(type(data) is list and len(data) == count and
                        all(type(x) in (int, float) and math.isfinite(x) for x in data),
                        f"invalid constants at stage {i}")
                lanes = [program.literal(x) for x in data]
        elif op == "reshape":
            source, shape = operands
            require(volume(shape) == len(values[source]), f"invalid reshape at stage {i}")
            lanes = values[source]
        elif op == "neg":
            shape = shapes[edges[0]]
            lanes = [program.emit("neg", x) for x in values[edges[0]]]
        elif op == "sum":
            shape = []
            total = program.literal(0.0)
            for x in values[edges[0]]:
                total = program.emit("add", total, x)
            lanes = [total]
        else:
            a, b = edges
            shape = broadcast(shapes[a], shapes[b])
            lanes = [program.emit(op, values[a][offset(k, shape, shapes[a])],
                                  values[b][offset(k, shape, shapes[b])]) for k in range(volume(shape))]
        store = bool(shape and lanes and op not in ("input", "const"))
        if store:
            lanes = [program.emit("read", *lanes, payload=k) for k in range(len(lanes))]
        values.append(lanes)
        shapes.append(shape)
        program.stages.append(dict(op=op, operands=edges, shape=shape, store=store))
    require(shapes[-1] == [], "scalar output required")
    uses = Counter(j for s in program.stages for j in s["operands"])
    for i, step in enumerate(program.stages):
        step["uses"] = uses[i]
        step["decision"] = ("scalar or input" if not step["store"] else
                            "dead" if not uses[i] else "retain shared scalars" if uses[i] > 1 else
                            "remove reshape" if step["op"] == "reshape" else "fuse single use")
    require(mode in ("grad", "jvp"), "unknown derivative mode")
    (program.gradient if mode == "grad" else program.jvp)(values[-1][0])
    return program
