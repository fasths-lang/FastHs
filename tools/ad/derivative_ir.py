"""Checked import of the fixed-shape arithmetic subset of Numeric.DerivativeIR.dumpProgram."""
import json
import math
import re
import struct

from graph import MAX_STAGES, Program, broadcast, offset, require, volume

SHAPE = r"(\[(?:\d+(?:,\d+)*)?\])"
FLOAT = r"f64\(0x([0-9a-f]{16}), [^()\n,]+\)"


def load_ir(text):
    require(len(text) <= 65536, "oversize IR")
    lines = iter(text.splitlines())
    program = Program()
    values, shapes = [], []

    def read(pattern):
        line = next(lines, "")
        result = re.fullmatch(pattern, line)
        require(result, f"invalid IR record {line[:64]}")
        return result.groups()

    def record(ids, shape):
        require(len(ids) == volume(shape), "inconsistent result width")
        if shape and ids:
            ids = [program.emit("read", *ids, payload=i) for i in range(len(ids))]
        values.append(ids)
        shapes.append(shape)

    def constant(raw):
        value = struct.unpack(">d", bytes.fromhex(raw))[0]
        require(math.isfinite(value), "non-finite constant")
        return program.literal(value)

    def refs(line):
        require(re.fullmatch(r"\[(?:%\d+(?:, %\d+)*)?\]", line), "bad output list")
        indices = [int(s) for s in re.findall(r"%(\d+)", line)]
        require(all(i < len(values) for i in indices), "unknown output")
        return indices

    def reduce_to(source, target, bucket):
        totals = [program.literal(0.0) for _ in range(volume(target))]
        for lane, value in enumerate(values[source]):
            index = bucket(lane)
            totals[index] = program.emit("add", totals[index], value)
        return totals

    read("fasths-deriv-ir v1")
    kind, = read(r"kind (grad|jvp|vjp|primal)")
    arguments = {}
    for group, name in (("primal", "in"), ("seed", "seed")):
        count = int(read(group + r"_inputs (\d+)")[0])
        require(count <= MAX_STAGES, "too many inputs")
        fields = []
        for i in range(count):
            shape, elements = read(f"  {name} {i} : f64" + SHAPE + r" \(elems=(\d+)\)")
            shape = json.loads(shape)
            require(volume(shape) == int(elements), "bad input width")
            fields.append((shape, [program.input() for _ in range(int(elements))]))
        arguments[group] = fields
    require(kind != "primal" or not arguments["seed"], "unexpected primal seed")
    # The interpreter validates every argument, including unused inputs and seeds.
    program.checked.extend(program.inputs)
    count = int(read(r"nodes (\d+)")[0])
    require(0 < count <= MAX_STAGES, "bad IR node count")
    for i in range(count):
        raw_shape, op, data = read(f"  %{i} : f64" + SHAPE + r" = ([a-z_]+)(.*)")
        shape = json.loads(raw_shape)
        width = volume(shape)
        edges = [int(s) for s in re.findall(r"%(\d+)", data)]
        require(all(j < i for j in edges), f"bad edge at %{i}")
        if op in ("primal_in", "seed_in"):
            fields = arguments[op.split("_")[0]]
            require(re.fullmatch(r" \d+", data) and int(data) < len(fields), "unknown input")
            actual, lanes = fields[int(data)]
            require(shape == actual, "incorrect input shape")
        elif op == "zeros" and not data:
            lanes = [program.literal(0.0)] * width
        elif op in ("const", "fill"):
            if op == "fill":
                match = re.fullmatch(" " + FLOAT, data)
                require(match, "invalid fill")
                lanes = [constant(match[1])] * width
            else:
                require(re.fullmatch(r" \[(?:" + FLOAT + "(?:, " + FLOAT + r")*)?\]", data),
                        "invalid constant vector")
                lanes = [constant(raw) for raw in re.findall(FLOAT, data)]
        elif op in ("add", "sub", "mul") and re.fullmatch(r" %\d+ %\d+", data):
            a, b = edges
            require(shape == broadcast(shapes[a], shapes[b]), "incorrect broadcast shape")
            lanes = [program.emit(op, values[a][offset(k, shape, shapes[a])],
                                  values[b][offset(k, shape, shapes[b])]) for k in range(width)]
        elif op == "neg" and re.fullmatch(r" %\d+", data):
            a, = edges
            require(shapes[a] == shape, "wrong neg shape")
            lanes = [program.emit("neg", x) for x in values[a]]
        elif op in ("reshape", "broadcast_to", "reduce_broadcast") and re.fullmatch(
                " " + SHAPE + r" %\d+", data):
            a, = edges
            require(shape == json.loads(data.split()[0]), "target shape mismatch")
            origin = shapes[a]
            if op == "reshape" or origin == shape:
                lanes = values[a]
            elif op == "broadcast_to":
                require(broadcast(shape, origin) == shape, "bad expansion")
                lanes = [values[a][offset(k, shape, origin)] for k in range(width)]
            else:
                require(broadcast(shape, origin) == origin, "bad contraction")
                lanes = reduce_to(a, shape, lambda k: offset(k, origin, shape))
        elif op == "sum_axis" and re.fullmatch(r" \d+ %\d+", data):
            a, = edges
            axis = int(data.split()[0])
            origin = shapes[a]
            require(axis < len(origin) and origin[:axis] + origin[axis + 1:] == shape, "bad axis")
            inner = math.prod(origin[axis + 1:])
            block = inner * origin[axis]
            lanes = reduce_to(a, shape, lambda k: k // block * inner + k % inner)
        elif op == "expand_axis" and re.fullmatch(r" axis=\d+ extent=\d+ %\d+", data):
            a, = edges
            axis, extent = map(int, re.findall(r"=(\d+)", data))
            require(axis < len(shape) and extent == shape[axis] and
                    shape[:axis] + shape[axis + 1:] == shapes[a], "bad expansion axis")
            inner = math.prod(shape[axis + 1:])
            lanes = [values[a][k // (inner * extent) * inner + k % inner] for k in range(width)]
        else:
            raise ValueError(f"unsupported operation at %{i}: {op}")
        record(lanes, shape)
        program.stages.append(dict(op=op, operands=edges, shape=shape, store=bool(shape and lanes)))
        # Arithmetic is checked even when its result has no consumers.
        program.checked.extend(lanes)
    primal = refs(read(r"primal_outputs (.*)")[0])
    derivative = refs(read(r"deriv_outputs (.*)")[0])
    read("end")
    require(next(lines, None) is None, "trailing IR")
    require(primal and ((kind == "primal") == (not derivative)), "inconsistent outputs")
    if kind == "grad":
        require(len(primal) == 1 and not shapes[primal[0]] and not arguments["seed"] and
                [shapes[i] for i in derivative] == [s for s, _ in arguments["primal"]], "bad gradient")
    if kind == "jvp":
        require([shapes[i] for i in derivative] == [shapes[i] for i in primal] and
                [s for s, _ in arguments["seed"]] == [s for s, _ in arguments["primal"]], "bad JVP")
    if kind == "vjp":
        require([shapes[i] for i in primal] == [s for s, _ in arguments["seed"]] and
                [shapes[i] for i in derivative] == [s for s, _ in arguments["primal"]], "bad VJP")
    program.outputs = [lane for i in primal + derivative for lane in values[i]]
    require(program.outputs and len(program.outputs) <= MAX_STAGES, "invalid output size")
    return program
