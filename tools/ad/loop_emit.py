"""Lower a validated reduction graph to a pure, shape-checked FastHs kernel."""
from math import prod

from emit import word
from graph import bits
from loops import LEAVES


def literal(value):
    return "f64FromBits " + word(bits(value))


def index_for(shape, domain):
    if prod(shape) == 1:
        return "0"
    if shape == domain:
        return "lane"
    if shape[-1] == 1:
        return "row"
    return "column"


def lane_code(plan):
    """Forward values are shared SSA locals. Only active edges produce adjoints."""
    lines = []
    gradients = {plan.loss: "seed"}
    for i, node in enumerate(plan.nodes[:plan.loss + 1]):
        if i in plan.operands:
            continue
        args = node.edges
        if node.op in LEAVES:
            if node.shape != plan.shape and node.shape and len(plan.shape) == 1:
                # Longer vectors exist only as slice bases.
                if prod(node.shape) > 1:
                    continue
            rhs = f"arg{i} V.! {index_for(node.shape, plan.shape)}"
        elif node.op == "slice":
            rhs = f"arg{args[0]} V.! (lane+{node.payload})"
        elif node.op == "matmul":
            rhs = "M.at productMatrix row column" if plan.store else "dot row column 0 0.0"
        elif node.op == "const":
            rhs = literal(node.payload)
        elif node.op == "neg":
            rhs = f"negate v{args[0]}"
        else:
            operator = {"add": "+", "sub": "-", "mul": "*"}[node.op]
            rhs = f"v{args[0]} {operator} v{args[1]}"
        lines.append(f"v{i} = {rhs}")

    for i in range(plan.loss, -1, -1):
        node = plan.nodes[i]
        if i not in gradients or node.op in LEAVES + ("slice", "matmul", "const"):
            continue
        for slot, parent in enumerate(node.edges):
            if not plan.nodes[parent].active:
                continue
            value = gradients[i]
            if node.op == "mul":
                value = f"({value} * v{node.edges[1-slot]})"
            elif node.op == "neg" or (node.op == "sub" and slot):
                value = f"(negate {value})"
            previous = gradients.get(parent)
            symbol = f"edge{i}to{parent}by{slot}"
            lines.append(f"{symbol} = " + (f"{previous} + {value}" if previous else value))
            gradients[parent] = symbol
    return lines, gradients


def factors(plan):
    left, right = plan.nodes[plan.matrix].edges
    rows, depth = plan.nodes[left].shape
    width = plan.nodes[right].shape[1]
    if plan.store:
        return [f"leftMatrix = M.generate {rows} {depth} (\\r k -> arg{left} V.! (r*{depth}+k))",
                f"rightMatrix = M.generate {depth} {width} (\\k c -> arg{right} V.! (k*{width}+c))",
                "productMatrix = M.multiply leftMatrix rightMatrix"]
    return [f"""dot row column k total =
        if k == {depth} then total
        else dot row column (k+1) (total + (arg{left} V.! (row*{depth}+k)) * (arg{right} V.! (k*{width}+column)))"""]


def product_pullback(plan, bindings):
    """Choose strict blocked matrix products or a bounded, tensor-free contraction."""
    left, right = plan.nodes[plan.matrix].edges
    rows, depth = plan.nodes[left].shape
    width = plan.nodes[right].shape[1]
    if not plan.store:
        updates = []
        latest = "buffer"
        for operand, offset, factor in (
                (left, f"row*{depth}+k", f"arg{right} V.! (k*{width}+column)"),
                (right, f"k*{width}+column", f"arg{left} V.! (row*{depth}+k)")):
            if operand in plan.bases:
                name = f"partial{len(updates)}"
                updates.append(f"{name} = addAt {latest} ({plan.bases[operand]}+{offset}) (weight * ({factor}))")
                latest = name
        body = "\n                 ".join(updates)
        bindings.append(f"""contract row column weight k buffer =
        if k == {depth} then buffer
        else let {body}
             in contract row column weight (k+1) {latest}""")
        return "buffer"
    bindings.append(f"upstream = M.generate {rows} {width} (\\r c -> primPackedAt seeds (r*{width}+c))")
    latest = "buffer"
    for number, (operand, height, stride, expression) in enumerate((
            (left, rows, depth, f"M.multiply upstream (M.generate {width} {depth} (\\r c -> M.at rightMatrix c r))"),
            (right, depth, width, f"M.multiply (M.generate {depth} {rows} (\\r c -> M.at leftMatrix c r)) upstream"))):
        if operand not in plan.bases:
            continue
        bindings.extend([f"pull{number} = {expression}",
                         f"""scatter{number} pos result =
        if pos == {height*stride} then result
        else scatter{number} (pos+1) (addAt result ({plan.bases[operand]}+pos) (M.at pull{number} (quot pos {stride}) (rem pos {stride})))""",
                         f"gradient{number} = scatter{number} 0 {latest}"])
        latest = f"gradient{number}"
    return latest


def rolling_pair(plan, gradients):
    """Two adjacent views cover every active word once the final carry is written."""
    if len(plan.shape) != 1 or len(plan.bases) != 1 or plan.words != plan.size + 1:
        return None
    views = {}
    for i, value in gradients.items():
        node = plan.nodes[i]
        if node.op == "slice" and node.shape == plan.shape and node.payload not in views:
            views[node.payload] = value
        elif node.op in LEAVES + ("slice",):
            return None
    return (views[0], views[1]) if set(views) == {0, 1} else None


def definition(plan):
    args = [f"arg{i}" for i in plan.inputs]
    signature = " -> ".join(["V.Vector Double"] * len(args) + ["(Double, [Double])"])
    checks = [f"V.length arg{i} == {prod(plan.nodes[i].shape)}" for i in plan.inputs]
    checks += [f"all finite (V.toList arg{i})" for i in plan.inputs]
    lines, gradients = lane_code(plan)
    rolling = rolling_pair(plan, gradients)
    product_active = plan.matrix in gradients
    saved = product_active and plan.store
    bindings = ["seed = " + literal(plan.scale)]
    if not rolling:
        bindings += ["addAt values position delta = primListPoke values position (primPackedAt values position + delta)",
                     f"zero pos values = if pos == {plan.words} then values else zero (pos+1) (primListPoke values pos 0.0)"]
    if plan.matrix is not None:
        bindings.extend(factors(plan))
    if len(plan.shape) == 2:
        lines[:0] = [f"row = quot lane {plan.shape[1]}", f"column = rem lane {plan.shape[1]}"]
    if plan.recompute:
        # Retain only the reduced loss and immutable inputs across the sweep
        # boundary. Revisit a single lane at a time when forming its VJP.
        primal = "\n                     ".join(line for line in lines if not line.startswith("edge"))
        bindings.extend([f"""reduce lane total =
            if lane == {plan.size} then total
            else let {primal}
                 in reduce (lane+1) (total + v{plan.loss})""",
                         "reduced = reduce 0 0.0"])
        lines.append("nextLoss = total")
    else:
        lines.append(f"nextLoss = total + v{plan.loss}")
    initial = f"(primListAlloc {plan.words})"
    extra = "carry " if rolling else "partials " if saved else ""
    start = "0.0 " if rolling else f"(primListAlloc {plan.size}) " if saved else ""
    after = ""
    latest = "values"
    if rolling:
        previous, following = rolling
        lines.append(f"nextValues = primListPoke values lane (carry + {previous})")
        latest, after = "nextValues", following + " "
    else:
        initial = f"(zero 0 {initial})"
        for i, delta in gradients.items():
            node = plan.nodes[i]
            if node.op == "slice":
                source = node.edges[0]
                offset = f"{node.payload}+{index_for(node.shape, plan.shape)}"
            elif node.op in LEAVES:
                source, offset = i, index_for(node.shape, plan.shape)
            else:
                continue
            lines.append(f"values{i} = addAt {latest} ({plan.bases[source]}+{offset}) {delta}")
            latest = f"values{i}"
        if product_active:
            weight = gradients[plan.matrix]
            if saved:
                after = f"(primListPoke partials lane {weight}) "
            else:
                lines.append(f"contracted = contract row column {weight} 0 {latest}")
                latest = "contracted"
    finish = f"primListPoke values {plan.size} carry" if rolling else "values"
    body = "\n                     ".join(lines)
    final = f"(total * seed, {finish}" + (", partials)" if saved else ")")
    binder = "(loss, buffer, seeds)" if saved else "(loss, buffer)"
    # Helpers are emitted before the loop. Saved pullbacks consume its result after the loop.
    pulled = []
    result = product_pullback(plan, pulled) if product_active else "buffer"
    if not saved:
        bindings.extend(pulled)
    total = "reduced" if plan.recompute else "0.0"
    bindings.extend([f"""walk lane total {extra}values =
            if lane == {plan.size} then {final}
            else let {body}
                 in walk (lane+1) nextLoss {after}{latest}""",
                     f"{binder} = walk 0 {total} {start}{initial}"])
    if saved:
        bindings.extend(pulled)
    body = "\n           ".join(binding.replace("\n", "\n     ") for binding in bindings)
    return f"""gradient :: {signature}
gradient {' '.join(args)} =
  if not ({" && ".join(checks)}) then panic "gradient: invalid arguments"
  else let {body}
       in if finite loss && all finite {result} then (loss, {result}) else panic "gradient: non-finite result"
"""


def module_source(plan):
    return """module Gradient (gradient) where
import qualified Data.Vector as V
import qualified Data.Matrix as M
import Numeric.Stable (finite)

""" + definition(plan)
