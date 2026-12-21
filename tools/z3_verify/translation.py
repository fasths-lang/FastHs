"""Compare scalar LLVM observations and retain concrete negative controls."""
from dataclasses import dataclass
import re

import z3
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor


@dataclass
class Outcome:
    returned: object
    value: object
    cut: object
    panics: dict
    executor: SymbolicExecutor

    def panic(self, message):
        return self.panics.get(message, z3.BoolVal(False))

    def complete(self):
        return z3.And(z3.Not(self.cut), z3.PbEq([(flag, 1) for flag in
                      [self.returned, *self.panics.values()]], 1))


def observe(ir, entry, args, limit=12):
    traps = []
    ex = SymbolicExecutor(parse_module(ir), max_loop_iters=limit, traps=traps)
    target = ex.find_function(entry)
    ret, params = ex.parse_sig(ex.functions[target])
    require(ret in ("i64", "i1", "float", "double") and len(params) == len(args),
            "expected scalar observation")
    for (ty, _), arg in zip(params, args):
        require((ty == "i1" and z3.is_bool(arg)) or
                (ty in ("float", "double") and z3.is_fp(arg) and
                 arg.sort() == (z3.Float32() if ty == "float" else z3.Float64())) or
                (ty in ("i8", "i64") and z3.is_bv(arg) and arg.size() == int(ty[1:])),
                "invalid scalar argument")
    ok, value, cut, _ = ex.call(target, args)
    panics = {}
    for path, line in traps:
        if z3.is_false(path):
            continue
        match = re.fullmatch(r"(?:tail )?call void @fast_rt_panic\(ptr (@[\w.]+)\)", line)
        require(match is not None, "unsupported exceptional observation: "+line)
        constant = re.search(r"^"+re.escape(match[1])+r' = [^\n]*constant \[\d+ x i8\] c"([^"]*)\\00"$',
                             ir, re.M)
        require(constant is not None, "missing panic literal")
        key = constant[1]
        panics[key] = z3.Or(panics.get(key, False), path)
    return Outcome(ok, value, cut, panics, ex)


def equivalent(a, b):
    """A cut or missing outcome cannot discharge a return or trap obligation."""
    require(a.value.sort() == b.value.sort(), "return types differ")
    # SMT equality on FP sorts distinguishes signed zeros and identifies
    # all NaNs. The CLI excludes operations observing NaN payload bits.
    return z3.And(a.complete(), b.complete(), a.returned == b.returned,
                  z3.Implies(a.returned, a.value == b.value),
                  *(a.panic(k) == b.panic(k) for k in sorted(a.panics.keys() | b.panics.keys())))


def mutate_result(ir, entry):
    ex = SymbolicExecutor(parse_module(ir))
    fn = ex.functions[ex.find_function(entry)]
    start = ir.index(fn.header)
    end = ir.index("\n}", start)
    ty = ex.parse_sig(fn)[0]
    def flip(m):
        name = "%tv_flip_"+str(m.start())
        if ty in ("float", "double"):
            # Always observable, including +/-0, infinities and NaNs.
            return (f"  {name} = fcmp oeq {ty} {m[1]}, 0.0\n"
                    f"  {name}_v = select i1 {name}, {ty} 1.0, {ty} 0.0\n"
                    f"  ret {ty} {name}_v")
        return f"  {name} = xor i64 {m[1]}, 1\n  ret i64 {name}"
    body, edits = re.subn(r"^  ret "+ty+r" (.+)$", flip, ir[start:end], flags=re.M)
    require(edits > 0, "no scalar return to mutate in "+entry)
    return ir[:start]+body+ir[end:]


def bind_controls(ledger, auditor, name, before, after, entry, args, cases):
    """Run the optimized computation under a compiled, partial observer.

    Check every operand case in the value proof. Relate each side's probe
    to its own entry, with cross-side equality from the value theorem.
    Concrete args are only for finding mutant witnesses.
    """
    selector = z3.BitVec("fault_"+name, 64)
    module, fn = entry.split("_", 1)
    probe = module+"_probe_"+fn
    checks = []
    require(cases, "missing TV input cases")
    for operands, domain in cases:
        for ir in (before, after):
            direct = observe(ir, entry, operands)
            outcome = observe(ir, probe, [selector, *operands])
            require(outcome.executor.find_function(entry) in outcome.executor.visited,
                    "probe bypassed optimized entry")
            checks.append(z3.Implies(domain, z3.And(
                direct.complete(), direct.returned, outcome.complete(),
                outcome.panic("divide by zero") == (selector == 0),
                outcome.panic("arithmetic overflow") == (selector == -1),
                outcome.returned == z3.And(selector != 0, selector != -1),
                z3.Implies(outcome.returned, outcome.value == direct.value))))
    label = "TV_"+name+"_exceptions"
    scope = auditor.translations[name]["domain"]
    ledger.prove_valid("Fhs.LLVM", label, z3.And(*checks), kind="translation_validation",
                       detail=f"{probe} all i64 selectors over {scope}. Direct entry returns. "
                              "Zero traps on division, -1 on overflow, others return the direct result.")
    inputs = [selector, *args]
    left = observe(before, probe, inputs)
    controls = {}
    for kind in ("value", "trap"):
        if kind == "value":
            changed = mutate_result(after, entry)
        else:
            messages = []
            for text in ("divide by zero", "arithmetic overflow"):
                m = re.search(r'^(@[\w.]+) = [^\n]*constant \[\d+ x i8\] c"'+text+r'\\00"$', after, re.M)
                require(m is not None, "missing compiled trap "+text)
                messages.append(m[1])
            changed = after.replace(f"@fast_rt_panic(ptr {messages[0]})", f"@fast_rt_panic(ptr {messages[1]})")
        require(changed != after, "ineffective TV control")
        key = f"TV_mutant_{name}_{kind}"
        auditor.record_ir(key, changed, verify_ir_safety(changed, require_main=True))
        bad = observe(changed, probe, inputs)
        witness = z3.And(left.returned, bad.returned, left.value != bad.value) if kind == "value" else z3.And(
            left.panic("divide by zero"), bad.panic("arithmetic overflow"))
        ledger.prove_sat("Fhs.LLVM", key, z3.And(left.complete(), bad.complete(),
                         z3.Not(equivalent(left, bad)), witness), detail=probe)
        controls[kind] = ledger.records[-1]
    auditor.bind_translation_controls(name, probe, label, controls)
