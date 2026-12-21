"""Recognize the FastHs bounded recursion protocol, independently of MIR.

Only internal functions may receive a budget. Their old ABI is a noinline
wrapper which seeds the counter. Every other use of a guarded symbol must
be a direct call with the predecessor of the caller's immutable SSA value.
"""
import re

import z3

from ir import NAME
from proof import require


RESULT = r"(?:\{ ptr, i64 \}|\S+)"
WORKER = re.compile(rf"define internal ((?:fastcc )?)({RESULT}) @({NAME})\.recur"
                    r"\(i32 %rec.left(?:, (.*))?\) noinline nounwind \{")
USE = re.compile(rf"@({NAME}\.recur)(?![-a-zA-Z0-9_.$])")
CALL = re.compile(rf"(?:%{NAME} = )?(?:tail )?call (?:fastcc )?{RESULT} @({NAME}\.recur)"
                  r"\(i32 (%rec.next|\d+)(?:, .*)?\)")
GUARD = ["%rec.empty = icmp eq i32 %rec.left, 0",
         "br i1 %rec.empty, label %rec.stop, label %rec.body"]
STOP = ["call void @fast_rt_panic(ptr @.rec.limit)", "unreachable"]
DECREMENT = "%rec.next = sub i32 %rec.left, 1"


def parse_limit(options):
    if not options:
        return None
    require(len(options) == 1 and re.fullmatch(r"[1-9][0-9]{0,4}", options[0])
            and int(options[0]) < 25600, "expected one --recursion-limit=1..25599")
    return int(options[0])


def check_worker(fun, program, limit):
    match = WORKER.fullmatch(fun.header)
    require(match, "invalid guarded recursion signature in " + fun.name)
    cc, result, wrapper, params = match.groups()
    params = params or ""
    entry = fun.blocks.get("entry", [])
    require(fun.start == "entry" and entry[-2:] == GUARD and
            all(re.fullmatch(rf"%{NAME} = alloca .+", s) for s in entry[:-2]) and
            fun.blocks.get("rec.stop") == STOP and
            fun.blocks.get("rec.body", [])[:1] == [DECREMENT],
            "invalid recursion guard in " + fun.name)

    # Only the original entry is allowed to reset this SCC's budget. Match
    # the complete forwarding ABI, including out pointers, and its return.
    args = ", " + params.replace("ptr noalias ", "ptr ") if params else ""
    call = f"tail call {cc}{result} @{fun.name}(i32 {limit}{args})"
    lines = ([call, "ret void"] if result == "void" else
             ["%rec.result = " + call, f"ret {result} %rec.result"])
    require(wrapper in program and
            program[wrapper].header == f"define internal {cc}{result} @{wrapper}({params}) noinline nounwind {{" and
            program[wrapper].blocks == {"entry": lines},
            "invalid recursion entry in " + wrapper)


def inspect_ir(proof, program, text, limit):
    """Return the only edges eligible for a decreasing-rank certificate."""
    workers = {name for name in program if name.endswith(".recur")}
    if not workers:
        return {}
    require(limit is not None and 1 <= limit < 25600, "missing recursion limit")
    guarded = {name: set() for name in workers}
    references = len(workers)  # definition headers
    for name, fun in program.items():
        if name in workers:
            check_worker(fun, program, limit)
        for label, block in fun.blocks.items():
            for line in block:
                if ".recur" not in line or not USE.search(line):
                    continue
                references += 1
                call = CALL.fullmatch(line)
                require(call and call[1] in workers, "non-call use of guarded function in " + name)
                target, rank = call.groups()
                if name == target.removesuffix(".recur"):
                    require(rank == str(limit), "invalid initial recursion budget")
                else:
                    require(name in workers and rank == "%rec.next" and label not in ("entry", "rec.stop"),
                            "recursive edge does not decrease in " + name)
                    guarded[name].add(target)
    # Bytes of constant strings can contain the spelling of an LLVM symbol.
    unquoted = re.sub(r'c"[^"\n]*"', '', text)
    require(len(USE.findall(unquoted)) == references, "guarded function address escapes direct calls")
    rank = z3.BitVec("recursion_rank", 32)
    proof.check("native recursion strict descent",
                z3.And(z3.ULE(rank, limit), rank != 0,
                       z3.Or(z3.UGE(rank - 1, rank), z3.UGT(rank - 1, limit))))
    return guarded
