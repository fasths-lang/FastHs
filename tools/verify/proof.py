"""Fail-closed Z3 queries. Only a completed UNSAT check discharges a property."""

import hashlib
import z3


class Refused(Exception):
    def __init__(self, status, reason, **details):
        super().__init__(reason)
        self.details = dict(status=status, reason=reason, **details)


def require(ok, reason):
    if not ok:
        raise Refused("unsupported", reason)


def concrete(model, term):
    value = model.eval(term, model_completion=True)
    if z3.is_bool(value):
        return z3.is_true(value)
    return value.as_signed_long()


class Proof:
    def __init__(self, report, timeout):
        self.timeout = timeout
        self.queries = report["queries"] = []
        report.update(z3=z3.get_version_string(), timeout_ms=timeout)

    def check(self, name, condition, *, entry=None, inputs=None, actual=None, witness=False):
        solver = z3.SolverFor("QF_BV")
        solver.set(timeout=self.timeout)
        solver.add(condition)
        result = solver.check()
        query = dict(property=name, result=str(result),
                     sha256=hashlib.sha256(solver.sexpr().encode()).hexdigest())
        if entry is not None:
            query["entry"] = entry
        self.queries.append(query)
        if result == z3.unknown:
            reason = solver.reason_unknown()
            status = "timeout" if "timeout" in reason.lower() else "unknown"
            raise Refused(status, reason, **query)
        if witness:
            if result != z3.sat:
                raise Refused("invalid_precondition", "empty input domain", **query)
            return
        if result == z3.unsat:
            return
        if result != z3.sat:
            raise Refused("tool_error", "unexpected solver result", **query)
        model = solver.model()
        details = dict(query, inputs={k: concrete(model, v) for k, v in (inputs or {}).items()},
                       replayed=False)
        if actual is not None:
            details["actual"] = concrete(model, actual)
        raise Refused("counterexample", "Z3 found a violation of " + name, **details)
