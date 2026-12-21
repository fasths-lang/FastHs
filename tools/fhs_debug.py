"""FastHs MIR debug adapter (DAP on stdio) and wall-clock sampling profiler."""
import argparse
from collections import Counter
from hashlib import sha256
import json
from pathlib import Path
import sys
from threading import Event, Lock, Thread
import time

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "qa"))
from mir_model import Machine, Limit, Packed


def executable(nodes):
    for line, _, yes, no in nodes:
        yield line
        for branch in (yes.values() if isinstance(yes, dict) else (yes, no)):
            if branch:
                yield from executable(branch)


class DebugMachine(Machine):
    def __init__(self, path, inputs, fuel, trace=None):
        self.path = Path(path).resolve(strict=True)
        if self.path.suffix != ".mir":
            raise ValueError("Open a saved FastHs .mir dump")
        raw = self.path.read_bytes()
        self.digest = sha256(raw).hexdigest()
        super().__init__(raw.decode("utf-8"), inputs, fuel, trace=trace)
        self.check()
        self.lines = {pc for _, _, body in self.functions.values() for pc in executable(body)}
        self.stack = []

    def frame(self, name, args):
        self.stack.append(None)
        try:
            return (yield from super().frame(name, args))
        finally:
            self.stack.pop()


def profile(machine, interval):
    """Sample an independently running interpreter. Never backfill missed ticks."""
    if interval <= 0:
        raise ValueError("interval must be positive")
    samples = []
    done = Event()
    start = time.perf_counter_ns()

    def sample():
        while not done.wait(interval/1000):
            location = machine.location
            if location:
                samples.append([time.perf_counter_ns()-start, *location])

    sampler = Thread(target=sample, daemon=True)
    sampler.start()
    try:
        result = machine.run()
    finally:
        done.set()
        sampler.join()
    counts = Counter(name for _, name, _ in samples)
    return dict(mode="MIR wall clock", interval_ms=interval, mir_sha256=machine.digest,
                elapsed_ns=time.perf_counter_ns()-start, samples=samples,
                functions=counts.most_common(), result=result)


def display(value):
    if isinstance(value, Packed):
        return f"packed[{value.length}]"
    if value is None or isinstance(value, (int, float, bool, bytes)):
        return repr(value[:120] if isinstance(value, bytes) else value)
    return type(value).__name__


class Adapter:
    def __init__(self):
        self.seq = 0
        self.lock = Lock()
        self.machine = self.worker = None
        self.points = set()
        self.resume = Event()
        self.closed = self.paused = False
        self.mode = ""
        self.depth = 0

    def send(self, **message):
        with self.lock:
            self.seq += 1
            data = json.dumps(dict(seq=self.seq, **message)).encode("utf-8")
            sys.stdout.buffer.write(f"Content-Length: {len(data)}\r\n\r\n".encode()+data)
            sys.stdout.buffer.flush()

    def event(self, name, **body):
        self.send(type="event", event=name, body=body)

    def trace(self, name, line, env, machine):
        if self.closed:
            raise Limit("disconnected")
        machine.stack[-1] = (name, line, env)
        reason = "breakpoint" if line in self.points else None
        if not reason and (self.mode in ("entry", "pause", "stepIn") or
                           self.mode == "next" and len(machine.stack) <= self.depth or
                           self.mode == "stepOut" and len(machine.stack) < self.depth):
            reason = self.mode if self.mode in ("entry", "pause") else "step"
        if reason:
            self.resume.clear()
            self.paused = True
            self.event("stopped", reason=reason, threadId=1, allThreadsStopped=True)
            self.resume.wait()
            if self.closed:
                raise Limit("disconnected")

    def execute(self):
        try:
            result = self.machine.run()
            if self.closed:
                return
            for stream in ("stdout", "stderr"):
                if result[stream]:
                    self.event("output", category=stream, output=result[stream])
            if result["exit_code"] is None:
                self.event("output", category="stderr", output=result["status"]+": "+result["reason"]+"\n")
            self.event("exited", exitCode=result["exit_code"] if result["exit_code"] is not None else 1)
        except Exception as error:
            self.event("output", category="stderr", output=str(error)+"\n")
            self.event("exited", exitCode=1)
        finally:
            if not self.closed:
                self.event("terminated")

    def request(self, message):
        cmd, args = message["command"], message.get("arguments", {})
        def reply(success=True, **values):
            self.send(type="response", request_seq=message["seq"], command=cmd, success=success, **values)
        try:
            if cmd == "initialize":
                reply(body=dict(supportsConfigurationDoneRequest=True, supportsTerminateRequest=True))
                return
            if cmd in ("disconnect", "terminate"):
                self.closed = True
                self.resume.set()
                reply()
                return
            if cmd == "launch":
                if self.machine:
                    raise ValueError("session already started")
                self.machine = DebugMachine(args["program"], args.get("inputs", []),
                                            args.get("fuel", 1000000), self.trace)
                self.mode = "entry" if args.get("stopOnEntry") else ""
                reply()
                self.event("initialized")
                return
            if not self.machine:
                raise ValueError("launch a MIR dump first")
            m = self.machine
            source = dict(name=m.path.name, path=str(m.path))
            if cmd == "setBreakpoints":
                same = Path(args["source"]["path"]).resolve() == m.path
                requested = args.get("breakpoints", [])
                if same:
                    self.points = {b["line"] for b in requested if b["line"] in m.lines}
                reply(body=dict(breakpoints=[dict(line=b["line"], verified=same and b["line"] in self.points)
                                             for b in requested]))
            elif cmd == "setExceptionBreakpoints":
                reply(body=dict(breakpoints=[]))
            elif cmd == "configurationDone" and self.worker is None:
                self.worker = Thread(target=self.execute, daemon=True)
                reply()
                self.worker.start()
            elif cmd == "threads":
                reply(body=dict(threads=[dict(id=1, name="FastHs MIR")]))
            elif cmd == "pause" and self.worker and not self.paused:
                self.mode = "pause"
                reply()
            elif self.paused and cmd == "stackTrace":
                frames = [dict(id=i, name=name, line=line, column=1, source=source)
                          for i, (name, line, _) in enumerate(reversed(m.stack), 1)]
                reply(body=dict(stackFrames=frames, totalFrames=len(frames)))
            elif self.paused and cmd in ("scopes", "variables"):
                index = args["frameId" if cmd == "scopes" else "variablesReference"]
                if not 1 <= index <= len(m.stack):
                    raise ValueError("unknown frame")
                if cmd == "scopes":
                    reply(body=dict(scopes=[dict(name="Locals", variablesReference=index, expensive=False)]))
                else:
                    reply(body=dict(variables=[dict(name=k, value=display(v), variablesReference=0)
                                               for k, v in sorted(m.stack[-index][2].items())]))
            elif self.paused and cmd in ("continue", "stepIn", "stepOut", "next"):
                self.paused = False
                self.mode, self.depth = cmd, len(m.stack)
                reply(body=dict(allThreadsContinued=True))
                self.resume.set()
            else:
                raise ValueError("unsupported request or execution state")
        except (OSError, KeyError, ValueError, TypeError) as exc:
            reply(False, message=str(exc))

    def serve(self):
        reader = sys.stdin.buffer
        try:
            while not self.closed:
                headers = {}
                while True:
                    line = reader.readline()
                    if not line:
                        return
                    if not line.strip():
                        break
                    key, value = line.decode("ascii").split(":", 1)
                    headers[key.lower()] = value.strip()
                self.request(json.loads(reader.read(int(headers["content-length"]))))
        finally:
            self.closed = True
            self.resume.set()
            if self.worker:
                self.worker.join(timeout=2)


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--profile", type=Path)
    p.add_argument("--interval-ms", type=float, default=2)
    p.add_argument("--fuel", type=int, default=10000000)
    p.add_argument("inputs", type=int, nargs="*")
    opts = p.parse_args()
    if opts.profile is None:
        Adapter().serve()
    else:
        data = profile(DebugMachine(opts.profile, opts.inputs, opts.fuel), opts.interval_ms)
        print(json.dumps(data, ensure_ascii=True, allow_nan=False))
        sys.exit(1 if data["result"]["exit_code"] != 0 else 0 if data["samples"] else 2)
