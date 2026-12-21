"""Finite Linux process model for FastHs integer I/O and the native FP contract."""
from collections import deque
from dataclasses import dataclass


class OutsideModel(ValueError):
    pass


@dataclass(frozen=True)
class Environment:
    machine: str
    rounding: str
    gradual: bool
    masked: bool
    stack_bytes: int
    thread_count: int = 1

    def check(self, need):
        if self.machine not in {"x86_64","aarch64"}:
            raise OutsideModel("unmodelled floating-point register file")
        if self.rounding != "nearest-even" or not self.gradual or not self.masked:
            raise OutsideModel("unreviewed floating-point environment")
        if self.thread_count != 1:
            raise OutsideModel("entry requires exclusive runtime ownership")
        if need < 0 or self.stack_bytes < need:
            raise OutsideModel("insufficient stack")


class Process:
    """User supplies read/write completion schedules, including short transfers."""
    def __init__(self,stdin=b"",reads=(),writes=()):
        self.stdin = stdin
        self.pos = 0
        self.buffer = deque()
        self.reads, self.writes = deque(reads), deque(writes)
        self.out = {1:bytearray(),2:bytearray()}
        self.exit_code = None
        self.trace = []

    def syscall(self,name,fd,size,script):
        if self.exit_code is not None:
            raise OutsideModel("system call after exit")
        while True:
            count = script.popleft() if script else size
            if type(count) is not int or count < -2:
                raise OutsideModel("unknown kernel completion")
            # -1 models EINTR, -2 models a terminal error such as EIO.
            done = min(size,count)
            self.trace.append((name,fd,size,done))
            if done != -1:
                return done

    def next_byte(self):
        if self.exit_code is not None:
            raise OutsideModel("input after exit")
        if not self.buffer:
            n = self.syscall("read",0,min(8192,len(self.stdin)-self.pos),self.reads)
            if n <= 0:
                return None
            self.buffer.extend(self.stdin[self.pos:self.pos+n])
            self.pos += n
        return self.buffer.popleft()

    def read_int(self):
        c = self.next_byte()
        while c is not None and c in b" \t\r\n\v\f":
            c = self.next_byte()
        negative = c == ord("-")
        if negative or c == ord("+"):
            c = self.next_byte()
        if c is None or not 48 <= c <= 57:
            self.panic(b"readInt: no integer on stdin")
            return None
        u = 0
        while c is not None and 48 <= c <= 57:
            u = (u*10+c-48) & ((1<<64)-1)
            c = self.next_byte()
        if c is not None:
            self.buffer.appendleft(c)
        return (((-u if negative else u)+(1<<63)) % (1<<64)) - (1<<63)

    def write_all(self,fd,data):
        if self.exit_code is not None:
            raise OutsideModel("output after exit")
        if fd not in (1,2):
            raise OutsideModel("not a standard output descriptor")
        while data:
            sent = self.syscall("write",fd,len(data),self.writes)
            if sent <= 0:
                break
            self.out[fd].extend(data[:sent])
            data = data[sent:]

    def print_int(self,n):
        if not -(1<<63) <= n < 1<<63:
            raise OutsideModel("not a signed 64-bit integer")
        # One newline-terminated emission in line-buffered mode.
        self.write_all(1,(str(n)+"\n").encode("ascii"))

    def panic(self,message):
        self.write_all(2,message)
        self.write_all(2,b"\n")
        self.exit(1)

    def exit(self,n):
        if self.exit_code is not None:
            raise OutsideModel("repeated exit")
        self.exit_code = n & 255
        self.trace.append(("exit",self.exit_code))

    def observation(self):
        if self.exit_code is None:
            raise OutsideModel("missing exit")
        return (self.exit_code,bytes(self.out[1]),bytes(self.out[2]))
