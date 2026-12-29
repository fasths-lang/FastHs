"""Native target selection and linked Mach-O / PE evidence.

Use the final instruction addresses, including statics, and resolve imports
by stub or import slot. A printed branch annotation is not proof of a target.
"""
from bisect import bisect_right
import re
import struct

from effects import Inconclusive

LINUX, MAC_ARM, WINDOWS = "linux-x64", "macos-arm64", "windows-x64"
WIN_CLOCKS = {"GetSystemTimeAsFileTime", "QueryPerformanceCounter", "QueryPerformanceFrequency"}
WIN_SOCKETS = set(("WSAStartup socket connect bind listen accept send recv setsockopt shutdown "
                   "closesocket getaddrinfo freeaddrinfo").split())
WIN_PROVIDERS = {**dict.fromkeys(WIN_CLOCKS, "kernel32.dll"),
                 **dict.fromkeys(WIN_SOCKETS, "ws2_32.dll"),
                 "BCryptGenRandom": "bcrypt.dll"}
TRIPLES = {
    LINUX: r"x86_64-.*linux-gnu",
    MAC_ARM: r"(?:arm64|aarch64)-apple-(?:darwin|macosx?)[.0-9]*",
    WINDOWS: r"x86_64-(?:pc|unknown)-windows-msvc[.0-9]*",
}
LINK = {
    LINUX: ["-Wl,--gc-sections"],
    WINDOWS: ["-fms-runtime-lib=dll", "-Wl,/nodefaultlib:libcmt", "-Xlinker", "/OPT:REF",
              "-Xlinker", "/STACK:268435456"],
    MAC_ARM: ["-Wl,-dead_strip", "-Wl,-stack_size,0x10000000"],
}


def host(system, machine):
    kind = {("Linux", "x86_64"): LINUX,
            ("Darwin", "arm64"): MAC_ARM, ("Windows", "amd64"): WINDOWS,
            ("Windows", "x86_64"): WINDOWS}.get((system, machine.lower()))
    if not kind:
        raise Inconclusive("unsupported native host: " + system + " " + machine)
    return kind


def link_options(kind, roots):
    flags = LINK[kind].copy()
    if kind == WINDOWS:
        # The PE file has no local symbols. Require the map from the same
        # link, including static functions, and forbid identical code folding.
        flags += ["-fuse-ld=lld", "-Wl,/map:image.map,/opt:noicf,/timestamp:0"]
        prefix = "-Wl,/include:"
    else:
        if kind == LINUX:
            flags += ["-Wl,--wrap=fast_main", "-Wl,-z,now"]
        prefix = "-Wl,-u," if kind == LINUX else "-Wl,-u,_"
    return flags + [prefix + name for name in sorted(roots)]


def mach(image, kind):
    """Read LC_SEGMENT_64, the executable text and LC_MAIN.stacksize."""
    if (kind != MAC_ARM or len(image) < 32 or
            struct.unpack_from("<2I4xI", image) != (0xfeedfacf, 0x100000c, 2)):
        raise Inconclusive("expected an arm64 Mach-O executable")
    count, size = struct.unpack_from("<II", image, 16)
    end = 32 + size
    pos, stack, text = 32, None, None
    total = writable = zero = 0
    for _ in range(count):
        if pos + 8 > end or end > len(image):
            raise Inconclusive("truncated Mach-O commands")
        cmd, length = struct.unpack_from("<II", image, pos)
        if length < 8 or pos + length > end:
            raise Inconclusive("invalid Mach-O command")
        if cmd == 0x80000028:  # LC_MAIN
            if length != 24 or stack is not None:
                raise Inconclusive("invalid Mach-O entry")
            stack, = struct.unpack_from("<Q", image, pos + 16)
        if cmd == 0x19:  # LC_SEGMENT_64
            if length < 72:
                raise Inconclusive("short Mach-O segment")
            name, base, size, offset, actual, _, prot, n = struct.unpack_from("<16s4Q3I", image, pos+8)
            if actual > size or offset+actual > len(image) or length != 72 + 80*n:
                raise Inconclusive("invalid Mach-O segment")
            if name.rstrip(b"\0") != b"__PAGEZERO":
                total += size
                zero += size - actual
                if prot & 2:
                    writable += size
            for i in range(n):
                section, segment, addr, length_code, start = struct.unpack_from(
                    "<16s16sQQI", image, pos+72+80*i)
                if (section.rstrip(b"\0"), segment.rstrip(b"\0")) != (b"__text", b"__TEXT"):
                    continue
                if (text or not prot & 4 or start < offset or start+length_code > offset+actual or
                        addr != base+start-offset):
                    raise Inconclusive("invalid Mach-O text")
                text = addr, image[start:start+length_code]
        pos += length
    if pos != end or not text or stack is None:
        raise Inconclusive("missing Mach-O entry or code")
    return dict(bytes=total, writable_bytes=writable, zero_fill_bytes=zero), stack, text


def pe(image):
    """Read the AMD64 PE32+ executable header and loaded sections."""
    if len(image) < 64 or image[:2] != b"MZ":
        raise Inconclusive("missing PE DOS header")
    pos, = struct.unpack_from("<I", image, 60)
    if pos+24 > len(image) or image[pos:pos+6] != b"PE\0\0\x64\x86":
        raise Inconclusive("expected an AMD64 PE image")
    count, = struct.unpack_from("<H", image, pos+6)
    size, flags = struct.unpack_from("<HH", image, pos+20)
    pos += 24
    if (size < 112 or pos+size+40*count > len(image) or image[pos:pos+2] != b"\x0b\x02"
            or not flags & 2 or flags & 0x2000):
        raise Inconclusive("invalid PE32+ executable")
    base, = struct.unpack_from("<Q", image, pos+24)
    total, headers = struct.unpack_from("<II", image, pos+56)
    stack, commit = struct.unpack_from("<QQ", image, pos+72)
    if not 0 < commit <= stack or not 0 < headers <= total:
        raise Inconclusive("invalid PE stack reservation or image size")
    text, writable, zero = None, 0, 0
    for i in range(count):
        name, length, rva, raw, start, attr = struct.unpack_from("<8sIIII12xI", image, pos+size+i*40)
        if start+raw > len(image) or rva+length > total:
            raise Inconclusive("invalid PE section")
        zero += max(0, length - raw)
        if attr & 0x80000000:
            writable += length
        if name.rstrip(b"\0") == b".text":
            if text or not attr & 0x20000000 or not 0 < length <= raw:
                raise Inconclusive("invalid PE text")
            text = base+rva, image[start:start+length]
    if not text:
        raise Inconclusive("missing PE text")
    return dict(bytes=total, writable_bytes=writable, zero_fill_bytes=zero), stack, text


def symbols(kind, listing, table, start, end, sizes):
    # The absence of a Clang record must not make a linked callback look
    # dead. Include these symbols even when the frame data is incomplete.
    def is_function(name):
        return (name in sizes or name.startswith("range.worker_") or name in
                ("worker_main", "start_worker", "sha2_arm", "sha2_scalar", "sha2_x86", "rewind_input"))

    entries, slots = {}, {}
    if kind == WINDOWS:
        if "__chkstk" in sizes:
            raise Inconclusive("application overrides Win64 stack probe")
        for match in re.finditer(r"^\s*[\da-fA-F]+:[\da-fA-F]+\s+(\S+)\s+([\da-fA-F]{16})\s+(.+)$",
                                 table, re.M):
            name, addr, obj = match[1], int(match[2], 16), match[3]
            if name.startswith("__imp_") and obj.strip().lower().endswith(".dll"):
                provider = WIN_PROVIDERS.get(name[6:])
                if provider and obj.strip().lower().split(":")[-1] != provider:
                    raise Inconclusive("unexpected Win64 import provider for " + name[6:])
                if addr in slots and slots[addr] != name[6:]:
                    raise Inconclusive("ambiguous PE import slot")
                slots[addr] = name[6:]
            if start <= addr < end and (is_function(name) or name == "__chkstk"):
                if addr in entries:
                    raise Inconclusive("ambiguous PE function at " + hex(addr))
                entries[addr] = name
    elif kind == MAC_ARM:
        for match in re.finditer(r"^([\da-fA-F]+) <_([^>]+)>:$", listing, re.M):
            addr, name = int(match[1], 16), match[2]
            if is_function(name):
                if addr in entries:
                    raise Inconclusive("ambiguous Mach-O function at " + hex(addr))
                entries[addr] = name
        stubs = False
        for line in table.splitlines():
            if line.startswith("Indirect symbols for "):
                stubs = "(__TEXT,__stubs)" in line
            m = re.fullmatch(r"\s*(0x[\da-fA-F]+)\s+\d+\s+_(\S+)\s*", line)
            if stubs and m:
                addr = int(m[1], 16)
                if start <= addr < end or (addr in slots and slots[addr] != m[2]):
                    raise Inconclusive("ambiguous Mach-O import stub at " + hex(addr))
                slots[addr] = m[2]
    else:
        raise Inconclusive("expected an Apple Silicon or Win64 image")
    missing = set(entries.values()) - sizes.keys() - {"__chkstk"}
    if missing:
        raise Inconclusive("missing linked callback frame: " + min(missing))
    if len(entries) != len(set(entries.values())) or not entries:
        raise Inconclusive("missing or ambiguous native function map")
    return entries, slots


def instructions(listing, text, arm, entries):
    """Check disassembly coverage and the raw bytes against the same image."""
    base, code = text
    offset = 0
    starts = sorted(entries)
    for line in listing.splitlines():
        m = re.fullmatch(r"\s*([\da-fA-F]+):\s+((?:[\da-fA-F]{2} )*[\da-fA-F]{2}|[\da-fA-F]{8})\s+(.+)", line)
        if not m:
            continue
        addr, data, ins = int(m[1], 16), bytes.fromhex(m[2]), m[3].strip()
        if arm and " " not in m[2]:
            data = data[::-1]
        if (addr != base+offset or code[offset:offset+len(data)] != data
                or (arm and len(data) != 4)):
            raise Inconclusive("disassembly does not match linked text at " + hex(addr))
        # LLVM may decode the last zero byte of alignment padding with
        # bytes from the next x86 symbol and then restart at that symbol.
        # Preserve the padding as an invalid instruction if reachable.
        index = bisect_right(starts, addr)
        if index < len(starts) and addr + len(data) > starts[index]:
            prefix = data[:starts[index] - addr]
            if arm or any(prefix):
                raise Inconclusive("instruction straddles native function boundary")
            data, ins = prefix, "<alignment-padding>"
        offset += len(data)
        yield addr, data, ins
    if offset != len(code):
        raise Inconclusive("incomplete disassembly of linked text")


def decode(kind, listing, table, text, sizes):
    """Normalize linked branch destinations for the common CFG walker."""
    arm = kind == MAC_ARM
    start, code = text
    entries, slots = symbols(kind, listing, table, start, start+len(code), sizes)
    imports = {}
    if kind == WINDOWS:
        # Direct calls may reach a linker thunk instead of calling the IAT.
        for addr, data, _ in instructions(listing, text, arm, entries):
            if data[:2] == b"\xff\x25" and len(data) == 6:
                slot = addr+6+int.from_bytes(data[2:], "little", signed=True)
                if slot in slots:
                    imports[addr] = slots[slot]
    else:
        imports = slots
    functions, current = {}, None
    for addr, data, ins in instructions(listing, text, arm, entries):
        if addr in entries:
            current = functions[entries[addr]] = []
        if current is None:
            continue
        parts = ins.split(";" if arm else "#", 1)[0].split(None, 1)
        op = parts[0]
        args = parts[1].strip() if len(parts) == 2 else ""
        if arm:
            if op == "udf" and args in ("#0", "#0x0"):
                if data != bytes(4):
                    raise Inconclusive("nonzero encoding for arm64 udf #0 at " + hex(addr))
                args = "#0x0"
            elif op in ("bl", "blr", "b", "br"):
                op = "call" if op in ("bl", "blr") else "jmp"
            elif op.startswith("b.") or op in ("cbz", "cbnz", "tbz", "tbnz"):
                # Both successors are always explored.
                op, args = "jne", args.rsplit(",", 1)[-1].strip()
        else:
            args = re.sub(r"\b(\w+ ptr) ", lambda m: m[0].upper(), args)
            args = re.sub(r"\s*([,+-])\s*", r"\1", args)
        if op in ("call", "xbegin") or op.startswith("j"):
            direct = re.fullmatch(r"0x([\da-fA-F]+)(?:\s*<.*>)?", args)
            if direct:
                target = int(direct[1], 16)
                name = imports[target] + "@plt" if target in imports else entries.get(target, "?")
                args = f"{target:x} <{name}>"
            elif kind == WINDOWS and data[:2] in (b"\xff\x15", b"\xff\x25") and len(data) == 6:
                slot = addr+6+int.from_bytes(data[2:], "little", signed=True)
                # The CRT also has indirect calls unrelated to application
                # code. Mark unknown slots so that the CFG walker rejects
                # any such transfer reachable from a verified entry.
                name = slots[slot] + "@plt" if slot in slots else "unknown PE import"
                args = f"{slot:x} <{name}>"
        ins = (op + " " + args).strip()
        # Some LLVM versions print the atomic prefix on its own line.
        if not arm and current and current[-1][1] == "lock":
            current[-1] = current[-1][0], "lock " + ins
        else:
            current.append((addr, ins))
    return functions
