"""Instrument unoptimized FastHs LLVM text, paired with -DFAST_RT_TRACK.

Count the successful LLVM bump, not the entry to fh_alloc. The C fallback
already records itself. Reject unexpected cursor users instead of silently
producing incomplete measurements.
"""
import re


HOOK = "  call void @fast_rt_track_inline(ptr %p, i64 %size)"


def instrument(ir: str, sanitizer: str = "none") -> str:
    if sanitizer not in ("none", "address", "memory"):
        raise ValueError(f"unsupported instrumentation {sanitizer}")
    store = "  store ptr %next, ptr @fast_rt_cur_ptr"
    users = [line for line in ir.splitlines() if "@fast_rt_cur_ptr" in line]
    if users != ["@fast_rt_cur_ptr = external global ptr",
                 "  %p = load ptr, ptr @fast_rt_cur_ptr", store]:
        raise ValueError("unrecognized FastHs allocation cursor accesses")
    alloc = re.search(r"^define internal ptr @fh_alloc\(i64 %size\) alwaysinline \{\n"
                      r"(?P<body>.*?)^\}", ir, re.S | re.M)
    if (not alloc or store not in alloc["body"] or "@fast_rt_track_inline" in ir or
            alloc["body"].count("call ptr @fast_rt_alloc(i64 %size)") != 1):
        raise ValueError("unrecognized FastHs allocator")
    ir = ir.replace(store, store + "\n" + HOOK)
    ir += "\ndeclare void @fast_rt_track_inline(ptr, i64)\n"
    if sanitizer != "none":
        # Clang's -fsanitize alone does not mark pre-existing IR definitions.
        ir, count = re.subn(r"^(define .*)\{$", rf"\1sanitize_{sanitizer} {{", ir, flags=re.M)
        if not count or count != len(re.findall(r"^\s*define\b", ir, re.M)):
            raise ValueError("incomplete LLVM sanitizer attribute coverage")
    return ir
