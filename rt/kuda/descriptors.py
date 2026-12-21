"""Emit the KUDA CPU dispatch table from the preprocessed kernel signatures.

The restricted ABI is checked against the driver's PTX layout at module load.
Use memcpy to unpack, including for pointers, to avoid type punning in C.
"""
import re
import sys

kernels = re.findall(r"KUDA_ENTRY void (\w+)\s*\(([^)]*)\)", sys.stdin.read())
if not kernels:
    raise ValueError("no KUDA kernels found")
entries = []
for name, signature in kernels:
    params = []
    sizes = []
    offset = 0
    print(f"static void invoke_{name}(const void *args) {{")
    for i, decl in enumerate(signature.split(",")):
        typ = re.sub(r"\w+$", "", decl.strip()).strip()
        size = 8 if typ.endswith("*") else {"int": 4, "float": 4}[typ]
        offset = (offset + size - 1) // size * size
        print(f"    {typ} p{i};")
        print(f"    memcpy(&p{i}, (const char *)args + {offset}, {size});")
        offset += size
        sizes.append(str(size))
        params.append(f"p{i}")
    print(f"    {name}({', '.join(params)});\n}}")
    flag = "KUDA_SIM_KERNEL_WHOLE_LAUNCH" if name in ("mm", "mm_bias_relu", "mm_micro") else "0"
    entries.append(f'    {{"{name}", {len(params)}, {{{", ".join(sizes)}}}, invoke_{name}, {flag}}},')
print("static const struct kuda_sim_kernel ops[] = {")
print(*entries, sep="\n")
print("};")
