# Native C ABI and marshaling checks

On Linux, `make test-clients` adds a separate external client test. It needs
Python, Rscript, Clang and a C++17 compiler. At O0, O1 and O2 it checks an
integer contract on the exported FastHs function, executes the resulting
program and links the same IR into a temporary shared library for ctypes,
a C++ visitor and R's `.C` interface. The checks cover borrowed buffers,
callback order, early return, empty input, 64-bit wrapping and checked
conversion to R integers. The shared library has no native stack certificate.

### Synchronous visits

The second half of `make test-clients` runs `python3 -B qa/abi/visit.py`.
The [public header](../../examples/interop/visit.h) accompanies
[Visit.hs](../../examples/interop/Visit.hs). C, C++, ctypes and R call
`fhs_visit64`. FastHs calls the supplied function with each signed 64-bit
`3*x+1` (wrapping) and the same opaque context. Both pointers and the
callback must stay live until return. The caller owns the input and must
provide at least count readable elements. The function stores no pointer
for later use. A null buffer is allowed for zero elements. An invalid
count, a missing callback or a null nonempty buffer returns -1. A callback
status other than 0 stops the visit immediately and is returned unchanged.
Reserve -1 if the caller needs to distinguish failures.

The C++ and Python examples convert exceptions to status codes before
crossing the C boundary. The R adapter copies nonmissing R integers into
temporary 64-bit storage. The callback runs on the calling R thread,
receives an exactly representable double and returns one nonmissing R
integer. Callback errors and invalid results map to 42. The R test includes
a nested visit. Run the same Python driver with MSVC tools and Clang on
Windows for C, C++ and Python. The R adapter currently targets Linux.
These temporary libraries are linked separately from the native program.

From the repository root, build FastHs and run
`python3 qa/abi/check.py --report build/qa/abi.json`. Set `FHS` and `CLANG`
to select a compiler and native toolchain. Missing tools, unsupported hosts,
compiler diagnostics, unexpected exits, and incomplete coverage fail the gate.

The probe compares the declarations and definitions emitted by FastHs with
Clang's independent C lowering on the same host. It then runs linked native
calls at all three optimization levels. Coverage includes signed and unsigned
narrow values, nested newtypes and aliases, recursive type rejection,
dynamic calls, floats, doubles, integer register spills, a
borrowed two-element array and callbacks into FastHs. The contract in
`probes.json` describes these test fixtures only. No production foreign
function is approved by this suite. Host-dependent C aliases such as
`CLong` and `CWchar` are outside the fixed-width probe.

`Probe.hs` uses `IO` for C calls and `Effect [Foreign]` for dynamic invocation.
The address and invocation share one function so the stack checker can
identify the target at all three optimization levels.

`Marshal.hs` runs with the trusted runtime. A private copy of
`Foreign.Marshal.Buffer` passes the original arguments through an observer
at the single resize copy site. The observer checks the source and length
before the original `primCopyMem` call. Its C implementation is an ordinary
link input subject to the stack gate. A negative control at the same site
deliberately expects 7 bytes for a valid 8-byte copy.
The gate requires the exact diagnostic and exit status 1. The other cases
cover growth, shrinkage, null/empty buffers, alignment, overflow and region
capacity boundaries.

A marshaled allocation stores its original logical size immediately before
the payload. It reserves an additional 8 bytes by default, or one alignment
unit for over-aligned data, before final region rounding. Alignment must be
a positive power of two. Resizing requires null or a live unmodified
allocation base from this allocator. Callers remain responsible for valid
`Storable` definitions, pointer provenance, readable and writable extents,
and region lifetime. Raw or interior pointers cannot be validated from the
size word. These low-level APIs remain outside the safe compiler profile.
