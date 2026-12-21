/* Windows test runtime only. The fixture's FastHs functions live in LLVM's
   in-memory execution engine and are never linked into this DLL. */
#include <stdint.h>

__declspec(dllexport) int (*test_entry)(int, char **);
__declspec(dllexport) int32_t (*test_triple)(int32_t);

int fast_main(int argc, char **argv) { return test_entry(argc, argv); }
int32_t hs_triple(int32_t x) { return test_triple(x); }
