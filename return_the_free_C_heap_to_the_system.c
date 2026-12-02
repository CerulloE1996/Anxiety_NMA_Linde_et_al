//
// ---- The free memory glibc keeps in the C heap after a fit, handed back to the system (malloc_trim) --------------------
//
#include <malloc.h>
#include <Rinternals.h>

SEXP return_the_free_C_heap_to_the_system(void) {

      return ScalarInteger(malloc_trim(0));

}
