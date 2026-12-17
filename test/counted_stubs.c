/* Callgrind's client requests for test/growth_counted.ml: counting starts
   at growth_counting_start and stops at growth_counting_stop, which dumps
   the count under its label, so one run under
   valgrind --tool=callgrind --instr-atstart=no --collect-atstart=no
   counts each workload alone, and builds the inputs uninstrumented. Off
   valgrind (or without its header), both do nothing. */

#include <caml/mlvalues.h>

#if defined(__has_include)
#if __has_include(<valgrind/callgrind.h>)
#include <valgrind/callgrind.h>
#define HAVE_CALLGRIND 1
#endif
#endif

value growth_counting_start(value unit) {
  (void)unit;
#ifdef HAVE_CALLGRIND
  CALLGRIND_START_INSTRUMENTATION;
  CALLGRIND_ZERO_STATS;
  CALLGRIND_TOGGLE_COLLECT;
#endif
  return Val_unit;
}

value growth_counting_stop(value label) {
#ifdef HAVE_CALLGRIND
  CALLGRIND_TOGGLE_COLLECT;
  CALLGRIND_DUMP_STATS_AT(String_val(label));
  CALLGRIND_STOP_INSTRUMENTATION;
#else
  (void)label;
#endif
  return Val_unit;
}
