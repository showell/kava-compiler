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

#ifdef HAVE_CALLGRIND
/* Whether instrumentation is on: turning it on or off flushes callgrind's
   translations, about a quarter second each time, so a run of workloads
   with little to build between them keeps it on. */
static int instrumented = 0;
#endif

value growth_counting_start(value unit) {
  (void)unit;
#ifdef HAVE_CALLGRIND
  if (!instrumented) {
    CALLGRIND_START_INSTRUMENTATION;
    instrumented = 1;
  }
  CALLGRIND_ZERO_STATS;
  CALLGRIND_TOGGLE_COLLECT;
#endif
  return Val_unit;
}

/* [keep] leaves instrumentation on for the next workload, whose input is
   cheap to build (a JavaScript probe's text). */
value growth_counting_stop(value label, value keep) {
#ifdef HAVE_CALLGRIND
  CALLGRIND_TOGGLE_COLLECT;
  CALLGRIND_DUMP_STATS_AT(String_val(label));
  if (!Bool_val(keep)) {
    CALLGRIND_STOP_INSTRUMENTATION;
    instrumented = 0;
  }
#else
  (void)label;
  (void)keep;
#endif
  return Val_unit;
}
