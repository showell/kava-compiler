/* Callgrind's client requests for test/growth_counted.ml: counting starts
   at growth_counting_start and stops at growth_counting_stop, which dumps
   the count under its label, so one run under
   valgrind --tool=callgrind --instr-atstart=no --collect-atstart=no
   counts each workload alone, and builds the inputs uninstrumented. Off
   valgrind (or without its header), both do nothing.

   The collector's own work is not counted: its minor collections and
   major slices run when the heap's thresholds are crossed, not in step
   with a workload's size, so counted they made the quadratic term lumpy
   (x86:integer_body read 339, 439.7 and -241.9 by the probes before it;
   its do_some_marking alone added 105 a pair of statements at N = 200).
   OCaml's GC timing hooks turn collection off from a collection's start
   to its end while a workload is counted. Allocation itself (the inline
   bump, caml_alloc_shr for a large block) stays counted, and words, which
   test/ holds, see allocation. */

#include <caml/mlvalues.h>
#include <caml/misc.h>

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

/* Whether a workload is being counted, and how deep in the collector's
   work the run is (a hook pair may nest), so collection is turned off at
   the outermost start and back on at its end. */
static int counting = 0;
static int collecting_depth = 0;

static void collection_begins(void) {
  if (counting && collecting_depth++ == 0) CALLGRIND_TOGGLE_COLLECT;
}

static void collection_ends(void) {
  if (counting && --collecting_depth == 0) CALLGRIND_TOGGLE_COLLECT;
}
#endif

value growth_counting_start(value unit) {
  (void)unit;
#ifdef HAVE_CALLGRIND
  if (!instrumented) {
    CALLGRIND_START_INSTRUMENTATION;
    instrumented = 1;
  }
  caml_minor_gc_begin_hook = collection_begins;
  caml_minor_gc_end_hook = collection_ends;
  caml_major_slice_begin_hook = collection_begins;
  caml_major_slice_end_hook = collection_ends;
  collecting_depth = 0;
  CALLGRIND_ZERO_STATS;
  CALLGRIND_TOGGLE_COLLECT;
  counting = 1;
#endif
  return Val_unit;
}

/* [keep] leaves instrumentation on for the next workload, whose input is
   cheap to build (a JavaScript probe's text). */
value growth_counting_stop(value label, value keep) {
#ifdef HAVE_CALLGRIND
  counting = 0;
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
