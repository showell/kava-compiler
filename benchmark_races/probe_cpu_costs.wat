;; benchmark_races/probe_cpu_costs.wat: the CPU probes probe_cpu_costs.shale
;; times (benchmark_races/README.md, "Studies"), built by binaryen's wasm-as.
;; Each export runs a loop of `n` passes and returns its result, so no pass
;; is dead:
;;   plain    an LCG step, a multiply and an add: the loop's own cost
;;   branchy  the same step and a branch on one of its bits, which the
;;            predictor can't learn
;;   div32    an i32 unsigned divide by a divisor the wasm doesn't carry as
;;            a constant (the argument `d`)
;;   div64    the same on i64s
(module
  (func (export "div64") (param $n i32) (param $d i64) (result i64)
    (local $x i64) (local $i i32)
    (local.set $x (i64.const 0x7fffffffffffffff))
    (loop $l
      (local.set $x (i64.add (i64.div_u (local.get $x) (local.get $d)) (i64.const 0x6000000000000000)))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $l (i32.lt_u (local.get $i) (local.get $n))))
    (local.get $x))
  (func (export "div32") (param $n i32) (param $d i32) (result i32)
    (local $x i32) (local $i i32)
    (local.set $x (i32.const 0x7fffffff))
    (loop $l
      (local.set $x (i32.add (i32.div_u (local.get $x) (local.get $d)) (i32.const 0x60000000)))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $l (i32.lt_u (local.get $i) (local.get $n))))
    (local.get $x))
  (func (export "branchy") (param $n i32) (result i32)
    (local $s i32) (local $i i32) (local $acc i32)
    (local.set $s (i32.const 12345))
    (loop $l
      (local.set $s (i32.add (i32.mul (local.get $s) (i32.const 1103515245)) (i32.const 12345)))
      (if (i32.and (i32.shr_u (local.get $s) (i32.const 16)) (i32.const 1))
        (then (local.set $acc (i32.add (local.get $acc) (i32.const 3))))
        (else (local.set $acc (i32.xor (local.get $acc) (i32.const 5)))))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $l (i32.lt_u (local.get $i) (local.get $n))))
    (local.get $acc))
  (func (export "plain") (param $n i32) (result i32)
    (local $s i32) (local $i i32)
    (loop $l
      (local.set $s (i32.add (i32.mul (local.get $s) (i32.const 1103515245)) (i32.const 12345)))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (br_if $l (i32.lt_u (local.get $i) (local.get $n))))
    (local.get $s)))
