open! Core

(** Small, portable, deterministic PRNG (SplitMix64).  We avoid depending on
    the standard library's Random implementation so that a given seed produces
    the same synthetic market on every machine and every OCaml version. *)
type t = { mutable state : int64 }

let create seed = { state = Int64.of_int seed }

let next_u64 t =
  t.state <- Int64.( + ) t.state 0x9E3779B97F4A7C15L;
  let z = t.state in
  let z =
    Int64.( * ) (Int64.( lxor ) z (Int64.shift_right_logical z 30)) 0xBF58476D1CE4E5B9L
  in
  let z =
    Int64.( * ) (Int64.( lxor ) z (Int64.shift_right_logical z 27)) 0x94D049BB133111EBL
  in
  Int64.( lxor ) z (Int64.shift_right_logical z 31)
;;

let float01 t =
  let bits = Int64.shift_right_logical (next_u64 t) 11 in
  Int64.to_float bits /. 9007199254740992.0
;;

let uniform t ~lo ~hi = lo +. ((hi -. lo) *. float01 t)

let normal t =
  (* Box-Muller transform. *)
  let u1 = Float.max 1e-12 (float01 t) in
  let u2 = float01 t in
  Float.sqrt (-2.0 *. Float.log u1) *. Float.cos (2.0 *. Float.pi *. u2)
;;

let exponential t ~mean =
  let u = Float.max 1e-12 (float01 t) in
  -.mean *. Float.log u
;;

let bernoulli t p = Float.(float01 t < p)

let int_inclusive t ~lo ~hi =
  if hi < lo
  then invalid_arg "Rng.int_inclusive: empty range"
  else (
    let span = hi - lo + 1 in
    let offset = Int.of_float (Float.round_down (float01 t *. Float.of_int span)) in
    lo + Int.min (span - 1) (Int.max 0 offset))
;;

let%test_unit "deterministic for a fixed seed" =
  let a = create 7 in
  let b = create 7 in
  for _ = 1 to 100 do
    [%test_eq: int64] (next_u64 a) (next_u64 b)
  done
;;

let%test_unit "bounded generators respect their ranges" =
  let rng = create 11 in
  for _ = 1 to 10_000 do
    let u = float01 rng in
    assert (Float.(u >= 0.0 && u < 1.0));
    let x = int_inclusive rng ~lo:5 ~hi:9 in
    assert (Int.(x >= 5 && x <= 9))
  done
;;
