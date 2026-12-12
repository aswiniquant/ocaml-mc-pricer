type t = { state : int64 }

let make (seed : int64) : t =
  let open Int64 in
  let s = add seed 0x9e3779b97f4a7c15L in
  { state = s }

let next_u64 (rng : t) : int64 * t =
  let open Int64 in
  let z0 = add rng.state 0x9e3779b97f4a7c15L in
  let next_rng = { state = z0 } in
  let z1 = logxor z0 (shift_right_logical z0 30) in
  let z2 = mul z1 0xbf58476d1ce4e5b9L in
  let z3 = logxor z2 (shift_right_logical z2 27) in
  let z4 = mul z3 0x94d049bb133111ebL in
  let out = logxor z4 (shift_right_logical z4 31) in
  (out, next_rng)

let split (rng : t) : t * t =
  let u1, rng1 = next_u64 rng in
  let u2, rng2 = next_u64 rng1 in
  ({ state = u1 }, { state = (Int64.logxor u2 rng2.state) })

let combine (a : t) (b : t) : t =
  let open Int64 in
  let mixed = add (logxor a.state (mul b.state 0xbf58476d1ce4e5b9L)) 0x9e3779b97f4a7c15L in
  { state = mixed }

let uniform_01 (rng : t) : float * t =
  let u, rng' = next_u64 rng in
  let bits53 = Int64.shift_right_logical u 11 in
  let x = Int64.to_float bits53 /. 9007199254740992.0 in
  let clamped = if x >= 1.0 then 0.9999999999999999 else x in
  (clamped, rng')

let inv_normal_cdf (p : float) : float =
  let a =
    [|
      -3.969683028665376e+01;
      2.209460984245205e+02;
      -2.759285104469687e+02;
      1.383577518672690e+02;
      -3.066479806614716e+01;
      2.506628277459239e+00;
    |]
  in
  let b =
    [|
      -5.447609879822406e+01;
      1.615858368580409e+02;
      -1.556989798598866e+02;
      6.680131188771972e+01;
      -1.328068155288572e+01;
    |]
  in
  let c =
    [|
      -7.784894002430293e-03;
      -3.223964580411365e-01;
      -2.400758277161838e+00;
      -2.549732539343734e+00;
      4.374664141464968e+00;
      2.938163982698783e+00;
    |]
  in
  let d =
    [|
      7.784695709041462e-03;
      3.224671290700398e-01;
      2.445134137142996e+00;
      3.754408661907416e+00;
    |]
  in
  let p_low = 0.02425 in
  let p_high = 1.0 -. p_low in
  if p < p_low then
    let q = sqrt (-2.0 *. log p) in
    (((((c.(0) *. q +. c.(1)) *. q +. c.(2)) *. q +. c.(3)) *. q +. c.(4)) *. q
     +. c.(5))
    /. ((((d.(0) *. q +. d.(1)) *. q +. d.(2)) *. q +. d.(3)) *. q +. 1.0)
  else if p <= p_high then
    let q = p -. 0.5 in
    let r = q *. q in
    (((((a.(0) *. r +. a.(1)) *. r +. a.(2)) *. r +. a.(3)) *. r +. a.(4)) *. r
     +. a.(5))
    *. q
    /. (((((b.(0) *. r +. b.(1)) *. r +. b.(2)) *. r +. b.(3)) *. r +. b.(4)) *. r
        +. 1.0)
  else
    let q = sqrt (-2.0 *. log (1.0 -. p)) in
    -.((((((c.(0) *. q +. c.(1)) *. q +. c.(2)) *. q +. c.(3)) *. q +. c.(4)) *. q
        +. c.(5))
       /. ((((d.(0) *. q +. d.(1)) *. q +. d.(2)) *. q +. d.(3)) *. q +. 1.0))

let normal (rng : t) : float * t =
  let u, rng' = uniform_01 rng in
  let p = if u <= 1e-16 then 1e-16 else u in
  (inv_normal_cdf p, rng')

let normal_antithetic (rng : t) : (float * float) * t =
  let z, rng' = normal rng in
  ((z, -.z), rng')
