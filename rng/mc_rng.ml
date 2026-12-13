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

module Sobol = struct
  type t = {
    dim : int;
    index : int;
    gray_state : int64 array;
    shifts : float array;
  }

  let dir_table : int64 array array =
    [|
      [| 0x80000000L; 0x40000000L; 0x20000000L; 0x10000000L; 0x08000000L; 0x04000000L; 0x02000000L; 0x01000000L |];
      [| 0x80000000L; 0xc0000000L; 0xa0000000L; 0xf0000000L; 0x88000000L; 0xc4000000L; 0xa2000000L; 0xf1000000L |];
      [| 0x80000000L; 0x40000000L; 0xe0000000L; 0x70000000L; 0x38000000L; 0x9c000000L; 0x4e000000L; 0x27000000L |];
      [| 0x80000000L; 0xc0000000L; 0x60000000L; 0xb0000000L; 0xd8000000L; 0xec000000L; 0xf6000000L; 0xfb000000L |];
      [| 0x80000000L; 0x40000000L; 0x20000000L; 0x90000000L; 0xc8000000L; 0xe4000000L; 0xf2000000L; 0x79000000L |];
      [| 0x80000000L; 0xc0000000L; 0xa0000000L; 0x50000000L; 0x28000000L; 0x14000000L; 0x8a000000L; 0xc5000000L |];
      [| 0x80000000L; 0x40000000L; 0xe0000000L; 0x30000000L; 0x98000000L; 0xcc000000L; 0xe6000000L; 0x73000000L |];
      [| 0x80000000L; 0xc0000000L; 0x20000000L; 0x10000000L; 0x88000000L; 0x44000000L; 0xa2000000L; 0x51000000L |];
    |]

  let two_pow_32 = 4294967296.0

  let trailing_zeros_int n =
    let rec tz x c =
      if x land 1 = 1 then c else tz (x lsr 1) (c + 1)
    in
    tz n 0

  let create ~dim ~shift_seed =
    if dim < 1 || dim > 8 then Error "Mc_rng.Sobol.create: dim must be in 1..8"
    else
      let shifts =
        match shift_seed with
        | None -> Array.make dim 0.0
        | Some seed ->
            let rec fill i rng arr =
              if i = dim then arr
              else
                let u, rng' = uniform_01 rng in
                arr.(i) <- u;
                fill (i + 1) rng' arr
            in
            fill 0 (make seed) (Array.make dim 0.0)
      in
      Ok
        {
          dim;
          index = 0;
          gray_state = Array.make dim 0L;
          shifts;
        }

  let wrap_unit x =
    let r = x -. floor x in
    if r >= 1.0 then 0.0 else if r < 0.0 then r +. 1.0 else r

  let next t =
    let u_out = Array.make t.dim 0.0 in
    if t.index = 0 then (
      for d = 0 to t.dim - 1 do
        u_out.(d) <- wrap_unit t.shifts.(d)
      done;
      (u_out, { t with index = 1 })
    ) else
      let bit = min 7 (trailing_zeros_int t.index) in
      let next_gray = Array.make t.dim 0L in
      for d = 0 to t.dim - 1 do
        let g = Int64.logxor t.gray_state.(d) dir_table.(d).(bit) in
        next_gray.(d) <- g;
        let u_raw = Int64.to_float (Int64.logand g 0xffffffffL) /. two_pow_32 in
        u_out.(d) <- wrap_unit (u_raw +. t.shifts.(d))
      done;
      (u_out, { t with index = t.index + 1; gray_state = next_gray })

  let norm_ppf p =
    let p_clamped =
      if p <= 1e-15 then 1e-15
      else if p >= 1.0 -. 1e-15 then 1.0 -. 1e-15
      else p
    in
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
    let horner_5 coeff x =
      let t1 = (coeff.(0) *. x) +. coeff.(1) in
      let t2 = (t1 *. x) +. coeff.(2) in
      let t3 = (t2 *. x) +. coeff.(3) in
      let t4 = (t3 *. x) +. coeff.(4) in
      (t4 *. x) +. coeff.(5)
    in
    let horner_4_den coeff x =
      let t1 = (coeff.(0) *. x) +. coeff.(1) in
      let t2 = (t1 *. x) +. coeff.(2) in
      let t3 = (t2 *. x) +. coeff.(3) in
      (t3 *. x) +. 1.0
    in
    let horner_5_den coeff x =
      let t1 = (coeff.(0) *. x) +. coeff.(1) in
      let t2 = (t1 *. x) +. coeff.(2) in
      let t3 = (t2 *. x) +. coeff.(3) in
      let t4 = (t3 *. x) +. coeff.(4) in
      (t4 *. x) +. 1.0
    in
    let plow = 0.02425 in
    let phigh = 1.0 -. plow in
    if p_clamped < plow then
      let q = sqrt (-2.0 *. log p_clamped) in
      horner_5 c q /. horner_4_den d q
    else if p_clamped > phigh then
      let q = sqrt (-2.0 *. log (1.0 -. p_clamped)) in
      -.(horner_5 c q /. horner_4_den d q)
    else
      let q = p_clamped -. 0.5 in
      let r = q *. q in
      (q *. horner_5 a r) /. horner_5_den b r

  let next_normal t =
    let u, t' = next t in
    let z = Array.map norm_ppf u in
    (z, t')
end
