let assert_true msg cond =
  if not cond then (
    Printf.eprintf "FAIL: %s\n%!" msg;
    exit 1)

let assert_close ~tol msg expected actual =
  let diff = abs_float (expected -. actual) in
  if diff > tol then (
    Printf.eprintf "FAIL (%s): expected %.10f, got %.10f (diff=%.3e > tol=%.3e)\n%!"
      msg expected actual diff tol;
    exit 1)

type welford = {
  n : int;
  mean : float;
  m2 : float;
}

let welford_init = { n = 0; mean = 0.0; m2 = 0.0 }

let welford_add w x =
  let n' = w.n + 1 in
  let delta = x -. w.mean in
  let mean' = w.mean +. (delta /. float_of_int n') in
  let delta2 = x -. mean' in
  let m2' = w.m2 +. (delta *. delta2) in
  { n = n'; mean = mean'; m2 = m2' }

let welford_variance w =
  if w.n < 2 then 0.0 else w.m2 /. float_of_int (w.n - 1)

let test_determinism_and_immutability () =
  let r0 = Mc_rng.make 20261212L in
  let a1, r1 = Mc_rng.uniform_01 r0 in
  let a2, r2 = Mc_rng.uniform_01 r1 in
  let b1, r1_replay = Mc_rng.uniform_01 r0 in
  let b2, _ = Mc_rng.uniform_01 r1_replay in
  let c2, _ = Mc_rng.uniform_01 r1 in
  assert_true "first draw deterministic" (a1 = b1);
  assert_true "second draw deterministic" (a2 = b2);
  assert_true "re-using r1 matches r2 transition" (a2 = c2);
  assert_true "distinct consecutive draws" (a1 <> a2);
  ignore r2

let test_split_independence () =
  let root = Mc_rng.make 987654321L in
  let left_init, right_init = Mc_rng.split root in
  let n = 50_000 in
  let rec collect i rl rr sum_x sum_y sum_xx sum_yy sum_xy =
    if i = n then
      let nf = float_of_int n in
      let cov = (sum_xy /. nf) -. ((sum_x /. nf) *. (sum_y /. nf)) in
      let vx = (sum_xx /. nf) -. ((sum_x /. nf) ** 2.0) in
      let vy = (sum_yy /. nf) -. ((sum_y /. nf) ** 2.0) in
      let corr = cov /. sqrt (vx *. vy) in
      (cov, corr)
    else
      let x, rl' = Mc_rng.normal rl in
      let y, rr' = Mc_rng.normal rr in
      collect (i + 1) rl' rr'
        (sum_x +. x)
        (sum_y +. y)
        (sum_xx +. (x *. x))
        (sum_yy +. (y *. y))
        (sum_xy +. (x *. y))
  in
  let _cov, corr = collect 0 left_init right_init 0.0 0.0 0.0 0.0 0.0 in
  assert_true
    (Printf.sprintf "split streams decorrelated (|corr|=%.4f)" (abs_float corr))
    (abs_float corr < 0.02)

let test_domain_and_finiteness () =
  let n = 200_000 in
  let rec loop i rng =
    if i = n then ()
    else
      let u, rng1 = Mc_rng.uniform_01 rng in
      assert_true "uniform_01 lower bound" (u >= 0.0);
      assert_true "uniform_01 upper bound" (u < 1.0);
      assert_true "uniform_01 finite" (classify_float u <> FP_nan && classify_float u <> FP_infinite);
      let z, rng2 = Mc_rng.normal rng1 in
      let c = classify_float z in
      assert_true "normal finite" (c = FP_normal || c = FP_zero);
      loop (i + 1) rng2
  in
  loop 0 (Mc_rng.make 1337L)

let test_normal_moments_and_tails () =
  let n = 200_000 in
  let nf = float_of_int n in
  let rec loop i rng w tail_3 tail_196 =
    if i = n then (w, tail_3, tail_196)
    else
      let z, rng' = Mc_rng.normal rng in
      let t3 = if abs_float z > 3.0 then tail_3 + 1 else tail_3 in
      let t196 = if abs_float z > 1.96 then tail_196 + 1 else tail_196 in
      loop (i + 1) rng' (welford_add w z) t3 t196
  in
  let w, tail_3, tail_196 = loop 0 (Mc_rng.make 424242L) welford_init 0 0 in
  let se_mean = 1.0 /. sqrt nf in
  assert_close ~tol:(5.0 *. se_mean) "normal mean near 0" 0.0 w.mean;
  assert_close ~tol:0.02 "normal variance near 1" 1.0 (welford_variance w);
  let emp_tail_196 = float_of_int tail_196 /. nf in
  let emp_tail_3 = float_of_int tail_3 /. nf in
  assert_close ~tol:0.005 "P(|Z| > 1.96) ~ 0.05" 0.05 emp_tail_196;
  assert_close ~tol:0.001 "P(|Z| > 3.0) ~ 0.0027" 0.0027 emp_tail_3

let test_antithetic_symmetry_and_variance_reduction () =
  let n_pairs = 50_000 in
  let sigma = 0.35 in
  let f z = exp (sigma *. z) in

  let rec check_pairs i rng =
    if i = n_pairs then ()
    else
      let (z1, z2), rng' = Mc_rng.normal_antithetic rng in
      assert_true "antithetic exact sum to zero" ((z1 +. z2) = 0.0);
      check_pairs (i + 1) rng'
  in
  check_pairs 0 (Mc_rng.make 777L);

  let rec run_anti i rng w_anti =
    if i = n_pairs then w_anti
    else
      let (z1, z2), rng' = Mc_rng.normal_antithetic rng in
      let avg = 0.5 *. (f z1 +. f z2) in
      run_anti (i + 1) rng' (welford_add w_anti avg)
  in
  let rec run_indep i rng w_ind =
    if i = n_pairs then w_ind
    else
      let z1, rng1 = Mc_rng.normal rng in
      let z2, rng2 = Mc_rng.normal rng1 in
      let avg = 0.5 *. (f z1 +. f z2) in
      run_indep (i + 1) rng2 (welford_add w_ind avg)
  in
  let w_anti = run_anti 0 (Mc_rng.make 2025L) welford_init in
  let w_ind = run_indep 0 (Mc_rng.make 2025L) welford_init in
  let var_anti = welford_variance w_anti in
  let var_ind = welford_variance w_ind in
  assert_true
    (Printf.sprintf "antithetic reduces pair-mean variance (anti=%.6e < indep=%.6e)"
       var_anti var_ind)
    (var_anti < var_ind *. 0.25)

let () =
  test_determinism_and_immutability ();
  test_split_independence ();
  test_domain_and_finiteness ();
  test_normal_moments_and_tails ();
  test_antithetic_symmetry_and_variance_reduction ();
  Printf.printf "All Mc_rng industrial tests passed.\n%!"
