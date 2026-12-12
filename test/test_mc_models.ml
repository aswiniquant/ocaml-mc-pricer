open Mc_models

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

let is_finite x =
  match classify_float x with
  | FP_normal | FP_subnormal | FP_zero -> true
  | FP_infinite | FP_nan -> false

let test_validation_guards () =
  assert_true "gbm rejects s0 <= 0" (Result.is_error (make_gbm ~s0:0.0 ~mu:0.05 ~sigma:0.2));
  assert_true "gbm rejects negative sigma" (Result.is_error (make_gbm ~s0:100.0 ~mu:0.05 ~sigma:(-0.01)));
  assert_true "gbm rejects nan" (Result.is_error (make_gbm ~s0:100.0 ~mu:nan ~sigma:0.2));
  assert_true "gbm accepts sigma = 0" (Result.is_ok (make_gbm ~s0:100.0 ~mu:0.05 ~sigma:0.0));

  assert_true "heston rejects kappa <= 0"
    (Result.is_error (make_heston ~s0:100.0 ~v0:0.04 ~mu:0.05 ~kappa:0.0 ~theta:0.04 ~xi:0.3 ~rho:(-0.7)));
  assert_true "heston rejects rho < -1"
    (Result.is_error (make_heston ~s0:100.0 ~v0:0.04 ~mu:0.05 ~kappa:2.0 ~theta:0.04 ~xi:0.3 ~rho:(-1.01)));
  assert_true "heston rejects rho > 1"
    (Result.is_error (make_heston ~s0:100.0 ~v0:0.04 ~mu:0.05 ~kappa:2.0 ~theta:0.04 ~xi:0.3 ~rho:1.01));
  assert_true "heston accepts boundary rho = -1"
    (Result.is_ok (make_heston ~s0:100.0 ~v0:0.04 ~mu:0.05 ~kappa:2.0 ~theta:0.04 ~xi:0.3 ~rho:(-1.0)));

  assert_true "merton rejects negative lambda"
    (Result.is_error (make_merton ~s0:100.0 ~mu:0.05 ~sigma:0.2 ~lambda:(-0.1) ~mu_j:(-0.05) ~sigma_j:0.1));
  assert_true "merton rejects negative sigma_j"
    (Result.is_error (make_merton ~s0:100.0 ~mu:0.05 ~sigma:0.2 ~lambda:1.0 ~mu_j:(-0.05) ~sigma_j:(-0.1)));
  assert_true "merton accepts lambda = 0"
    (Result.is_ok (make_merton ~s0:100.0 ~mu:0.05 ~sigma:0.2 ~lambda:0.0 ~mu_j:0.0 ~sigma_j:0.0))

let test_gbm_exact_zero_vol_and_fold_equivalence () =
  let p_det =
    match make_gbm ~s0:100.0 ~mu:0.08 ~sigma:0.0 with
    | Ok p -> p
    | Error e -> failwith e
  in
  let steps = 50 in
  let t_end = 1.5 in
  let dt = t_end /. float_of_int steps in
  let path, _ = Gbm.simulate_path p_det ~t_end ~steps (Mc_rng.make 101L) in
  assert_true "gbm path length is steps + 1" (Array.length path = steps + 1);
  assert_close ~tol:1e-12 "gbm s0" 100.0 path.(0);
  for i = 1 to steps do
    let expected = 100.0 *. exp (0.08 *. float_of_int i *. dt) in
    assert_close ~tol:1e-11 "gbm deterministic step" expected path.(i)
  done;

  let p_stoch =
    match make_gbm ~s0:100.0 ~mu:0.06 ~sigma:0.25 with
    | Ok p -> p
    | Error e -> failwith e
  in
  let sim_arr, rng_after_sim = Gbm.simulate_path p_stoch ~t_end:1.0 ~steps:32 (Mc_rng.make 555L) in
  let folded_last, rng_after_fold =
    Gbm.fold_path p_stoch ~t_end:1.0 ~steps:32 ~init_acc:100.0
      ~f:(fun _acc ~step_idx:_ ~t:_ spot -> spot)
      (Mc_rng.make 555L)
  in
  assert_close ~tol:1e-12 "fold_path matches simulate_path terminal spot"
    sim_arr.(32) folded_last;
  let u_sim, _ = Mc_rng.uniform_01 rng_after_sim in
  let u_fold, _ = Mc_rng.uniform_01 rng_after_fold in
  assert_true "fold_path and simulate_path advance RNG identically" (u_sim = u_fold)

let test_gbm_discounted_expectation () =
  let mu = 0.07 in
  let t_end = 1.0 in
  let p =
    match make_gbm ~s0:100.0 ~mu ~sigma:0.30 with
    | Ok p -> p
    | Error e -> failwith e
  in
  let n_paths = 40_000 in
  let rec run i rng sum_disc =
    if i = n_paths then sum_disc /. float_of_int n_paths
    else
      let r1, r2 = Mc_rng.split rng in
      let s_t, _ =
        Gbm.fold_path p ~t_end ~steps:24 ~init_acc:p.s0
          ~f:(fun _acc ~step_idx:_ ~t:_ spot -> spot)
          r1
      in
      let discounted_norm = exp (-.mu *. t_end) *. (s_t /. p.s0) in
      run (i + 1) r2 (sum_disc +. discounted_norm)
  in
  let mean_disc = run 0 (Mc_rng.make 2026L) 0.0 in
  assert_close ~tol:0.015 "E[exp(-mu*T) S_T / S_0] = 1.0" 1.0 mean_disc

let test_heston_joint_trajectory_and_truncation () =
  let p =
    match
      make_heston ~s0:100.0 ~v0:0.01 ~mu:0.05 ~kappa:3.0 ~theta:0.04 ~xi:0.8
        ~rho:(-0.75)
    with
    | Ok p -> p
    | Error e -> failwith e
  in
  let steps = 100 in
  let arr, _ = Heston.simulate_path p ~t_end:1.0 ~steps (Mc_rng.make 888L) in
  assert_true "heston returns (spot, var_) array of length steps + 1"
    (Array.length arr = steps + 1);
  assert_close ~tol:1e-12 "heston initial spot" 100.0 arr.(0).spot;
  assert_close ~tol:1e-12 "heston initial var_" 0.01 arr.(0).var_;
  for i = 0 to steps do
    assert_true "heston spot strictly positive" (arr.(i).spot > 0.0);
    assert_true "heston spot finite" (is_finite arr.(i).spot);
    assert_true "heston var_ finite" (is_finite arr.(i).var_)
  done

let test_merton_jumps_and_finiteness () =
  let p_no_jump =
    match
      make_merton ~s0:100.0 ~mu:0.06 ~sigma:0.20 ~lambda:0.0 ~mu_j:(-0.1)
        ~sigma_j:0.2
    with
    | Ok p -> p
    | Error e -> failwith e
  in
  let p_gbm_equiv =
    match make_gbm ~s0:100.0 ~mu:0.06 ~sigma:0.20 with
    | Ok p -> p
    | Error e -> failwith e
  in
  let m_arr, _ = Merton.simulate_path p_no_jump ~t_end:1.0 ~steps:20 (Mc_rng.make 31415L) in
  let g_arr, _ = Gbm.simulate_path p_gbm_equiv ~t_end:1.0 ~steps:20 (Mc_rng.make 31415L) in
  for i = 0 to 20 do
    assert_close ~tol:1e-12 "zero-lambda merton matches gbm" g_arr.(i) m_arr.(i)
  done;

  let p_jump =
    match
      make_merton ~s0:100.0 ~mu:0.08 ~sigma:0.18 ~lambda:5.0 ~mu_j:(-0.04)
        ~sigma_j:0.15
    with
    | Ok p -> p
    | Error e -> failwith e
  in
  let n_paths = 10_000 in
  let rec check_paths i rng =
    if i = n_paths then ()
    else
      let r1, r2 = Mc_rng.split rng in
      let s_t, _ =
        Merton.fold_path p_jump ~t_end:1.0 ~steps:50 ~init_acc:p_jump.s0
          ~f:(fun _acc ~step_idx:_ ~t:_ spot -> spot)
          r1
      in
      assert_true "merton terminal spot > 0" (s_t > 0.0);
      assert_true "merton terminal spot finite" (is_finite s_t);
      check_paths (i + 1) r2
  in
  check_paths 0 (Mc_rng.make 99991L)

let () =
  test_validation_guards ();
  test_gbm_exact_zero_vol_and_fold_equivalence ();
  test_gbm_discounted_expectation ();
  test_heston_joint_trajectory_and_truncation ();
  test_merton_jumps_and_finiteness ();
  Printf.printf "All Mc_models industrial tests passed.\n%!"
