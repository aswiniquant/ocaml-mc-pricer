open Mc_pricing

let unwrap_or_exit = function
  | Ok v -> v
  | Error msg ->
      Printf.eprintf "Error: %s\n" msg;
      exit 1

let print_mc_row label res elapsed_s =
  Printf.printf
    "%-34s | %10.6f | %10.6f | %10.6f | %8.3f ms\n"
    label res.estimate res.std_error res.ci_95_half_width (elapsed_s *. 1000.0)

let () =
  let kind = Call in
  let spot = 100.0 in
  let strike = 105.0 in
  let rate = 0.05 in
  let div = 0.02 in
  let vol = 0.25 in
  let maturity = 1.0 in
  let steps = 252 in
  let paths = 100_000 in
  let seed = 20261212L in

  let t0 = Sys.time () in
  let bs = bs_price ~kind ~spot ~strike ~rate ~div ~vol ~maturity in
  let greeks = bs_greeks ~kind ~spot ~strike ~rate ~div ~vol ~maturity in
  let iv =
    implied_vol_bs ~kind ~target_price:bs ~spot ~strike ~rate ~div ~maturity
    |> unwrap_or_exit
  in
  let t_ana = Sys.time () -. t0 in

  Printf.printf "=== Analytical Benchmark (Call, S=%.2f, K=%.2f, T=%.2f, vol=%.2f%%) ===\n"
    spot strike maturity (vol *. 100.0);
  Printf.printf "BS Price : %.6f | Implied Vol : %.6f%% (%.3f ms)\n"
    bs (iv *. 100.0) (t_ana *. 1000.0);
  Printf.printf "Greeks   : delta=%.5f  gamma=%.5f  vega=%.5f  theta=%.5f  rho=%.5f\n\n"
    greeks.delta greeks.gamma greeks.vega greeks.theta greeks.rho;

  Printf.printf "%-34s | %10s | %10s | %10s | %11s\n"
    "Estimator" "Estimate" "StdErr" "95% HalfW" "Elapsed";
  Printf.printf "%s\n" (String.make 84 '-');

  let rng0 = Mc_rng.make seed in

  let t1 = Sys.time () in
  let res_plain, rng1 =
    price_european_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~paths ~antithetic:false rng0
    |> unwrap_or_exit
  in
  print_mc_row "European GBM (crude MC)" res_plain (Sys.time () -. t1);

  let t2 = Sys.time () in
  let res_anti, rng2 =
    price_european_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~paths ~antithetic:true rng1
    |> unwrap_or_exit
  in
  print_mc_row "European GBM (antithetic)" res_anti (Sys.time () -. t2);

  let t3 = Sys.time () in
  let res_cv, rng3 =
    price_european_gbm_cv ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~paths rng2
    |> unwrap_or_exit
  in
  print_mc_row "European GBM (control variate)" res_cv (Sys.time () -. t3);

  let t4 = Sys.time () in
  let res_asian, rng4 =
    price_asian_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~steps ~paths ~antithetic:true rng3
    |> unwrap_or_exit
  in
  print_mc_row "Arithmetic Asian (antithetic)" res_asian (Sys.time () -. t4);

  let t5 = Sys.time () in
  let res_bar, _rng5 =
    price_barrier_gbm ~kind ~barrier_kind:Up_and_out ~spot ~strike
      ~barrier:130.0 ~rate ~div ~vol ~maturity ~steps ~paths rng4
    |> unwrap_or_exit
  in
  print_mc_row "Barrier Up-and-Out (B=130)" res_bar (Sys.time () -. t5);

  let t6 = Sys.time () in
  let fd =
    fd_greeks_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~paths:50_000 ~seed
    |> unwrap_or_exit
  in
  let t_fd = (Sys.time () -. t6) *. 1000.0 in
  Printf.printf "\nCRN Central FD Greeks (50k paths, %.3f ms):\n" t_fd;
  Printf.printf "  delta=%.5f  gamma=%.5f  vega=%.5f  theta=%.5f  rho=%.5f\n"
    fd.delta fd.gamma fd.vega fd.theta fd.rho
