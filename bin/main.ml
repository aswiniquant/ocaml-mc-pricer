open Mc_pricing

type output_format = Text | Json | Csv

let unwrap_or_exit = function
  | Ok v -> v
  | Error msg ->
      Printf.eprintf "Error: %s\n" msg;
      exit 1

let git_short_sha () =
  let ic = Unix.open_process_in "git rev-parse --short HEAD 2>/dev/null" in
  let sha =
    try String.trim (input_line ic) with End_of_file -> "nogit"
  in
  ignore (Unix.close_process_in ic);
  sha

let write_output out_path content =
  match out_path with
  | None -> print_string content
  | Some path ->
      let oc = open_out path in
      output_string oc content;
      close_out oc

let print_vr_row label res elapsed_s ~base_se ~base_t =
  let vr_ratio =
    if res.std_error > 0.0 then (base_se *. base_se) /. (res.std_error *. res.std_error)
    else 0.0
  in
  let eff_gain =
    if res.std_error > 0.0 && elapsed_s > 0.0 then
      ((base_se *. base_se) *. base_t) /. ((res.std_error *. res.std_error) *. elapsed_s)
    else 0.0
  in
  Printf.printf
    "%-36s | %9.5f | %9.6f | %9.6f | %7.2fx | %7.2fx | %8.2f ms\n"
    label res.estimate res.std_error res.ci_95_half_width vr_ratio eff_gain (elapsed_s *. 1000.0)

let sample_normal_vec n init_rng =
  let rec loop i rng acc =
    if i = n then (Array.of_list (List.rev acc), rng)
    else
      let z, rng' = Mc_rng.normal rng in
      loop (i + 1) rng' (z :: acc)
  in
  loop 0 init_rng []

let build_portfolio_report ~label ~price ~std_err ~confidence ~seed =
  let n = 10_000 in
  let rng0 = Mc_rng.make seed in
  let z_call, rng1 = sample_normal_vec n rng0 in
  let z_put, _rng2 = sample_normal_vec n rng1 in
  let leg_call =
    Array.init n (fun i ->
      let st = 100.0 *. exp ((0.05 -. (0.5 *. 0.25 *. 0.25)) +. (0.25 *. z_call.(i))) in
      let payoff = exp (-.0.05) *. max 0.0 (st -. 105.0) in
      payoff -. 8.0)
  in
  let leg_put =
    Array.init n (fun i ->
      let st = 100.0 *. exp ((0.05 -. (0.5 *. 0.25 *. 0.25)) +. (0.25 *. z_put.(i))) in
      let payoff = exp (-.0.05) *. max 0.0 (100.0 -. st) in
      payoff -. 6.0)
  in
  let combined_pnl =
    Mc_risk.combine_pnl [ (1.0, leg_call); (0.5, leg_put) ] |> unwrap_or_exit
  in
  let risk_m =
    Mc_risk.metrics_of_pnl ~confidence combined_pnl |> unwrap_or_exit
  in
  { Mc_report.label; price; std_err; risk = risk_m }

let () =
  let fmt_ref = ref Text in
  let out_path_ref = ref None in
  let conf_ref = ref 0.95 in
  let specs =
    [
      ( "--format",
        Arg.Symbol ([ "text"; "json"; "csv" ], function
          | "json" -> fmt_ref := Json
          | "csv" -> fmt_ref := Csv
          | _ -> fmt_ref := Text),
        " Output format for structured report (text|json|csv)" );
      ( "--out",
        Arg.String (fun p -> out_path_ref := Some p),
        " Write formatted report to file instead of stdout" );
      ( "--confidence",
        Arg.Set_float conf_ref,
        " Confidence level in (0, 1) for empirical VaR and ES (default: 0.95)" );
    ]
  in
  Arg.parse specs (fun _ -> ()) "ocaml-mc-pricer [--format text|json|csv] [--out FILE] [--confidence FLOAT]";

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
  let sha = git_short_sha () in

  let t0 = Sys.time () in
  let bs = bs_price ~kind ~spot ~strike ~rate ~div ~vol ~maturity in
  let greeks = bs_greeks ~kind ~spot ~strike ~rate ~div ~vol ~maturity in
  let iv =
    implied_vol_bs ~kind ~target_price:bs ~spot ~strike ~rate ~div ~maturity
    |> unwrap_or_exit
  in
  let t_ana = Sys.time () -. t0 in

  if !fmt_ref = Text && !out_path_ref = None then begin
    Printf.printf "=== Metadata: commit=%s seed=%Ld paths=%d steps=%d ===\n"
      sha seed paths steps;
    Printf.printf "=== Analytical BS (Call, S=%.2f, K=%.2f, T=%.2f, vol=%.2f%%) ===\n"
      spot strike maturity (vol *. 100.0);
    Printf.printf "BS Price : %.6f | Implied Vol : %.6f%% (%.3f ms)\n"
      bs (iv *. 100.0) (t_ana *. 1000.0);
    Printf.printf "Greeks   : delta=%.5f  gamma=%.5f  vega=%.5f  theta(=-dV/dT)=%.5f  rho=%.5f\n\n"
      greeks.delta greeks.gamma greeks.vega greeks.theta greeks.rho;

    Printf.printf "%-36s | %9s | %9s | %9s | %8s | %8s | %11s\n"
      "Model / Estimator" "Estimate" "StdErr" "95% HalfW" "VR Ratio" "Eff Gain" "Elapsed";
    Printf.printf "%s\n" (String.make 106 '-')
  end;

  let rng0 = Mc_rng.make seed in

  let t1 = Sys.time () in
  let res_plain, rng1 =
    price_european_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~paths ~antithetic:false rng0
    |> unwrap_or_exit
  in
  let t_plain = Sys.time () -. t1 in
  if !fmt_ref = Text && !out_path_ref = None then
    print_vr_row "GBM European (crude MC)" res_plain t_plain
      ~base_se:res_plain.std_error ~base_t:t_plain;

  let t2 = Sys.time () in
  let res_anti, rng2 =
    price_european_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~paths ~antithetic:true rng1
    |> unwrap_or_exit
  in
  if !fmt_ref = Text && !out_path_ref = None then
    print_vr_row "GBM European (antithetic)" res_anti (Sys.time () -. t2)
      ~base_se:res_plain.std_error ~base_t:t_plain;

  let t3 = Sys.time () in
  let res_cv, rng3 =
    price_european_gbm_cv ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~paths rng2
    |> unwrap_or_exit
  in
  if !fmt_ref = Text && !out_path_ref = None then
    print_vr_row "GBM European (control variate)" res_cv (Sys.time () -. t3)
      ~base_se:res_plain.std_error ~base_t:t_plain;

  let t4 = Sys.time () in
  let res_asian, rng4 =
    price_asian_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~steps ~paths ~antithetic:true rng3
    |> unwrap_or_exit
  in
  let t_asian = Sys.time () -. t4 in
  if !fmt_ref = Text && !out_path_ref = None then
    print_vr_row "GBM Asian (antithetic, 252d)" res_asian t_asian
      ~base_se:res_asian.std_error ~base_t:t_asian;

  let t4_cv = Sys.time () in
  let res_asian_cv, rng4_cv =
    price_asian_gbm_cv ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~steps ~paths ~split_sample:true rng4
    |> unwrap_or_exit
  in
  if !fmt_ref = Text && !out_path_ref = None then
    print_vr_row "GBM Asian (geom CV split, 252d)" res_asian_cv (Sys.time () -. t4_cv)
      ~base_se:res_asian.std_error ~base_t:t_asian;
  let rng4 = rng4_cv in

  let t5 = Sys.time () in
  let res_bar, rng5 =
    price_barrier_gbm ~kind ~barrier_kind:Up_and_out ~spot ~strike
      ~barrier:130.0 ~rate ~div ~vol ~maturity ~steps ~paths rng4
    |> unwrap_or_exit
  in
  let t_bar = Sys.time () -. t5 in
  if !fmt_ref = Text && !out_path_ref = None then
    print_vr_row "GBM Barrier Up-Out B=130 (252d)" res_bar t_bar
      ~base_se:res_bar.std_error ~base_t:t_bar;

  let heston_params =
    Mc_models.make_heston ~s0:spot ~v0:(vol *. vol) ~mu:(rate -. div)
      ~kappa:2.0 ~theta:(vol *. vol) ~xi:0.4 ~rho:(-0.7)
    |> unwrap_or_exit
  in
  let t6 = Sys.time () in
  let res_heston, rng6 =
    price_european_heston ~kind ~params:heston_params ~strike ~rate
      ~maturity ~steps ~paths rng5
    |> unwrap_or_exit
  in
  if !fmt_ref = Text && !out_path_ref = None then
    print_vr_row "Heston European Call (rho=-0.7)" res_heston (Sys.time () -. t6)
      ~base_se:res_plain.std_error ~base_t:t_plain;

  let heston_iv =
    implied_vol_bs ~kind ~target_price:res_heston.estimate ~spot ~strike
      ~rate ~div ~maturity
  in

  let merton_params =
    Mc_models.make_merton ~s0:spot ~mu:(rate -. div) ~sigma:0.18
      ~lambda:1.5 ~mu_j:(-0.08) ~sigma_j:0.12
    |> unwrap_or_exit
  in
  let t7 = Sys.time () in
  let res_merton, _rng7 =
    price_european_merton ~kind ~params:merton_params ~strike ~rate
      ~maturity ~steps ~paths rng6
    |> unwrap_or_exit
  in
  if !fmt_ref = Text && !out_path_ref = None then
    print_vr_row "Merton Jump-Diff Call (lam=1.5)" res_merton (Sys.time () -. t7)
      ~base_se:res_plain.std_error ~base_t:t_plain;

  let merton_iv =
    implied_vol_bs ~kind ~target_price:res_merton.estimate ~spot ~strike
      ~rate ~div ~maturity
  in

  if !fmt_ref = Text && !out_path_ref = None then begin
    Printf.printf "\nImplied BS Vol diagnostics at K=%.1f:\n" strike;
    (match heston_iv with
     | Ok v -> Printf.printf "  Heston implied vol : %.2f%%\n" (v *. 100.0)
     | Error e -> Printf.printf "  Heston implied vol : n/a (%s)\n" e);
    (match merton_iv with
     | Ok v -> Printf.printf "  Merton implied vol : %.2f%%\n" (v *. 100.0)
     | Error e -> Printf.printf "  Merton implied vol : n/a (%s)\n" e)
  end;

  let t8 = Sys.time () in
  let fd =
    fd_greeks_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~paths:50_000 ~seed
    |> unwrap_or_exit
  in
  let t_fd = (Sys.time () -. t8) *. 1000.0 in
  let ipa_g, rng_after_ipa =
    ipa_greeks_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~paths:50_000 rng4
    |> unwrap_or_exit
  in
  let lrm_g, _rng_after_lrm =
    lrm_greeks_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~paths:50_000 rng_after_ipa
    |> unwrap_or_exit
  in

  let t_sob0 = Sys.time () in
  let res_sob =
    price_european_gbm_sobol ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~paths ~shift_seed:(Some 424242L)
    |> unwrap_or_exit
  in
  let t_sob = Sys.time () -. t_sob0 in

  let t_par0 = Sys.time () in
  let res_par =
    Mc_pricing.Parallel.run_shards ~domains:4 ~total_paths:paths ~base_seed:seed
      ~shard_eval:(fun shard_paths shard_rng ->
        match
          price_european_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
            ~paths:shard_paths ~antithetic:true shard_rng
        with
        | Error e -> Error e
        | Ok (res, _rng') -> Ok res)
    |> unwrap_or_exit
  in
  let t_par = Sys.time () -. t_par0 in

  let t_asob0 = Sys.time () in
  let res_asob =
    price_asian_gbm_sobol ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~steps:(min steps 8) ~paths:32_768 ~shift_seed:(Some 99991L)
    |> unwrap_or_exit
  in
  let t_asob = Sys.time () -. t_asob0 in

  let t_bb0 = Sys.time () in
  let res_bb =
    price_asian_gbm_sobol_bb ~kind ~spot ~strike ~rate ~div ~vol ~maturity
      ~steps:(min steps 8) ~paths:32_768 ~antithetic:true ~shift_seed:(Some 99991L)
    |> unwrap_or_exit
  in
  let t_bb = Sys.time () -. t_bb0 in

  let report =
    build_portfolio_report
      ~label:(Printf.sprintf "gbm_call_basket_%s" sha)
      ~price:res_cv.estimate
      ~std_err:res_cv.std_error
      ~confidence:!conf_ref
      ~seed
  in
  let rendered =
    (match !fmt_ref with
     | Json -> Mc_report.to_json report
     | Csv -> Mc_report.to_csv report
     | Text -> Mc_report.format_summary report)
    |> unwrap_or_exit
  in

  if !fmt_ref = Text && !out_path_ref = None then begin
    Printf.printf "\nCRN Central FD Greeks (50k paths, %.3f ms):\n" t_fd;
    Printf.printf "  delta=%.5f  gamma=%.5f  vega=%.5f  theta(=-dV/dT)=%.5f  rho=%.5f\n"
      fd.delta fd.gamma fd.vega fd.theta fd.rho;
    Printf.printf "\nIPA Greeks (50k paths): delta=%.5f vega=%.5f rho=%.5f\n"
      ipa_g.delta ipa_g.vega ipa_g.rho;
    Printf.printf "LRM Greeks (50k paths): delta=%.5f gamma=%.5f vega=%.5f rho=%.5f\n"
      lrm_g.delta lrm_g.gamma lrm_g.vega lrm_g.rho;
    Printf.printf "\nSobol QMC European Call: est=%.5f se=%.6f elapsed=%.3f ms\n"
      res_sob.estimate res_sob.std_error (t_sob *. 1000.0);
    Printf.printf "Parallel (4 domains, anti) Call: est=%.5f se=%.6f elapsed=%.3f ms (vs crude %.3f ms)\n"
      res_par.estimate res_par.std_error (t_par *. 1000.0) (t_plain *. 1000.0);
    Printf.printf "Asian Sobol QMC (32768 paths, %dd): est=%.5f se=%.6f elapsed=%.3f ms\n"
      steps res_asob.estimate res_asob.std_error (t_asob *. 1000.0);
    Printf.printf "Asian Sobol-BB + Anti (32768 paths, %dd): est=%.5f se=%.6f elapsed=%.3f ms\n"
      steps res_bb.estimate res_bb.std_error (t_bb *. 1000.0);

    List.iter
      (fun d ->
        let t_d0 = Sys.time () in
        let res_d =
          Mc_pricing.Parallel.run_shards ~domains:d ~total_paths:paths ~base_seed:seed
            ~shard_eval:(fun shard_paths shard_rng ->
              match
                price_european_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity
                  ~paths:shard_paths ~antithetic:true shard_rng
              with
              | Error e -> Error e
              | Ok (res, _rng') -> Ok res)
          |> unwrap_or_exit
        in
        let t_d = Sys.time () -. t_d0 in
        Printf.printf "Domain scaling (%d domain%s, anti): est=%.5f se=%.6f elapsed=%.3f ms\n"
          d (if d = 1 then "" else "s") res_d.estimate res_d.std_error (t_d *. 1000.0))
      [ 1; 2; 4 ];

    Printf.printf "\nRisk & Report Summary: %s\n" rendered
  end else
    write_output !out_path_ref rendered
